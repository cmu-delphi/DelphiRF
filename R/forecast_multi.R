#' Fit and forecast several training subsets in one call
#'
#' `revision_forecast_multi()` applies the [revision_forecast()] workflow to
#' several training and test subsets at one forecast origin, such as one subset
#' per pool and quantile set. Each spec selects rows from the shared input data
#' and is fitted independently with [fit_quantreg_lasso()] or `quantgen`.
#' Argument validation and a common training-cutoff mask are shared across
#' specs. Models can use the usual per-fit cache, be written to one bundle, or
#' remain unsaved. With matching arguments, each returned forecast matches the
#' corresponding separate [revision_forecast()] call; an error from one spec is
#' returned in that spec's position without stopping the others.
#'
#' @param train_data Data frame holding the training rows of every spec,
#'   already weighted with [add_weights_related()] as [revision_forecast()]
#'   expects.
#' @param test_data Data frame holding the test rows of every spec.
#' @param specs List of specs. Each spec is a list with `train_rows` (integer
#'   row indices into `train_data`, in the order the fit should see them),
#'   `test_rows` (integer row indices into `test_data`), and optionally `taus`
#'   (defaults to `taus`), `params_list` (defaults to [create_params_list()] on
#'   the spec's training rows), `geo` and `test_lag_group` (used for model file
#'   names, as in [revision_forecast()]), and `make_predictions` (defaults to
#'   `make_predictions`).
#' @param taus Default quantile levels for specs without their own `taus`.
#' @param save_models `"per_fit"` uses the same contract-hashed cache format as
#'   [revision_forecast()] (one file per fit);
#'   `"bundle"` saves all models of the call in one file under
#'   `model_save_dir`; `"none"` saves nothing. Only `"per_fit"` produces files
#'   that [revision_forecast()] can reload with `train_models = FALSE`.
#' @param bundle_name File name (without directory) of the bundle when
#'   `save_models = "bundle"`.
#' @param revision_offset Logical; fit the remaining revision with the
#'   provisional value as a fixed offset, as in [revision_forecast()].
#' @param n_cores Number of processes for fitting the specs. `1` (default)
#'   fits them in turn; a larger value forks that many workers with
#'   [parallel::mclapply()] (not available on Windows). Parallel execution uses
#'   the same per-spec fitting path as sequential execution.
#' @inheritParams revision_forecast
#' @return A list with one element per spec: the tibble [revision_forecast()]
#'   would return, with its `"dropped_test_rows"` attribute, or the error
#'   condition it would raise.
#' @export
revision_forecast_multi <- function(train_data, test_data, specs, taus,
                                    smoothed_target = TRUE,
                                    lagged_term_list = NULL,
                                    temporal_resol = "daily",
                                    lambda = 0.1, gamma = 0.1,
                                    lp_solver = LP_SOLVER,
                                    value_type = "count",
                                    working_scale,
                                    model_save_dir = default_model_save_dir(),
                                    indicator = "testdata", signal = "",
                                    geo_level = "state", signal_suffix = "",
                                    training_end_date = "",
                                    training_days = 365,
                                    train_models = TRUE,
                                    make_predictions = TRUE,
                                    model_backend = c("quantreg", "quantgen"),
                                    time_limit = NULL,
                                    save_models = c("per_fit", "bundle", "none"),
                                    bundle_name = "models_bundle.rds",
                                    n_cores = 1L,
                                    revision_offset = TRUE,
                                    extras_penalty = c("fixed", "pivotal"),
                                    extras_c = 1.1,
                                    extras_clip = NULL) {
  taus <- normalize_taus(taus)
  model_backend <- match.arg(model_backend)
  extras <- check_extras_options(extras_penalty, extras_c, extras_clip, model_backend)
  save_models <- match.arg(save_models)
  working_scale <- check_working_scale(working_scale)
  if (!is.list(specs)) stop("specs must be a list of specs.")
  train_data <- as.data.frame(train_data)
  test_data <- as.data.frame(test_data)
  if (!all(c("report_date", "target_date") %in% names(train_data))) {
    stop("train_data needs report_date and target_date columns, so that only rows ",
         "whose target is known by training_end_date are used.")
  }
  if (!identical(save_models, "per_fit") && !isTRUE(train_models)) {
    stop("train_models = FALSE needs save_models = \"per_fit\" (cached models are ",
         "per-fit files).")
  }

  # Row-wise training cutoff, evaluated once. With an empty training_end_date
  # revision_forecast() defaults to each spec's latest report date, so the
  # cutoff is then resolved per spec below.
  shared_cutoff <- !(length(training_end_date) == 0L ||
                       (length(training_end_date) == 1L &&
                          identical(as.character(training_end_date), "")))
  if (shared_cutoff) {
    shared_end <- validate_training_end_date(training_end_date, default = NA)
    shared_keep <- train_data$report_date <= as.Date(shared_end) &
      train_data$target_date <= as.Date(shared_end)
    shared_keep <- !is.na(shared_keep) & shared_keep
  }

  if (is.null(lagged_term_list)) {
    if (temporal_resol == "daily") {
      lagged_term_list <- c(1, 7)
    } else if (temporal_resol == "weekly") {
      lagged_term_list <- c(7, 14)
    } else {
      stop("Invalid temporal_resol value. Choose 'weekly' or 'daily'.")
    }
  }
  check_lagged_term_list(lagged_term_list, temporal_resol)
  response <- if (smoothed_target) "log_value_target_7dav" else "log_value_target"
  offset <- revision_offset_column(revision_offset, smoothed_target)
  for (frame in list(train_data, test_data)) {
    if (!is.null(offset) && !(offset %in% names(frame))) {
      stop("revision_offset = TRUE needs the offset column '", offset, "' in train_data and test_data.")
    }
  }
  basic_cols <- c("reference_date", "lag", "report_date")
  extra_cols <- c("value_slope_diff", "value_7dav_diff")
  contract_cols <- c("lag", "target_lag", "ref_7dav_value", "ref_slope_value")
  n_cores <- as.integer(n_cores)
  if (length(n_cores) != 1L || is.na(n_cores) || n_cores < 1L) {
    stop("n_cores must be one positive integer.")
  }

  one <- function(spec) {
    spec_taus <- if (is.null(spec$taus)) taus else normalize_taus(spec$taus)
    spec_predict <- if (is.null(spec$make_predictions)) make_predictions else
      isTRUE(spec$make_predictions)
    geo <- if (is.null(spec$geo)) "ma" else spec$geo
    test_lag_group <- if (is.null(spec$test_lag_group)) "" else spec$test_lag_group
    rows <- as.integer(spec$train_rows)
    if (shared_cutoff) {
      end_date <- shared_end
      rows <- rows[shared_keep[rows]]
    } else {
      end_date <- validate_training_end_date(
        "", default = max(train_data$report_date[rows]))
      keep <- train_data$report_date[rows] <= as.Date(end_date) &
        train_data$target_date[rows] <= as.Date(end_date)
      rows <- rows[!is.na(keep) & keep]
    }
    if (length(rows) < 10) stop("Not enough data to train.")
    params_list <- spec$params_list
    if (is.null(params_list)) {
      params_list <- create_params_list(train_data[rows, "lag", drop = FALSE],
                                        lagged_term_list, temporal_resol)
    }
    # Only the columns the fit reads (model columns, and those of the fitting
    # contract); values are the same as subsetting every column.
    train <- train_data[rows, intersect(names(train_data), unique(c(
      basic_cols, params_list, extra_cols, response, offset, contract_cols))), drop = FALSE]
    rownames(train) <- NULL
    fit_contract <- list(
      training_end_date = as.character(as.Date(end_date)),
      training_days = as.numeric(training_days),
      test_lag_group = as.character(test_lag_group),
      temporal_resol = temporal_resol,
      target_lag = if ("target_lag" %in% names(train)) {
        sort(unique(as.numeric(train$target_lag)))
      } else NA_real_,
      weight_anchors = if (all(c("ref_7dav_value", "ref_slope_value") %in% names(train))) {
        anchors <- unique(train[c("lag", "ref_7dav_value", "ref_slope_value")])
        anchors <- anchors[do.call(order, unname(anchors)), , drop = FALSE]
        rownames(anchors) <- NULL
        rlang::hash(anchors)
      } else NA_character_
    )

    selected <- unique(c(basic_cols, params_list, extra_cols, response, offset))
    train <- train[, selected]
    train <- train[stats::complete.cases(train), , drop = FALSE]
    if (!nrow(train)) {
      warning(sprintf(
        "No training rows after preprocessing [geo=%s lag_group=%s]; skipping",
        geo, test_lag_group))
      return(list(result = tibble::tibble(), bundled = list()))
    }

    test <- test_data[as.integer(spec$test_rows), intersect(names(test_data), unique(c(
      "geo_value", basic_cols, params_list, response, offset))), drop = FALSE]
    rownames(test) <- NULL
    needed <- unique(c(params_list, offset))
    dropped_test_rows <- incomplete_test_rows(test[0, , drop = FALSE], needed)
    if (spec_predict) {
      dropped_test_rows <- incomplete_test_rows(test, needed)
      if (nrow(dropped_test_rows)) {
        message(sprintf(
          "%d test row(s) not forecast: missing predictor values [geo=%s lag_group=%s]",
          nrow(dropped_test_rows), geo, test_lag_group))
      }
      complete <- stats::complete.cases(test[, unique(c(needed, basic_cols)), drop = FALSE])
      test <- test[complete, unique(c(basic_cols, params_list, response, offset)), drop = FALSE]
      rownames(test) <- NULL
    }

    results <- list()
    bundled <- list()
    for (l in lambda) {
      for (g in gamma) {
        if (identical(save_models, "per_fit")) {
          model_path <- generate_filename(indicator = indicator, signal = signal,
                                          geo_level = geo_level, signal_suffix = signal_suffix,
                                          lambda = l, gamma = g,
                                          training_end_date = end_date,
                                          training_days = training_days,
                                          geo = geo, value_type = value_type,
                                          test_lag_group = test_lag_group, tau = "_all",
                                          model_save_dir = model_save_dir)
          if (model_backend != "quantgen") {
            model_path <- sub("\\.rds$", paste0("_backend_", model_backend, ".rds"), model_path)
          }
          obj <- get_model(model_path, train, params_list, response, spec_taus,
                           l, g, lp_solver, train_models,
                           model_backend = model_backend, time_limit = time_limit,
                           fit_contract = fit_contract, offset = offset,
                           extras_penalty = extras$penalty, extras_c = extras$c,
                           extras_clip = extras$clip)
        } else {
          obj <- fit_model_unsaved(train, params_list, response, spec_taus, l, g,
                                   lp_solver, model_backend, time_limit, offset = offset,
                                   extras_penalty = extras$penalty, extras_c = extras$c,
                                   extras_clip = extras$clip)
          if (identical(save_models, "bundle")) {
            bundled[[length(bundled) + 1L]] <- list(
              geo = geo, test_lag_group = test_lag_group, lambda = l, gamma = g,
              taus = spec_taus, fit_contract = fit_contract, model = obj)
          }
        }
        if (spec_predict && nrow(test)) {
          results[[length(results) + 1L]] <- get_prediction(
            test, spec_taus, params_list, response, obj, make_evaluation = TRUE)
        }
      }
    }
    result <- dplyr::bind_rows(results)
    if (nrow(result)) {
      result <- exponentiate_preds(result, spec_taus, working_scale = working_scale)
      result <- add_reporting_wis(result, spec_taus, response, working_scale)
    }
    result <- tibble::as_tibble(result)
    attr(result, "dropped_test_rows") <- dropped_test_rows
    list(result = result, bundled = bundled)
  }

  run_one <- function(spec) {
    tryCatch(one(spec), error = function(e) list(result = e, bundled = list()))
  }
  fitted <- if (n_cores > 1L && length(specs) > 1L) {
    parallel::mclapply(specs, run_one, mc.cores = n_cores, mc.preschedule = TRUE)
  } else {
    lapply(specs, run_one)
  }
  # A worker that dies (rather than raising an R error) returns a try-error.
  out <- lapply(fitted, function(x) {
    if (inherits(x, "try-error")) simpleError(as.character(x)) else x$result
  })
  if (identical(save_models, "bundle")) {
    bundle <- unlist(
      lapply(fitted, function(x) {
        if (is.list(x) && !inherits(x, "try-error")) x$bundled
      }),
      recursive = FALSE
    )
    if (length(bundle)) save_model_atomically(bundle, file.path(model_save_dir, bundle_name))
  }
  out
}

# get_model() without the cache: the same fit and attributes, not written to
# disk (used by revision_forecast_multi() when models are bundled or unsaved).
fit_model_unsaved <- function(train_data, covariates, response, taus, lambda, gamma,
                              lp_solver, model_backend, time_limit = NULL, offset = NULL,
                              extras_penalty = "fixed", extras_c = 1.1, extras_clip = NULL) {
  x <- as.matrix(train_data[covariates])
  storage.mode(x) <- "double"
  y <- offset_response(train_data, response, offset)
  weights <- observation_weights(train_data, gamma)
  if (model_backend == "quantreg") {
    obj <- fit_quantreg_lasso(x, y, taus = taus, lambda = lambda,
                              case_weights = weights, standardize = TRUE,
                              extras_penalty = extras_penalty, extras_c = extras_c)
  } else {
    if (!requireNamespace("quantgen", quietly = TRUE)) {
      stop("The optional 'quantgen' package is required only when model_backend='quantgen'. ",
           "Install quantgen or use the default model_backend='quantreg'.")
    }
    quantgen_args <- list(x, y, tau = taus, lambda = lambda, standardize = TRUE,
                          lp_solver = lp_solver, intercept = TRUE, weights = weights)
    if (!is.null(time_limit)) quantgen_args$time_limit <- time_limit
    obj <- do.call(quantgen::quantile_lasso, quantgen_args)
  }
  attr(obj, "gamma") <- gamma
  attr(obj, "lambda") <- lambda
  attr(obj, "lp_solver") <- lp_solver
  attr(obj, "model_backend") <- model_backend
  attr(obj, "offset") <- offset
  if (!is.null(extras_clip)) attr(obj, "extras_clip") <- extras_clip_bounds(x, extras_clip)
  obj
}
