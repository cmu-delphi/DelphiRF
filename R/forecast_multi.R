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
                                    log_shift = NULL,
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
  log_shift <- resolve_log_shift(log_shift, train_data, test_data)
  check_forecast_log_shifts(log_shift, train_data, test_data)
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
  shared_cutoff <- !is_empty_date(training_end_date)
  if (shared_cutoff) {
    shared_end <- validate_training_end_date(training_end_date, default = NA)
    shared_keep <- train_data$report_date <= as.Date(shared_end) &
      train_data$target_date <= as.Date(shared_end)
    shared_keep <- !is.na(shared_keep) & shared_keep
  }

  lagged_term_list <- default_lagged_term_list(lagged_term_list, temporal_resol)
  check_lagged_term_list(lagged_term_list, temporal_resol)
  response <- if (smoothed_target) "log_value_target_7dav" else "log_value_target"
  offset <- revision_offset_column(revision_offset, smoothed_target)
  check_offset_columns(offset, train_data, test_data)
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
      FIT_BASIC_COLS, params_list, FIT_WEIGHT_COLS, response, offset, contract_cols,
      if (is.null(log_shift)) "log_shift"))),
      drop = FALSE]
    rownames(train) <- NULL
    fit_contract <- forecast_fit_contract(train, end_date, training_days,
                                          test_lag_group, temporal_resol, log_shift)

    train <- complete_training_rows(train, params_list, response, offset)
    if (!nrow(train)) {
      warning(sprintf(
        "No training rows after preprocessing [geo=%s lag_group=%s]; skipping",
        geo, test_lag_group))
      return(list(result = tibble::tibble(), bundled = list()))
    }

    test <- test_data[as.integer(spec$test_rows), intersect(names(test_data), unique(c(
      "geo_value", FIT_BASIC_COLS, params_list, response, offset,
      intersect(c(if (is.null(log_shift)) "log_shift", "upper_bound"), names(test_data))))),
      drop = FALSE]
    rownames(test) <- NULL
    selected_test <- forecast_test_rows(test, params_list, response, offset, spec_predict,
                                        geo, test_lag_group, log_shift)
    test <- selected_test$test

    results <- list()
    bundled <- list()
    for (l in lambda) {
      for (g in gamma) {
        if (identical(save_models, "per_fit")) {
          model_path <- model_cache_path(model_save_dir, indicator, signal, geo_level,
                                         signal_suffix, l, g, end_date, training_days,
                                         geo, value_type, test_lag_group, model_backend)
          obj <- get_model(model_path, train, params_list, response, spec_taus,
                           l, g, lp_solver, train_models,
                           model_backend = model_backend, time_limit = time_limit,
                           fit_contract = fit_contract, offset = offset,
                           extras_penalty = extras$penalty, extras_c = extras$c,
                           extras_clip = extras$clip)
        } else {
          obj <- fit_model(model_inputs(train, params_list, response, offset, g),
                           spec_taus, l, g, lp_solver, model_backend,
                           time_limit = time_limit, offset = offset,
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
    list(result = finish_forecast(results, spec_taus, response, log_shift,
                                  selected_test$dropped),
         bundled = bundled)
  }

  run_one <- function(spec) {
    tryCatch(one(spec), error = function(e) list(result = e, bundled = list()))
  }
  fitted <- if (n_cores > 1L && length(specs) > 1L) {
    parallel::mclapply(specs, run_one, mc.cores = n_cores, mc.preschedule = TRUE)
  } else {
    lapply(specs, run_one)
  }
  # Do not mix conditions into the list of successful forecast tables. Wait
  # for all workers, then fail the batch once with every failed spec identified.
  failures <- lapply(fitted, function(x) {
    if (inherits(x, "try-error")) return(simpleError(as.character(x)))
    if (is.list(x) && inherits(x$result, "error")) return(x$result)
    NULL
  })
  failed <- which(!vapply(failures, is.null, logical(1)))
  if (length(failed)) {
    details <- vapply(failed, function(i) {
      sprintf("spec %d: %s", i, conditionMessage(failures[[i]]))
    }, character(1))
    stop(sprintf("%d batch fit(s) failed: %s",
                 length(failed), paste(details, collapse = "; ")), call. = FALSE)
  }
  out <- lapply(fitted, `[[`, "result")
  if (identical(save_models, "bundle")) {
    bundle <- unlist(
      lapply(fitted, `[[`, "bundled"),
      recursive = FALSE
    )
    if (length(bundle)) save_model_atomically(bundle, file.path(model_save_dir, bundle_name))
  }
  out
}
