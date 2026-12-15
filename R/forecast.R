#' Revision Forecast Based on Training and Testing Data
#'
#' This function trains a forecast model for a given geographical location
#' and lag set. It assumes that the input training and testing data are
#' already well-filtered: the caller selects the training window, the test
#' rows and the lag group. It also evaluates forecast accuracy using the
#' weighted interval score (WIS).
#'
#' One model is fitted (or loaded from the cache) for every combination of
#' the values in `lambda` and `gamma`. With `make_predictions = TRUE` the
#' forecasts of all combinations are stacked in the result, with `lambda` and
#' `gamma` columns identifying each one.
#'
#' @param train_data A data frame containing the training dataset, with
#'   `report_date` and `target_date` columns. Rows reported after
#'   `training_end_date`, or whose target matures after it, are dropped before
#'   fitting. It must already contain the weighting features added by
#'   [add_weights_related()], with anchors built by [create_weight_anchors()]
#'   at the forecast origin.
#' @param test_data A data frame containing the testing dataset. It must
#'   contain the response column; rows whose target is not yet available carry
#'   `NA` there and receive an `NA` WIS.
#' @param smoothed_target Logical; use the seven-day-average target response
#'   when `TRUE`, or the unsmoothed target response when `FALSE`. This option
#'   selects a prepared response column; it does not smooth data in this function.
#' @param taus A numeric vector specifying the quantiles for prediction
#'   intervals. Duplicate levels are removed while preserving first-occurrence
#'   order.
#' @param params_list Character vector of predictor columns. These columns form
#'   the model design matrix and, when supplied, replace automatic predictor
#'   selection. When `NULL`, the vector is built by [create_params_list()].
#' @param lagged_term_list A numeric vector specifying the lag values for which reported
#'                 values on the reference date are considered in model training.
#' @param temporal_resol Character; either `"daily"` or `"weekly"` resolution.
#' @param model_backend Quantile-regression backend. `"quantreg"` is the
#'   default, using standardized predictors and weighted lasso fits.
#'   `"quantgen"` retains the previous optional solver.
#' @param time_limit Optional solver time limit passed to the `quantgen`
#'   backend. It is ignored by the default `quantreg` backend.
#' @param revision_offset Logical. When `TRUE`, the model is fitted to the
#'   remaining revision \eqn{R = Z^* - Z_\ell}{R = Z* - Z_l}, where
#'   \eqn{Z_\ell}{Z_l} is the provisional value at the target's smoothing
#'   level (`log_value_7dav` with `smoothed_target = TRUE`, `log_value_raw`
#'   otherwise), entered as a fixed offset (coefficient one, not penalized);
#'   predictions add \eqn{Z_\ell}{Z_l} back, so they stay on the target's
#'   working scale (default). `FALSE` fits the target directly.
#' @template train_models-template
#' @template make_predictions-template
#' @template model_save_dir-template
#' @template indicator-template
#' @template signal-template
#' @template test_lag_group-template
#' @template lp_solver-template
#' @template geo_level-template
#' @template geo-template
#' @template signal_suffix-template
#' @template lambda-template
#' @template gamma-template
#' @template value_type-template
#' @template log1p_scale_recorded-template
#' @template extras-template
#' @template training_end_date-template
#' @template training_days-template
#'
#' @return A tibble containing forecasts and, when the completed revision value
#'   is available, `wis_reporting`, the WIS of the reporting-scale predictions
#'   against the target in reported units. It is empty when
#'   `make_predictions` is `FALSE` or no test row has all its predictors.
#'   Test rows left out because a predictor is missing are listed, with the
#'   reason, in the `"dropped_test_rows"` attribute (see
#'   [incomplete_test_rows()]), and their count is reported with `message()`.
#'
#' @importFrom dplyr %>%
#' @export
revision_forecast <- function(train_data, test_data, taus,
                              smoothed_target=TRUE,
                              lagged_term_list=NULL,
                              params_list=NULL,
                              temporal_resol="daily",
                              lambda = 0.1, gamma = 0.1,
                              lp_solver=LP_SOLVER, test_lag_group="",
                              geo="ma", value_type="count",
                              log1p_scale = NULL,
                              model_save_dir=default_model_save_dir(),
                              indicator="testdata", signal="",
                              geo_level="state", signal_suffix="",
                              training_end_date="",
                              training_days=365,
                              train_models = TRUE,
                              make_predictions=TRUE,
                              model_backend = c("quantreg", "quantgen"),
                              time_limit = NULL,
                              revision_offset = TRUE,
                              extras_penalty = c("fixed", "pivotal"),
                              extras_c = 1.1,
                              extras_clip = NULL) {

  taus <- normalize_taus(taus)
  model_backend <- match.arg(model_backend)
  log1p_scale <- resolve_log1p_scale(log1p_scale, train_data, test_data)
  check_forecast_log1p_scales(log1p_scale, train_data, test_data)
  check_forecast_upper_bounds(train_data, test_data)
  extras <- check_extras_options(extras_penalty, extras_c, extras_clip, model_backend)

  if (!all(c("report_date", "target_date") %in% names(train_data))) {
    stop("train_data needs report_date and target_date columns, so that only rows ",
         "whose target is known by training_end_date are used.")
  }
  training_end_date <- validate_training_end_date(
    training_end_date,
    default = max(train_data$report_date)
  )
  # A training row must be reported, and its target must have matured, by the
  # training end date; a later target would be information from the future.
  train_data <- train_data %>%
    filter(report_date <= as.Date(training_end_date),
           target_date <= as.Date(training_end_date))
  if (nrow(train_data) < 10) {
    stop("Not enough data to train.")
  }

  lagged_term_list <- default_lagged_term_list(lagged_term_list, temporal_resol)
  check_lagged_term_list(lagged_term_list, temporal_resol)
  if (is.null(params_list)) {
    params_list <- create_params_list(train_data, lagged_term_list, temporal_resol)
  }

  fit_contract <- forecast_fit_contract(train_data, training_end_date, training_days,
                                        test_lag_group, temporal_resol, log1p_scale)

  if (smoothed_target) {
    response <- "log_value_target_7dav"
  } else {
    response <- "log_value_target"
  }
  offset <- revision_offset_column(revision_offset, smoothed_target)
  check_offset_columns(offset, train_data, test_data)

  train_data <- complete_training_rows(train_data, params_list, response, offset)
  # Renumber the rows as this function always has (saved models keep the row
  # labels in their residuals); revision_forecast_multi() keeps its own labels.
  rownames(train_data) <- NULL
  if (!nrow(train_data)) {
    warning(sprintf(
      "No training rows after preprocessing [geo=%s lag_group=%s]; skipping",
      geo, test_lag_group
    ))
    return(tibble::tibble())
  }

  selected_test <- forecast_test_rows(test_data, params_list, response, offset,
                                      make_predictions, geo, test_lag_group, log1p_scale)
  test_data <- selected_test$test

  # Fit (or load) one model per lambda-gamma combination; predict with each
  # only when requested, so a training-only call still saves every model.
  test_data_list <- list()
  for (l in lambda) {
    for (g in gamma) {
      model_path <- model_cache_path(model_save_dir, indicator, signal, geo_level,
                                     signal_suffix, l, g, training_end_date, training_days,
                                     geo, value_type, test_lag_group, model_backend)
      obj <- get_model(model_path, train_data, params_list, response, taus,
                       l, g, lp_solver, train_models,
                       model_backend = model_backend, time_limit = time_limit,
                       fit_contract = fit_contract, offset = offset,
                       extras_penalty = extras$penalty, extras_c = extras$c,
                       extras_clip = extras$clip)

      # Every test row may lack a predictor; the models are still fitted
      # and saved, and this group then has no forecasts.
      if (make_predictions && nrow(test_data)) {
        test_data_list <- append(test_data_list, list(
          get_prediction(test_data, taus, params_list, obj)
        ))
      }
    }
  }

  finish_forecast(test_data_list, taus, response, log1p_scale, selected_test$dropped)
}

# Columns a fit and its forecasts read.
FIT_BASIC_COLS <- c("reference_date", "lag", "report_date")
FIT_WEIGHT_COLS <- c("value_slope_diff", "value_7dav_diff")

# The training rows of one fit: its model columns, rows with a missing value
# dropped.
complete_training_rows <- function(train, params_list, response, offset) {
  train <- train[, unique(c(FIT_BASIC_COLS, params_list, FIT_WEIGHT_COLS, response, offset)),
                 drop = FALSE]
  train[stats::complete.cases(train), , drop = FALSE]
}

# The test rows of one fit that have every predictor (and the offset), and the
# rows left out (see incomplete_test_rows()), reported with a message. Without
# predictions the test rows are returned unchanged and none are left out.
forecast_test_rows <- function(test, params_list, response, offset, make_predictions,
                               geo, test_lag_group, log1p_scale = NULL) {
  needed <- unique(c(params_list, offset))
  if (!make_predictions) {
    return(list(test = test, dropped = incomplete_test_rows(test[0, , drop = FALSE], needed)))
  }
  dropped <- incomplete_test_rows(test, needed)
  if (nrow(dropped)) {
    message(sprintf(
      "%d test row(s) not forecast: missing predictor values [geo=%s lag_group=%s]",
      nrow(dropped), geo, test_lag_group))
  }
  complete <- stats::complete.cases(test[, unique(c(needed, FIT_BASIC_COLS)), drop = FALSE])
  scale_cols <- intersect(c(if (is.null(log1p_scale)) "log1p_scale", "upper_bound"), names(test))
  test <- test[complete, unique(c(FIT_BASIC_COLS, params_list, response, offset, scale_cols)), drop = FALSE]
  rownames(test) <- NULL
  list(test = test, dropped = dropped)
}

# File of a cached model, before get_model() adds the contract hash.
model_cache_path <- function(model_save_dir, indicator, signal, geo_level, signal_suffix,
                             lambda, gamma, training_end_date, training_days, geo,
                             value_type, test_lag_group, model_backend) {
  model_path <- generate_filename(indicator = indicator, signal = signal,
                                  geo_level = geo_level, signal_suffix = signal_suffix,
                                  lambda = lambda, gamma = gamma,
                                  training_end_date = training_end_date,
                                  training_days = training_days, geo = geo,
                                  value_type = value_type, test_lag_group = test_lag_group,
                                  model_save_dir = model_save_dir)
  if (model_backend == "quantgen") return(model_path)
  sub("\\.rds$", paste0("_backend_", model_backend, ".rds"), model_path)
}

# Stack the forecasts of one fit, add the reporting-scale predictions and WIS,
# and attach the left-out test rows.
finish_forecast <- function(results, taus, response, log1p_scale, dropped) {
  result <- dplyr::bind_rows(results)
  if (nrow(result)) {
    row_shift <- row_log1p_scale(log1p_scale, result)
    row_bound <- row_upper_bound(result)
    result <- exponentiate_preds(result, taus, log1p_scale = row_shift, upper_bound = row_bound)
    result <- add_reporting_wis(result, taus, response, row_shift, row_bound)
    result$log1p_scale <- row_shift
  }
  result <- tibble::as_tibble(result)
  attr(result, "dropped_test_rows") <- dropped
  result
}

# Settings a cached model must share with the forecast call before it is reused
# (see get_model()); the response, predictors and data are added there.
# `train_data` holds the training rows after the cutoff filter.
forecast_fit_contract <- function(train_data, training_end_date, training_days,
                                  test_lag_group, temporal_resol, log1p_scale = NULL) {
  list(
    training_end_date = as.character(as.Date(training_end_date)),
    training_days = as.numeric(training_days),
    test_lag_group = as.character(test_lag_group),
    temporal_resol = temporal_resol,
    log1p_scale = recorded_log1p_scales(log1p_scale, train_data),
    upper_bound = recorded_upper_bounds(train_data),
    target_lag = if ("target_lag" %in% names(train_data)) {
      sort(unique(as.numeric(train_data$target_lag)))
    } else NA_real_,
    # The forecast context the observation weights were anchored to.
    weight_anchors = if (all(c("ref_7dav_value", "ref_slope_value") %in% names(train_data))) {
      anchors <- unique(as.data.frame(train_data)[c("lag", "ref_7dav_value", "ref_slope_value")])
      anchors <- anchors[do.call(order, unname(anchors)), , drop = FALSE]
      rownames(anchors) <- NULL
      rlang::hash(anchors)
    } else NA_character_
  )
}

#' Test rows that cannot be forecast because a predictor is missing
#'
#' [revision_forecast()] forecasts only test rows with every predictor and key
#' column present. This function lists the rows it leaves out, so a caller can
#' report them instead of losing them silently. A lagged feature is missing,
#' for example, when the reference date `k` days earlier has no report.
#'
#' @param test_data Test data frame, as passed to [revision_forecast()].
#' @param params_list Character vector of predictor columns.
#' @return A data frame with one row per left-out test row: the identifying
#'   columns present in `test_data` (`geo_value`, `reference_date`,
#'   `report_date`, `lag`), `missing_features` (the missing columns, separated
#'   by `;`), and `reason` (`"missing lagged feature"` when every missing
#'   column is a lag-derived feature, otherwise `"missing predictor"`).
#' @export
incomplete_test_rows <- function(test_data, params_list) {
  key_cols <- intersect(c("geo_value", "reference_date", "report_date", "lag"),
                        names(test_data))
  checked <- intersect(unique(c(params_list, "reference_date", "lag", "report_date")),
                       names(test_data))
  test_data <- as.data.frame(test_data)
  missing <- is.na(test_data[, checked, drop = FALSE])
  dropped <- which(rowSums(missing) > 0)
  out <- test_data[dropped, key_cols, drop = FALSE]
  missing_features <- vapply(dropped, function(i) paste(checked[missing[i, ]], collapse = ";"),
                             character(1))
  lagged <- vapply(strsplit(missing_features, ";", fixed = TRUE),
                   function(cols) length(cols) > 0 && all(grepl("_lag[0-9]+$", cols)),
                   logical(1))
  out$missing_features <- missing_features
  out$reason <- ifelse(lagged, "missing lagged feature", "missing predictor")
  rownames(out) <- NULL
  out
}

validate_genuine_event_options <- function(df, genuine_training,
                                           genuine_testing) {
  if (!is.logical(genuine_training) || length(genuine_training) != 1L ||
      is.na(genuine_training)) {
    stop("genuine_training must be one non-missing logical value.")
  }
  if (!is.logical(genuine_testing) || length(genuine_testing) != 1L ||
      is.na(genuine_testing)) {
    stop("genuine_testing must be one non-missing logical value.")
  }
  if ((genuine_training || genuine_testing) &&
      !("genuine_event" %in% names(df))) {
    stop(paste0(
      "A logical genuine_event column is required when genuine_training or ",
      "genuine_testing is TRUE. Set both parameters to FALSE to use all rows."
    ))
  }
  if ((genuine_training || genuine_testing) &&
      !is.logical(df$genuine_event)) {
    stop("genuine_event must be a logical column containing TRUE, FALSE, or NA.")
  }
  invisible(TRUE)
}

# An unset training_end_date: NULL, a zero-length value or "".
is_empty_date <- function(x) {
  length(x) == 0L || (length(x) == 1L && identical(as.character(x), ""))
}

# Resolve and validate the training cutoff shared by the forecasting entry
# points. Only delphirf_nowcast_preprocessed() has an explicit forecast origin,
# so only that caller
# can enforce that the cutoff is not later than the origin.
validate_training_end_date <- function(training_end_date, default,
                                       forecast_origin = NULL) {
  if (is_empty_date(training_end_date)) training_end_date <- default
  if (length(training_end_date) != 1L) {
    stop("training_end_date must be empty or one valid date.", call. = FALSE)
  }
  training_end_date <- tryCatch(
    suppressWarnings(as.Date(training_end_date)),
    error = function(e) as.Date(NA)
  )
  if (is.na(training_end_date)) {
    stop("training_end_date must be empty or one valid date.", call. = FALSE)
  }
  if (!is.null(forecast_origin)) {
    forecast_origin <- tryCatch(
      suppressWarnings(as.Date(forecast_origin)),
      error = function(e) as.Date(NA)
    )
    if (length(forecast_origin) != 1L || is.na(forecast_origin)) {
      stop("forecast_origin must be one valid date.", call. = FALSE)
    }
    if (training_end_date > forecast_origin) {
      stop("training_end_date cannot be after the forecast origin.", call. = FALSE)
    }
  }
  training_end_date
}

#' Cross-Validation for Forecast Revision
#'
#' This function performs cross-validation to optimize WIS for forecast revision.
#' It trains forecast models for a given geographical location and a lag set.
#' It evaluates different combinations of lambda, gamma, and lag padding values
#' across multiple folds.
#'
#' The function first keeps rows inside the training window: `report_date` on
#' or before `training_end_date`, and `target_date` in
#' (`training_end_date - training_days`, `training_end_date`]. Rows are then
#' eligible validation rows are then restricted to the exact `test_lag` range
#' and, when requested, to genuine events. After deterministic date/lag sorting,
#' those rows are assigned to folds in turn (row 1 to fold 1, row 2 to fold 2,
#' and so on). Training retains the full date-filtered data so `lag_pad` can add
#' neighbouring lags. The folds are not ordered in time: a validation fold can
#' lie between training rows. The function is intended for hyperparameter
#' tuning within one training window, not for prospective evaluation.
#' Candidates are compared by `wis_reporting`, the WIS in reported units,
#' aggregated over all validation rows or with equal weight per location. If
#' fewer validation rows than requested folds are available, the number of
#' folds is reduced to the number of eligible rows with a warning.
#'
#' Fold models are tuning by-products: unless `model_save_dir` is given, they
#' are written to a temporary directory that is removed when the function
#' returns, so tuning never touches the shared model cache.
#'
#' @param df Data frame containing the input data, with the weighting features
#'   added by [add_weights_related()] (anchors from [create_weight_anchors()]
#'   at `training_end_date`).
#' @param test_lag Numeric vector specifying the test lag(s).
#' @param taus Numeric vector of quantiles to estimate. Duplicate levels are
#'   removed while preserving first-occurrence order.
#' @param lambda_candidates Numeric vector of lambda values to try.
#' @param gamma_candidates Numeric vector of gamma values to try.
#' @param lag_pad_candidates Numeric vector of lag padding values to try. For a
#'   test lag range `[a, b]` and candidate `p`, training uses lags from `a - p`
#'   through `b + p`, while validation remains restricted to `[a, b]`.
#' @param lagged_term_list Optional numeric vector of positive lag values, in
#'   days, to include in the model.
#' @param params_list Optional character vector naming predictor columns. These
#'   columns form the model design matrix and, when supplied, replace automatic
#'   predictor selection. When `NULL`, the vector is built by
#'   [create_params_list()].
#' @param smoothed_target Logical; use the seven-day-average target response
#'   when `TRUE`, or the unsmoothed target response when `FALSE`.
#' @param temporal_resol Character; either "daily" or "weekly" resolution.
#' @param n_folds Integer, number of cross-validation folds.
#' @param score_aggregation How to aggregate reporting-scale WIS across
#'   validation rows. `"all_rows"` (default) averages every scored row together.
#'   `"equal_locations"` first averages within each `geo_value`, then averages
#'   those location scores so every location has equal weight. With no
#'   `geo_value` column, the data are treated as one location.
#' @param genuine_training Logical; if `TRUE`, use only rows whose
#'   `genuine_event` value is `TRUE` in each cross-validation training fold.
#' @param genuine_testing Logical; if `TRUE`, use only rows whose
#'   `genuine_event` value is `TRUE` in each validation fold.
#' @param model_backend Quantile-regression backend passed to
#'   [revision_forecast()].
#' @param time_limit Optional solver time limit passed to the `quantgen`
#'   backend.
#' @param revision_offset Logical; fit the remaining revision with the
#'   provisional value as a fixed offset (see [revision_forecast()]).
#' @param model_save_dir Directory for the fold models. `NULL` (default) uses
#'   a temporary directory removed on exit.
#' @template indicator-template
#' @template lp_solver-template
#' @template signal-template
#' @template geo_level-template
#' @template geo-template
#' @template signal_suffix-template
#' @template value_type-template
#' @template log1p_scale_recorded-template
#' @template extras-template
#' @template training_end_date-template
#' @template training_days-template
#'
#' @return A list with `best_lambda`, `best_gamma` and `best_lag_pad`, the
#'   combination with the lowest mean WIS across folds (all three `NULL` when
#'   no combination could be scored), and `scores`, a data frame with one row
#'   per candidate: `lambda`, `gamma`, `lag_pad` and `mean_wis_reporting`
#'   (`NA` when the candidate could not be scored).
#'
#' @importFrom dplyr filter
#'
#' @export
#'
cv_revision_forecast <- function(df, test_lag, taus=TAUS,
                                 smoothed_target=TRUE,
                                 lagged_term_list=NULL,
                                 params_list=NULL,
                                 temporal_resol="daily",
                                 lambda_candidates = c(0.01, 0.1, 1),
                                 gamma_candidates = c(0.1, 1, 10),
                                 lag_pad_candidates = c(0, 1, 2, 3),
                                 lp_solver=LP_SOLVER,
                                 geo="ma", value_type="count",
                                 log1p_scale = NULL,
                                 model_save_dir=NULL,
                                 indicator="testdata", signal="",
                                 geo_level="state", signal_suffix="",
                                 training_end_date="",
                                 training_days=365,
                                 n_folds = 5,
                                 genuine_training = TRUE,
                                 genuine_testing = TRUE,
                                 model_backend = c("quantreg", "quantgen"),
                                 time_limit = NULL,
                                 revision_offset = TRUE,
                                 extras_penalty = c("fixed", "pivotal"),
                                 extras_c = 1.1,
                                 extras_clip = NULL,
                                 score_aggregation = c("all_rows", "equal_locations")) {
  taus <- normalize_taus(taus)
  score_aggregation <- match.arg(score_aggregation)
  model_backend <- match.arg(model_backend)
  extras <- check_extras_options(extras_penalty, extras_c, extras_clip, model_backend)
  log1p_scale <- resolve_log1p_scale(log1p_scale, df)
  validate_genuine_event_options(df, genuine_training, genuine_testing)
  if (is.null(model_save_dir)) {
    model_save_dir <- tempfile("delphirf-cv-")
    on.exit(unlink(model_save_dir, recursive = TRUE), add = TRUE)
  }

  training_end_date <- validate_training_end_date(
    training_end_date,
    default = max(df$report_date, na.rm = TRUE)
  )
  training_start_date <- training_end_date - training_days
  df <- df %>%
    filter(
      report_date <= training_end_date,
      target_date > training_start_date,
      target_date <= training_end_date
    )

  if (length(n_folds) != 1L || is.na(n_folds) || n_folds < 1L ||
      n_folds != as.integer(n_folds)) {
    stop("n_folds must be one positive integer.", call. = FALSE)
  }
  n_folds <- as.integer(n_folds)

  # Assign folds only among rows that can actually be used for validation.
  # Keep the full date-filtered data for training so lag padding can add
  # neighbouring lags around the exact validation range.
  df$.cv_row_id <- seq_len(nrow(df))
  validation_pool <- data_filteration(test_lag, df, 0)
  if (genuine_testing) {
    validation_pool <- validation_pool[
      !is.na(validation_pool$genuine_event) & validation_pool$genuine_event,
      , drop = FALSE
    ]
  }
  if (nrow(validation_pool)) {
    ordering_columns <- intersect(
      c("reference_date", "report_date", "target_date", "lag"),
      names(validation_pool)
    )
    validation_order <- do.call(
      order,
      c(unname(validation_pool[ordering_columns]), list(na.last = TRUE))
    )
    validation_pool <- validation_pool[validation_order, , drop = FALSE]
  }

  if (!nrow(validation_pool)) {
    warning("No rows are eligible for cross-validation at test_lag.",
            call. = FALSE)
    effective_n_folds <- 0L
  } else {
    effective_n_folds <- min(n_folds, nrow(validation_pool))
    if (effective_n_folds < n_folds) {
      warning(
        sprintf(
          "Only %d rows are eligible for cross-validation; using %d folds instead of %d.",
          nrow(validation_pool), effective_n_folds, n_folds
        ),
        call. = FALSE
      )
    }
  }
  folds <- rep(seq_len(effective_n_folds), length.out = nrow(validation_pool))

  best_lambda <- NULL
  best_gamma <- NULL
  best_pad <- NULL
  best_score <- Inf
  candidate_scores <- list()

  # The lag group's label in model file names: "8", or "8_14" for a range.
  prefix_for_lag <- paste(as.character(test_lag[seq_len(min(2L, length(test_lag)))]),
                          collapse = "_")
  for (lambda in lambda_candidates) {
    for (gamma in gamma_candidates) {
      for (lag_pad in lag_pad_candidates){

        scored_rows <- list()
        for (fold in seq_len(effective_n_folds)) {
          validation_data <- validation_pool[folds == fold, , drop = FALSE]
          training_data <- df[
            !(df$.cv_row_id %in% validation_data$.cv_row_id),
            , drop = FALSE
          ]
          if (genuine_training) {
            training_data <- training_data[
              !is.na(training_data$genuine_event) & training_data$genuine_event,
              , drop = FALSE
            ]
          }

          train_data <- data_filteration(test_lag, training_data, lag_pad)
          val_data <- validation_data

          train_data$.cv_row_id <- NULL
          val_data$.cv_row_id <- NULL

          if (nrow(train_data) < 10L || nrow(val_data) == 0L) next

          results <- revision_forecast(
            train_data = train_data, test_data = val_data, taus = taus,
            smoothed_target = smoothed_target,
            lagged_term_list = lagged_term_list,
            params_list = params_list,
            temporal_resol = temporal_resol,
            lambda = lambda, gamma = gamma, lp_solver = lp_solver,
            test_lag_group = prefix_for_lag, geo = geo,
            value_type = value_type, log1p_scale = log1p_scale,
            model_save_dir = model_save_dir,
            indicator = indicator, signal = signal, geo_level = geo_level,
            signal_suffix = signal_suffix,
            training_end_date = training_end_date,
            training_days = training_days,
            train_models = TRUE, make_predictions = TRUE,
            model_backend = model_backend, time_limit = time_limit,
            revision_offset = revision_offset,
            extras_penalty = extras$penalty, extras_c = extras$c,
            extras_clip = extras$clip
          )

          if (nrow(results) && "wis_reporting" %in% names(results)) {
            keep_cols <- intersect(c("wis_reporting", "geo_value"), names(results))
            scored_rows[[length(scored_rows) + 1L]] <- results[keep_cols]
          }
        }

        scored <- dplyr::bind_rows(scored_rows)
        avg_score <- if (nrow(scored)) {
          scored <- scored[is.finite(scored$wis_reporting), , drop = FALSE]
          if (!nrow(scored)) {
            NA_real_
          } else if (score_aggregation == "equal_locations" &&
                     "geo_value" %in% names(scored)) {
            if (anyNA(scored$geo_value)) {
              stop("score_aggregation = \"equal_locations\" requires non-missing geo_value.",
                   call. = FALSE)
            }
            location_scores <- vapply(
              split(scored$wis_reporting, as.character(scored$geo_value), drop = TRUE),
              mean, numeric(1)
            )
            mean(location_scores)
          } else {
            mean(scored$wis_reporting)
          }
        } else {
          NA_real_
        }
        candidate_scores[[length(candidate_scores) + 1L]] <- data.frame(
          lambda = lambda, gamma = gamma, lag_pad = lag_pad,
          mean_wis_reporting = if (is.finite(avg_score)) avg_score else NA_real_)

        if (is.na(avg_score)) {
          avg_score <- Inf
        }

        if (avg_score < best_score) {
          best_score <- avg_score
          best_gamma <- gamma
          best_pad <- lag_pad
          best_lambda <- lambda
          }
      }# lag_pad candidates
    } # gamma candidates
  } # lambda candidates
  return(list(best_lambda = best_lambda, best_gamma = best_gamma, best_lag_pad = best_pad,
              scores = do.call(rbind, candidate_scores)))
}

#' Produce DelphiRF nowcasts from preprocessed data
#'
#' This lower-level entry point fits and applies DelphiRF models to the reporting
#' triangle returned by [data_preprocessing()]. Most users should call
#' [delphirf_nowcast()] for one operational origin or [delphirf_backtest()] for
#' multiple historical origins; those functions accept a raw revision archive
#' and perform preprocessing automatically.
#'
#' With origin `c = testing_start_date` and training end date `e` (equal to
#' `c` unless `training_end_date` is given):
#'
#' - training rows have `report_date <= e` and a target that matured inside the
#'   training window, `e - training_days < target_date <= e`;
#' - test rows are every row of `df` with `report_date >= c`. There is no upper
#'   limit, so pass only the releases you want forecast: to forecast a window
#'   of `w` days, keep rows with `report_date < c + w` in `df`.
#'
#' Rows with a reporting lag at or beyond the target lag are already removed
#' by [data_preprocessing()].
#'
#' If every gap between the distinct `lag` values in `df` is 7 days,
#' `temporal_resol` is switched to `"weekly"` with a message.
#'
#' Each test lag group is fitted separately on the training rows whose lag is
#' within `lag_pad` of the group. By default, every distinct test lag below the
#' target lag is fitted as its own group. Pass `test_lag_groups` to combine
#' lags into explicit ranges.
#'
#' @param df A data frame from [data_preprocessing()], with `target_date` and
#'   `report_date` columns.
#' @param testing_start_date A character or Date object giving the forecast
#'   origin.
#' @param genuine_training Logical; if `TRUE`, train only on rows whose
#'   `genuine_event` value is `TRUE`. These are raw reports with usable
#'   observed values, including unchanged repeated reports; raw-but-missing
#'   reports and grid-created rows are excluded.
#' @param genuine_testing Logical; if `TRUE`, predict only rows whose
#'   `genuine_event` value is `TRUE`.
#' @param model_backend Quantile-regression backend. `"quantreg"` is the
#'   default, using standardized predictors and weighted lasso fits.
#'   `"quantgen"` preserves the previous optional implementation.
#' @param time_limit Optional solver time limit passed to the `quantgen`
#'   backend.
#' @param revision_offset Logical; fit the remaining revision with the
#'   provisional value as a fixed offset (see [revision_forecast()]).
#' @param taus A numeric vector of quantiles for probabilistic forecasting.
#'   Duplicate levels are removed while preserving first-occurrence order.
#' @param lagged_term_list Optional numeric vector of positive lag values, in
#'   days, to include as predictors.
#' @param params_list Optional character vector naming predictor columns. These
#'   columns form the model design matrix and, when supplied, replace automatic
#'   predictor selection. When `NULL`, the vector is built by
#'   [create_params_list()].
#' @param test_lag_groups A vector of test lag groups to process: single lags
#'   (`"3"`) or ranges (`"15-21"`). `NULL` (default) gives one group per lag,
#'   for every lag of the test rows below their target lag.
#' @param lag_pad A numeric padding value, a two-element vector giving
#'   `c(left_pad, right_pad)`, or a named list of such values by test lag group.
#'   For a test lag range `[a, b]`, training uses rows with lags from
#'   `a - left_pad` through `b + right_pad`, while predictions remain restricted
#'   to `[a, b]`. A scalar supplies the same padding on both sides (default:
#'   `LAG_PAD`).
#' @param smoothed_target Logical; use the seven-day-average target response
#'   when `TRUE`, or the unsmoothed target response when `FALSE`.
#' @param temporal_resol Character; either "daily" or "weekly" resolution.
#' @template train_models-template
#' @template make_predictions-template
#' @template model_save_dir-template
#' @template indicator-template
#' @template lp_solver-template
#' @template signal-template
#' @template geo_level-template
#' @template geo-template
#' @template signal_suffix-template
#' @template lambda-template
#' @template gamma-template
#' @template value_type-template
#' @param log1p_scale Scale `a` of the working-scale transformation
#'   `z = log1p(x / a)`. `NULL` (default) is adaptive at the forecast origin;
#'   see [log1p_scale_at_origin()].
#' @template extras-template
#' @template training_end_date-template
#' @template training_days-template
#'
#' @details Lag groups with fewer than ten eligible training rows, or with no
#'   test rows, are skipped rather than stopping forecasts for the remaining
#'   groups.
#' @return A tibble containing the available forecasts across requested lag
#'   groups. Its `"dropped_test_rows"` attribute lists the test rows left out
#'   because a predictor is missing (see [incomplete_test_rows()]), with a
#'   `test_lag_group` column; it is a 0x0 data frame when no row was left out.
#'
#' @importFrom dplyr %>% filter bind_rows
#' @export
delphirf_nowcast_preprocessed <- function(df, testing_start_date, taus=TAUS,
                     test_lag_groups=NULL,
                     smoothed_target=TRUE,
                     lagged_term_list=NULL,
                     params_list=NULL,
                     lambda=LAMBDA, gamma=GAMMA, lag_pad=LAG_PAD,
                     temporal_resol="daily",
                     lp_solver=LP_SOLVER,
                     geo="ma", value_type="count",
                     log1p_scale = NULL,
                     model_save_dir=default_model_save_dir(),
                     indicator="testdata", signal="",
                     geo_level="state", signal_suffix="",
                     training_end_date="",
                     training_days=365,
                     train_models = TRUE,
                     make_predictions = TRUE,
                     genuine_training=TRUE,
                     genuine_testing=TRUE,
                     model_backend = c("quantreg", "quantgen"),
                     time_limit = NULL,
                     revision_offset = TRUE,
                     extras_penalty = c("fixed", "pivotal"),
                     extras_c = 1.1,
                     extras_clip = NULL) {

  taus <- normalize_taus(taus)
  testing_start_date <- as.Date(testing_start_date)
  model_backend <- match.arg(model_backend)
  extras <- check_extras_options(extras_penalty, extras_c, extras_clip, model_backend)
  scale <- log1p_scale_at_origin(log1p_scale, testing_start_date, list(df))
  log1p_scale <- scale$log1p_scale
  df <- scale$frames[[1]]
  validate_genuine_event_options(df, genuine_training, genuine_testing)

  effective_training_end_date <- validate_training_end_date(
    training_end_date,
    default = testing_start_date,
    forecast_origin = testing_start_date
  )

  geo_train_data <- df %>%
    dplyr::filter(.data$report_date <= testing_start_date) %>%
    dplyr::filter(.data$report_date <= effective_training_end_date) %>%
    dplyr::filter(.data$target_date <= effective_training_end_date) %>%
    dplyr::filter(.data$target_date > effective_training_end_date - training_days)
  if (genuine_training) {
    geo_train_data <- geo_train_data %>%
      dplyr::filter(!is.na(.data$genuine_event) & .data$genuine_event)
  }
  # Similarity weights compare training rows with the reporting context at
  # this origin: one anchor per lag from every row reported by the origin,
  # whether or not its target has matured or it is a genuine report.
  weight_anchors <- create_weight_anchors(df, testing_start_date)
  geo_train_data <- add_weights_related(geo_train_data, weight_anchors)

  geo_test_data <- df %>%
    dplyr::filter(.data$report_date >= testing_start_date)
  if (genuine_testing) {
    geo_test_data <- geo_test_data %>%
      dplyr::filter(!is.na(.data$genuine_event) & .data$genuine_event)
  }

  # Default: one group per lag, for every lag forecast before the target lag.
  if (is.null(test_lag_groups)) {
    test_lags <- geo_test_data$lag
    if ("target_lag" %in% names(geo_test_data)) {
      test_lags <- test_lags[test_lags < geo_test_data$target_lag]
    }
    test_lag_groups <- as.character(sort(unique(test_lags)))
  }

  test_data_list <- list()
  dropped_list <- list()

  # Split the test lag group if it's a range (e.g., "15-21")
  for (test_lag_group in test_lag_groups) {

    # "3" is one lag; "15-21" is a range.
    test_lag <- as.integer(strsplit(as.character(test_lag_group), "-")[[1]])

    # Retrieve hyperparameters for the given test lag group
    l_p <- handle_hyperparam(lag_pad, test_lag_group)
    l <- handle_hyperparam(lambda, test_lag_group)
    g <- handle_hyperparam(gamma, test_lag_group)

    train_data <- data_filteration(test_lag, geo_train_data, l_p)
    # Sparse reporting cadences can leave an individual lag group with too
    # few genuine revisions. Skip that group instead of aborting the entire
    # location/origin forecast; revision_forecast() requires at least 10 rows.
    if (nrow(train_data) < 10) next
    test_data <- data_filteration(test_lag, geo_test_data, 0)
    if (nrow(test_data) == 0) next

    results <- revision_forecast(
      train_data = train_data, test_data = test_data, taus = taus,
      smoothed_target = smoothed_target,
      lagged_term_list = lagged_term_list, params_list = params_list,
      temporal_resol = temporal_resol,
      lambda = l, gamma = g, lp_solver = lp_solver,
      test_lag_group = test_lag_group, geo = geo, value_type = value_type,
      log1p_scale = log1p_scale,
      model_save_dir = model_save_dir, indicator = indicator, signal = signal,
      geo_level = geo_level, signal_suffix = signal_suffix,
      training_end_date = as.character(effective_training_end_date),
      training_days = training_days, train_models = train_models,
      make_predictions = make_predictions,
      model_backend = model_backend, time_limit = time_limit,
      revision_offset = revision_offset,
      extras_penalty = extras$penalty, extras_c = extras$c,
      extras_clip = extras$clip
    )

    test_data_list <- append(test_data_list, list(results))
    group_dropped <- attr(results, "dropped_test_rows")
    if (!is.null(group_dropped) && nrow(group_dropped)) {
      group_dropped$test_lag_group <- as.character(test_lag_group)
      dropped_list <- append(dropped_list, list(group_dropped))
    }
  }
  result <- tibble::as_tibble(bind_rows(test_data_list))
  # A 0x0 data frame when nothing was left out, as the high-level wrappers return.
  attr(result, "dropped_test_rows") <- as.data.frame(bind_rows(dropped_list))
  return(result)

}
