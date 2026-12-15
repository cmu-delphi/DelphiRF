# Validate quantile levels once and preserve the first occurrence of each one.
normalize_taus <- function(taus) {
  taus <- as.numeric(taus)
  if (!length(taus) || any(!is.finite(taus)) || any(taus <= 0 | taus >= 1)) {
    stop("taus must lie strictly between zero and one.")
  }
  unique(taus)
}

#' Filter Training and Testing Data Based on Lag
#'
#' This function filters the input data based on the specified test lag and lag padding.
#' The lag padding can be either a single value (applied symmetrically) or a vector of two values,
#' specifying separate left and right padding.
#'
#' @param test_lag Numeric or vector, the reference lag used for filtering.
#' @param data Data frame containing the lagged data to be filtered.
#' @param lag_pad Numeric or vector, specifying the lag padding. If a single value is provided,
#'   it is applied symmetrically. If a vector of length two is provided, the first element is used
#'   for left padding and the second for right padding.
#' @return The rows whose reporting lag falls in the padded lag interval.
#'
#' @importFrom rlang .data
#'
#' @export
data_filteration <- function(test_lag, data, lag_pad) {
  if (length(lag_pad) > 2) {
    warning("lag_pad has more than two elements. Only the first two will be used.")
  }
  if (length(test_lag) > 2) {
    warning("test_lag has more than two elements. Only the first two will be used.")
  }
  # One value applies to both ends; two give c(left, right).
  pad <- rep_len(lag_pad, 2L)
  lags <- rep_len(test_lag, 2L)
  data %>% filter(.data$lag >= lags[1] - pad[1] & .data$lag <= lags[2] + pad[2])
}

#' Rearrange quantile predictions to prevent crossing
#'
#' Sorts each row of a prediction matrix while retaining the same fitted values.
#'
#' @param predictions Numeric matrix with rows as observations and columns as
#'   ordered quantile levels.
#' @return A numeric matrix whose rows are nondecreasing.
#' @export
rearrange_quantile_predictions <- function(predictions) {
  predictions <- as.matrix(predictions)
  if (!is.numeric(predictions)) {
    stop("predictions must be numeric.")
  }
  if (ncol(predictions) <= 1L || nrow(predictions) == 0L) return(predictions)
  # Increasing rearrangement is the row-wise empirical quantile function.  It
  # preserves the multiset of fitted values while enforcing Q(tau_j) <=
  # Q(tau_k) whenever tau_j < tau_k.
  t(apply(predictions, 1L, sort, na.last = TRUE))
}

#' Generate predictions from a fitted model
#'
#' @param test_data Data frame containing model predictors.
#' @param taus Numeric vector of quantile levels. Duplicate levels are removed
#'   while preserving first-occurrence order.
#' @param covariates Character vector naming predictor columns.
#' @param obj A fitted model object supporting [stats::predict()].
#' @return A tibble containing the input prediction rows, fitted quantiles,
#'   and model metadata. Reporting-scale evaluation is added by the forecasting
#'   functions after predictions are transformed back to reported units.
#' @importFrom stats predict coef
#' @export
get_prediction <- function(test_data, taus, covariates, obj) {
  taus <- normalize_taus(taus)
  # Ensure model object exists before prediction
  if (is.null(obj)) {
    stop("Model not found. Ensure the model is trained or loaded before prediction.")
  }

  # Generate predictions. A model fitted with `extras_clip` clips its
  # log-delta predictors to the stored training bounds first; test_data itself
  # is returned unchanged.
  newx <- clip_extras(as.matrix(test_data[covariates]), attr(obj, "extras_clip"))
  y_hat_all <- predict(obj, newx = newx)
  y_hat_all <- matrix(as.numeric(y_hat_all), nrow= dim(test_data)[1])
  # A model fitted to the remaining revision R = response - offset predicts R;
  # adding the offset back gives the response's quantiles.
  offset <- attr(obj, "offset")
  if (!is.null(offset)) {
    if (!(offset %in% colnames(test_data))) {
      stop("The model was fitted with offset column '", offset,
           "', which is missing from test_data.")
    }
    y_hat_all <- y_hat_all + as.numeric(test_data[[offset]])
  }
  if (length(taus) > 1L) {
    tau_order <- order(taus)
    ordered_predictions <- rearrange_quantile_predictions(y_hat_all[, tau_order, drop = FALSE])
    y_hat_all[, tau_order] <- ordered_predictions
  }
  test_data[paste0("predicted_tau", as.character(taus))] = y_hat_all

  # Add metadata columns to test data
  test_data$gamma <- attr(obj, "gamma")
  test_data$lambda <- attr(obj, "lambda")
  test_data$model_backend <- attr(obj, "model_backend")

  return(tibble::as_tibble(test_data))
}

#' Weighted interval score for a single observation
#'
#' Inlined from the evalcast package.
#'
#' @param taus Numeric vector of quantile levels.
#' @param residuals Numeric vector of (quantile_prediction - actual) values.
#' @keywords internal
weighted_interval_score <- function(taus, residuals) {
  # Twice the mean pinball loss.  In particular, when `taus = 0.5`,
  # this reduces exactly to absolute error and is symmetric in the sign of
  # the residual.  This matches evalcast::weighted_interval_score(), which
  # was used to produce the released paper results.
  mean(2 * pmax(
    taus * (-residuals),
    (1 - taus) * residuals
  ), na.rm = TRUE)
}

# Row-wise weighted interval score: twice the mean pinball loss over `taus`,
# the same quantity as weighted_interval_score() for each row.
interval_scores <- function(predictions, truth, taus) {
  predictions <- as.matrix(predictions)
  if (!nrow(predictions)) return(numeric(0))
  residuals <- predictions - as.numeric(truth)
  loss <- 2 * pmax(sweep(-residuals, 2L, taus, "*"), sweep(residuals, 2L, 1 - taus, "*"))
  scores <- rowMeans(loss, na.rm = TRUE)
  scores[is.nan(scores)] <- NA_real_
  scores
}

#' Evaluation of the test results based on WIS score
#'
#' @param test_data dataframe with a column containing the prediction results of
#'    each requested quantile. Each row represents an update with certain
#'    (reference_date, report_date, location) combination.
#' @template taus-template
#' @param response Character scalar naming the observed response column.
#' @param column Name of the WIS column to add.
#' @return `test_data` with a numeric WIS column added, computed on whatever
#'   scale `predicted_tau*` and `response` share.
#'
#' @export
evaluate <- function(test_data, taus, response, column = "wis") {
  taus <- normalize_taus(taus)
  pred_cols <- paste0("predicted_tau", taus)
  test_data[[column]] <- interval_scores(test_data[pred_cols], test_data[[response]], taus)
  test_data
}

# Scale `a` of the working-scale transformation z = log1p(x / a), where x is
# the single value column as given, or num / max(denom, num, 1).
# `allow_null`: NULL requests the adaptive default and is returned as is.
check_log1p_scale <- function(log1p_scale, allow_null = FALSE) {
  if (allow_null && is.null(log1p_scale)) return(NULL)
  if (!is.numeric(log1p_scale) || length(log1p_scale) != 1L || !is.finite(log1p_scale) ||
      log1p_scale <= 0) {
    stop("log1p_scale must be one positive number", if (allow_null) " or NULL (adaptive)",
         ": values are modelled as log1p(x / log1p_scale).", call. = FALSE)
  }
  as.numeric(log1p_scale)
}

#' Adaptive scale of the working-scale transformation
#'
#' The default `log1p_scale`: the median of the finite, positive values of `x`,
#' so that `log1p(x / a)` is measured relative to the series' typical level.
#'
#' @param x Numeric vector on the reporting scale: the single value column as
#'   given, or a two-column fraction.
#' @return One positive number: the median of `x[is.finite(x) & x > 0]`, or
#'   `1` when `x` has no positive value.
#' @export
adaptive_log1p_scale <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x) & x > 0]
  if (!length(x)) return(1)
  stats::median(x)
}

#' Set the working scale of prepared data at a forecast origin
#'
#' Prepared data carry the scale [data_preprocessing()] chose from every
#' release it was given. At a forecast origin, the adaptive scale must use
#' only the releases reported by then. This function re-transforms prepared
#' frames with that scale, as [delphirf_nowcast_preprocessed()] does, so a
#' caller that fits [revision_forecast()] itself can do the same before
#' computing observation weights.
#'
#' @param log1p_scale `NULL` for the adaptive scale, [adaptive_log1p_scale()] of
#'   `value_raw` over the genuine releases (`genuine_event`) reported on or
#'   before `origin` in all `frames`; or a positive number.
#' @param origin Forecast origin (a date).
#' @param frames List of prepared data frames.
#' @return A list with `log1p_scale`, the scale, and `frames`, the frames with
#'   their log columns and `log1p_scale` column recomputed (see
#'   [add_log_transformed()]). Frames without the `value_raw`, `genuine_event`
#'   and `report_date` columns are returned unchanged, with the scale they
#'   record (or `1`).
#' @export
log1p_scale_at_origin <- function(log1p_scale, origin, frames) {
  log1p_scale <- check_log1p_scale(log1p_scale, allow_null = TRUE)
  has_values <- vapply(frames, function(frame) {
    all(c("value_raw", "genuine_event", "report_date") %in% names(frame))
  }, logical(1))
  if (!length(frames) || !all(has_values)) {
    return(list(log1p_scale = do.call(resolve_log1p_scale, c(list(log1p_scale), frames)),
                frames = frames))
  }
  if (is.null(log1p_scale)) {
    log1p_scale <- adaptive_log1p_scale(unlist(lapply(frames, function(frame) {
      released <- frame$report_date <= as.Date(origin) &
        !is.na(frame$genuine_event) & frame$genuine_event
      frame$value_raw[!is.na(released) & released]
    })))
  }
  frames <- lapply(frames, function(frame) {
    recorded <- if ("log1p_scale" %in% names(frame)) unique(frame$log1p_scale) else NULL
    if (length(recorded) == 1L && isTRUE(all.equal(recorded, log1p_scale))) return(frame)
    out <- add_log_transformed(frame, log1p_scale = log1p_scale)
    if (tibble::is_tibble(frame)) tibble::as_tibble(out) else out
  })
  list(log1p_scale = log1p_scale, frames = frames)
}

# Check a requested scale against the `log1p_scale` column of prepared frames.
# NULL is returned as is: the scale is then read row by row (row_log1p_scale()),
# so data pooled across locations, each on its own scale, can be fitted
# together. A number must match every recorded value.
resolve_log1p_scale <- function(log1p_scale, ...) {
  log1p_scale <- check_log1p_scale(log1p_scale, allow_null = TRUE)
  recorded <- unique(unlist(lapply(list(...), function(frame) {
    if ("log1p_scale" %in% names(frame)) unique(as.numeric(frame$log1p_scale)) else NULL
  })))
  recorded <- recorded[!is.na(recorded)]
  if (any(!is.finite(recorded) | recorded <= 0)) {
    stop("The data's log1p_scale column must hold positive numbers.", call. = FALSE)
  }
  if (is.null(log1p_scale)) return(NULL)
  if (length(recorded) && !isTRUE(all.equal(recorded, rep(log1p_scale, length(recorded))))) {
    stop("log1p_scale = ", signif(log1p_scale, 6), " differs from the log1p_scale the data ",
         "were transformed with (", signif(recorded, 6), "). Re-transform them with ",
         "add_log_transformed() first.", call. = FALSE)
  }
  log1p_scale
}

# The scale of each row of `data`: the resolved number, else the row's
# `log1p_scale` column, else 1 (log1p(x)).
row_log1p_scale <- function(log1p_scale, data) {
  if (!is.null(log1p_scale)) return(rep(log1p_scale, nrow(data)))
  if ("log1p_scale" %in% names(data)) return(as.numeric(data$log1p_scale))
  rep(1, nrow(data))
}

# The scales represented by a prepared frame, for model contracts and
# forecast-only compatibility checks.
recorded_log1p_scales <- function(log1p_scale, data) {
  sort(unique(row_log1p_scale(log1p_scale, data)))
}

# Each location must be forecast on the scale its training rows were transformed
# with: a test row on another scale (for example forecast-only data prepared
# with a later adaptive scale) would be read on the wrong scale. A location
# with test rows but no training rows (a pooled fit serving a new location) may
# have any scale, as each row is returned on its own scale. Frames without a
# geo_value column are one series: every test scale must be a training scale.
check_forecast_log1p_scales <- function(log1p_scale, train_data, test_data) {
  if (!is.null(log1p_scale) || !nrow(train_data) || !nrow(test_data)) return(invisible(NULL))
  train_shift <- row_log1p_scale(NULL, train_data)
  test_shift <- row_log1p_scale(NULL, test_data)
  if ("geo_value" %in% names(train_data) && "geo_value" %in% names(test_data)) {
    # Location and exact scale (all 17 significant digits) of each row.
    key <- function(geo, shift) paste(as.character(geo), sprintf("%.17g", shift), sep = "\r")
    train_key <- key(train_data$geo_value, train_shift)
    test_geo <- as.character(test_data$geo_value)
    known <- test_geo %in% as.character(train_data$geo_value)
    test_key <- key(test_geo, test_shift)
    bad <- known & !test_key %in% train_key
  } else {
    bad <- !test_shift %in% train_shift
  }
  if (any(bad)) {
    stop("The test data's log1p_scale was not used to transform this model's training data. ",
         "Use the saved fit_contract$log1p_scale when preprocessing forecast-only data, ",
         "or refit the model for the new adaptive scale.", call. = FALSE)
  }
  invisible(NULL)
}

# One scale, or one per row of an `n`-row frame.
check_row_log1p_scale <- function(log1p_scale, n) {
  if (length(log1p_scale) == n && length(log1p_scale) != 1L) {
    log1p_scale <- as.numeric(log1p_scale)
    if (any(!is.finite(log1p_scale) | log1p_scale <= 0)) {
      stop("log1p_scale must hold positive numbers.", call. = FALSE)
    }
    return(log1p_scale)
  }
  check_log1p_scale(log1p_scale)
}

# Upper bound of reporting-scale values: one number or one per row of an
# `n`-row frame; NA means none.
check_upper_bound <- function(upper_bound, n) {
  if (is.logical(upper_bound) && all(is.na(upper_bound))) {
    upper_bound <- as.numeric(upper_bound)
  }
  valid_type <- (is.integer(upper_bound) || is.double(upper_bound)) &&
    !is.object(upper_bound)
  if (!valid_type || !length(upper_bound) %in% c(1L, n) ||
      any(is.nan(upper_bound) | (!is.na(upper_bound) &
                                  (!is.finite(upper_bound) | upper_bound <= 0)))) {
    stop("upper_bound must be NA (no bound) or a finite positive number, one or one per row.",
         call. = FALSE)
  }
  as.numeric(upper_bound)
}

# A user-supplied bound on reporting-scale predictions ([data_preprocessing()]
# and the high-level functions): NULL (the default for the input structure), NA
# (no bound), or one positive number.
check_upper_bound_arg <- function(upper_bound) {
  if (is.null(upper_bound)) return(NULL)
  bare_na <- is.logical(upper_bound) && length(upper_bound) == 1L && is.na(upper_bound)
  numeric_storage <- (is.integer(upper_bound) || is.double(upper_bound)) &&
    !is.object(upper_bound)
  numeric_na <- numeric_storage && length(upper_bound) == 1L &&
    is.na(upper_bound) && !is.nan(upper_bound)
  positive <- numeric_storage && length(upper_bound) == 1L &&
    is.finite(upper_bound) && upper_bound > 0
  if (!(bare_na || numeric_na || positive)) {
    stop("upper_bound must be NULL (1 for two value columns, none for one), NA (no bound) ",
         "or one finite positive number.", call. = FALSE)
  }
  as.numeric(upper_bound)
}

# The upper bound of each row of `data`: its `upper_bound` column, which
# data_preprocessing() writes (1 for a two-column fraction, NA for one value
# column), else none.
row_upper_bound <- function(data) {
  bound <- if ("upper_bound" %in% names(data)) {
    data$upper_bound
  } else {
    rep(NA_real_, nrow(data))
  }
  check_upper_bound(bound, nrow(data))
}

# Bounds represented by prepared rows, normalized for model contracts.
recorded_upper_bounds <- function(data) {
  sort(unique(row_upper_bound(data)), na.last = TRUE)
}

# A known location must be forecast with the same reporting-scale bound used
# for its training rows. A pooled model may serve a new location with its own
# bound, matching the adaptive-scale compatibility rule above.
check_forecast_upper_bounds <- function(train_data, test_data) {
  if (!nrow(train_data) || !nrow(test_data)) return(invisible(NULL))
  train_bound <- row_upper_bound(train_data)
  test_bound <- row_upper_bound(test_data)
  key <- function(geo, bound) paste(
    as.character(geo),
    ifelse(is.na(bound), "<none>", sprintf("%.17g", bound)),
    sep = "\r"
  )
  if ("geo_value" %in% names(train_data) && "geo_value" %in% names(test_data)) {
    train_key <- key(train_data$geo_value, train_bound)
    test_geo <- as.character(test_data$geo_value)
    known <- test_geo %in% as.character(train_data$geo_value)
    bad <- known & !key(test_geo, test_bound) %in% train_key
  } else {
    train_key <- key("", train_bound)
    bad <- !key("", test_bound) %in% train_key
  }
  if (any(bad)) {
    stop("The test data's upper_bound was not used to prepare this model's training data. ",
         "Use the saved fit_contract$upper_bound when preprocessing forecast-only data, ",
         "or refit the model for the new bound.", call. = FALSE)
  }
  invisible(NULL)
}

# Return working-scale values z to the reporting scale: a * expm1(z), never
# negative, and at most `upper_bound` where it is set.
to_reporting_scale <- function(x, log1p_scale, upper_bound = NA_real_) {
  x <- pmax(log1p_scale * expm1(x), 0)
  upper_bound <- rep_len(as.numeric(upper_bound), length(x))
  bounded <- !is.na(upper_bound)
  x[bounded] <- pmin(x[bounded], upper_bound[bounded])
  x
}

# Add `wis_reporting`: the WIS of the reporting-scale predictions against the
# target on the reporting scale. Expects exponentiate_preds() to have run.
add_reporting_wis <- function(test_data, taus, response, log1p_scale, upper_bound = NA_real_) {
  if (!response %in% names(test_data)) return(test_data)
  truth <- to_reporting_scale(test_data[[response]], log1p_scale, upper_bound)
  test_data$wis_reporting <- interval_scores(
    test_data[paste0("predicted_tau", taus)], truth, taus)
  test_data
}

#' Return predicted values to the reporting scale
#'
#' Inverts the response transformation `z = log1p(x / log1p_scale)` used during
#' preprocessing: predictions become `log1p_scale * expm1(z)`, never negative,
#' and at most `upper_bound` where one is given. Unsuffixed
#' `predicted_tau*` columns are returned on the reporting scale, while exact
#' model-scale values are retained in paired `predicted_tau*_working` columns.
#'
#' @param test_data dataframe with a column containing the prediction results of
#'    each requested quantile. Each row represents an update with certain
#'    (reference_date, report_date, location) combination.
#' @template taus-template
#' @param log1p_scale Positive scale `a` of the working-scale transformation
#'   `z = log1p(x / a)` (default `1`): one number, or one per row of
#'   `test_data`.
#' @param upper_bound Upper bound of the reporting-scale predictions: `NA`
#'   (default, none), or a positive number, one or one per row. The forecasting
#'   functions use the `upper_bound` column of [data_preprocessing()]: `1` for a
#'   two-column fraction, `NA` for a single value column.
#' @return `test_data` with `predicted_tau*` on the reporting scale and the
#'   model-scale values in `predicted_tau*_working`.
#'
#' @export
exponentiate_preds <- function(test_data, taus, log1p_scale = 1, upper_bound = NA_real_) {
  taus <- normalize_taus(taus)
  log1p_scale <- check_row_log1p_scale(log1p_scale, nrow(test_data))
  upper_bound <- check_upper_bound(upper_bound, nrow(test_data))
  pred_cols <- paste0("predicted_tau", taus)
  missing <- setdiff(pred_cols, names(test_data))
  if (length(missing)) {
    stop("Missing prediction columns: ", paste(missing, collapse = ", "))
  }
  working <- test_data[, pred_cols, drop = FALSE]
  names(working) <- paste0(pred_cols, "_working")
  test_data[pred_cols] <- lapply(test_data[pred_cols], function(column) {
    to_reporting_scale(as.numeric(column), log1p_scale, upper_bound)
  })
  test_data[names(working)] <- working
  return(test_data)
}

# Version of the feature construction a cached model depends on. Increase it
# whenever data_preprocessing() or create_params_list() changes what a
# predictor column means, so models fitted under the old meaning are rejected.
FEATURE_SCHEMA_VERSION <- 3L

# Response used in the fit. With an offset column Z, the model is fitted to the
# remaining revision R = response - Z, so Z enters with its coefficient fixed
# at one; get_prediction() adds Z back.
offset_response <- function(train_data, response, offset = NULL) {
  y <- as.numeric(train_data[[response]])
  if (is.null(offset)) return(y)
  if (!(offset %in% names(train_data))) {
    stop("Offset column '", offset, "' is missing from the training data.")
  }
  y - as.numeric(train_data[[offset]])
}

# Stop unless both frames hold the offset column (when there is one).
check_offset_columns <- function(offset, train_data, test_data) {
  if (!is.null(offset) && !(offset %in% names(train_data) && offset %in% names(test_data))) {
    stop("revision_offset = TRUE needs the offset column '", offset, "' in train_data and test_data.")
  }
}

# The offset column of `revision_offset = TRUE`: the provisional value at the
# smoothing level of the target (log_value_7dav for the seven-day-average
# target, log_value_raw otherwise).
revision_offset_column <- function(revision_offset, smoothed_target) {
  if (!is.logical(revision_offset) || length(revision_offset) != 1L || is.na(revision_offset)) {
    stop("revision_offset must be TRUE or FALSE.")
  }
  if (!revision_offset) return(NULL)
  if (smoothed_target) Y7DAV else YITL
}

observation_weights <- function(train_data, gamma) {
  normalize_difference <- function(x) {
    span <- max(x) - min(x)
    if (!is.finite(span) || span <= 0) return(rep(0, length(x)))
    (x - min(x)) / span
  }
  vec_7dav <- train_data[["value_7dav_diff"]]
  vec_slope <- train_data[["value_slope_diff"]]
  if (!is.null(vec_7dav) && !is.null(vec_slope)) {
    exp(-gamma * normalize_difference(vec_7dav) * normalize_difference(vec_slope))
  } else if (!is.null(vec_7dav)) {
    exp(-gamma * normalize_difference(vec_7dav))
  } else if (!is.null(vec_slope)) {
    exp(-gamma * normalize_difference(vec_slope))
  } else {
    NULL
  }
}

# Write a model to a temporary file beside its destination, then rename it,
# so a reader never sees a partly written model.
save_model_atomically <- function(obj, model_path) {
  create_dir_not_exist(dirname(model_path))
  temporary <- tempfile(paste0(".", basename(model_path), "."), tmpdir = dirname(model_path))
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(obj, file = temporary)
  if (!file.rename(temporary, model_path)) {
    stop("Could not move the fitted model into place: ", model_path, call. = FALSE)
  }
  invisible(model_path)
}

# The "extra" predictors of extras_penalty = "pivotal": the revision features
# log_delta_value_7dav_lag* and the week-of-month indicators W*_issue.
# extras_clip acts on the revision features only (the indicators are 0/1).
#
# Why: with one lambda shared by all predictors, the lasso penalty is fixed while
# the check loss grows with the number of training rows, so at the usual sample
# sizes these features are effectively unpenalized. The log-delta feature is
# built from first reports, which are noisy, and in single-location (Naive) fits
# both kinds were fitted to noise and added extreme forecasts; the newest
# forecast rows can also carry log-delta values far outside the training range,
# which the linear term then extrapolates.
EXTRAS_PATTERN <- "^log_delta_|^W[0-9]+_issue$"
EXTRAS_CLIP_PATTERN <- "^log_delta_"

check_extras_c <- function(extras_c) {
  if (length(extras_c) != 1L || !is.numeric(extras_c) || !is.finite(extras_c) || extras_c <= 0) {
    stop("extras_c must be one positive number.", call. = FALSE)
  }
}

# Validate the extras options once, at the user-facing entry points.
check_extras_options <- function(extras_penalty, extras_c, extras_clip, model_backend) {
  extras_penalty <- match.arg(extras_penalty, c("fixed", "pivotal"))
  if (identical(extras_penalty, "pivotal")) {
    if (!identical(model_backend, "quantreg")) {
      stop("extras_penalty = \"pivotal\" needs model_backend = \"quantreg\".", call. = FALSE)
    }
    check_extras_c(extras_c)
  }
  if (!is.null(extras_clip)) {
    if (length(extras_clip) != 2L || !is.numeric(extras_clip) || anyNA(extras_clip) ||
        extras_clip[1] < 0 || extras_clip[2] > 1 || extras_clip[1] >= extras_clip[2]) {
      stop("extras_clip must be NULL or two increasing probabilities in [0, 1].", call. = FALSE)
    }
    extras_clip <- as.numeric(extras_clip)
  }
  list(penalty = extras_penalty, c = as.numeric(extras_c), clip = extras_clip)
}

# The contract entries of the extras options; empty at the defaults, so models
# fitted with the defaults keep their contract and cache names.
extras_contract <- function(extras_penalty, extras_c, extras_clip) {
  c(if (identical(extras_penalty, "pivotal")) {
      list(extras_penalty = "pivotal", extras_c = as.numeric(extras_c))
    },
    if (!is.null(extras_clip)) list(extras_clip = as.numeric(extras_clip)))
}

# Clip bounds of the log-delta predictors: per column, the `probs` quantiles of
# its finite training values (columns with fewer than two are not clipped).
extras_clip_bounds <- function(x, probs) {
  columns <- grep(EXTRAS_CLIP_PATTERN, colnames(x), value = TRUE)
  bounds <- lapply(columns, function(column) {
    values <- x[, column]
    values <- values[is.finite(values)]
    if (length(values) < 2L) return(NULL)
    stats::quantile(values, probs, names = FALSE)
  })
  names(bounds) <- columns
  bounds <- bounds[!vapply(bounds, is.null, logical(1))]
  list(probs = as.numeric(probs), bounds = bounds)
}

# Clip the log-delta columns of a predictor matrix to stored bounds; NULL
# bounds (a model fitted without extras_clip) leave it unchanged.
clip_extras <- function(newx, extras_clip) {
  if (is.null(extras_clip)) return(newx)
  for (column in intersect(names(extras_clip$bounds), colnames(newx))) {
    b <- extras_clip$bounds[[column]]
    newx[, column] <- pmin(pmax(newx[, column], b[1]), b[2])
  }
  newx
}

# Stop unless a cached model was fitted under exactly the requested contract.
check_fit_contract <- function(obj, contract, model_path) {
  cached <- attr(obj, "fit_contract")
  if (is.null(cached)) {
    stop("Cached model ", model_path, " has no fitting contract (it was saved by ",
         "an older DelphiRF); refit it with train_models = TRUE.", call. = FALSE)
  }
  fields <- union(names(cached), names(contract))
  differing <- fields[!vapply(fields, function(field) {
    identical(cached[[field]], contract[[field]])
  }, logical(1))]
  if (length(differing)) {
    stop("Cached model ", model_path, " was fitted under a different contract; ",
         "differing field(s): ", paste(differing, collapse = ", "),
         ". Refit it with train_models = TRUE.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Retrieve or Train a Model
#'
#' This function retrieves a cached model if available or trains a new quantile regression model if necessary.
#' The trained model is saved with its `gamma`, `lambda`, `lp_solver`,
#' `model_backend` and `fit_contract` as attributes.
#'
#' Observation weights are `exp(-gamma * d)`, where `d` is the min-max
#' normalized `value_7dav_diff` multiplied by the normalized
#' `value_slope_diff` (see [add_weights_related()]); a column that is absent is
#' left out of the product.
#'
#' The fitting contract records everything the fitted coefficients depend on:
#' the response, the ordered predictors, `taus`, `lambda`, `gamma`, the
#' backend (and LP solver for `quantgen`), the feature-schema version, a
#' fingerprint of the training predictors, response and weights, and the
#' caller's `fit_contract` entries (such as the training cutoff and target
#' lag). The first eight characters of the contract's hash are added to the
#' file name (`..._c3f9a2b1.rds`), so every distinct fit has its own file and
#' a load finds exactly the matching one. The stored contract is checked again
#' on loading, and loading stops with the differing fields if it does not
#' match. Models are written atomically: to a temporary file in the same
#' folder, then renamed.
#'
#' @param model_path Path to the cached model file, before the contract hash
#'   is added.
#' @param train_data Data frame containing the training data.
#' @param response Name of the response variable.
#' @param taus Numeric vector of quantile levels between zero and one. Duplicate
#'   levels are removed while preserving first-occurrence order.
#' @template gamma-template
#' @template lambda-template
#' @template covariates-template
#' @template lp_solver-template
#' @template train_models-template
#' @param model_backend Quantile-regression backend. `"quantreg"` is the
#'   default; `"quantgen"` preserves the previous implementation.
#' @param time_limit Optional solver time limit for the `quantgen` backend.
#' @param fit_contract Named list of further settings the model depends on,
#'   added to the contract described above.
#' @param offset Optional name of an offset column. When given, the model is
#'   fitted to `response - offset` (the offset's coefficient is fixed at one),
#'   the column name is stored in the `offset` attribute and the contract, and
#'   [get_prediction()] adds the offset back.
#' @template extras-template
#' @return The trained or loaded model object, with its file in the
#'   `model_path` attribute. With `extras_clip`, the clip bounds are stored in
#'   its `extras_clip` attribute and applied by [get_prediction()]. Non-default
#'   extras options enter the contract; the defaults do not.
#'
#' @importFrom stringr str_interp
get_model <- function(model_path, train_data, covariates, response, taus,
                      lambda, gamma, lp_solver, train_models,
                      model_backend = c("quantreg", "quantgen"),
                      time_limit = NULL, fit_contract = list(), offset = NULL,
                      extras_penalty = "fixed", extras_c = 1.1, extras_clip = NULL) {
  model_backend <- match.arg(model_backend)
  inputs <- model_inputs(train_data, covariates, response, offset, gamma)
  # The offset enters the contract only when used, so models fitted without
  # one keep their cache names.
  if (!is.null(offset)) fit_contract <- c(fit_contract, list(offset = offset))
  # Likewise the extras options, only when they differ from the defaults.
  fit_contract <- c(fit_contract, extras_contract(extras_penalty, extras_c, extras_clip))
  contract <- c(fit_contract, list(
    response = response, covariates = as.character(covariates),
    taus = as.numeric(taus), lambda = as.numeric(lambda), gamma = as.numeric(gamma),
    model_backend = model_backend,
    lp_solver = if (model_backend == "quantgen") lp_solver else NA_character_,
    feature_schema = FEATURE_SCHEMA_VERSION,
    data_fingerprint = rlang::hash(list(x = unname(inputs$x), y = inputs$y,
                                        weights = inputs$weights))
  ))
  model_path <- sub("\\.rds$", paste0("_c", substr(rlang::hash(contract), 1L, 8L), ".rds"),
                    model_path)

  if (train_models || !file.exists(model_path)) {
    if (!train_models && !file.exists(model_path)) {
      warning(str_interp("user requested use of cached model but file ${model_path} does not exist; training new model"))
    }
    obj <- fit_model(inputs, taus, lambda, gamma, lp_solver, model_backend,
                     time_limit = time_limit, offset = offset,
                     extras_penalty = extras_penalty, extras_c = extras_c,
                     extras_clip = extras_clip)
    attr(obj, "fit_contract") <- contract
    save_model_atomically(obj, model_path)
  } else {
    message(str_interp("Loading from ${model_path}"))
    obj <- readRDS(model_path)
    check_fit_contract(obj, contract, model_path)
  }
  attr(obj, "model_path") <- model_path

  return(obj)
}

# The design matrix, response (minus the offset, if any) and observation
# weights of one fit.
model_inputs <- function(train_data, covariates, response, offset, gamma) {
  x <- as.matrix(train_data[covariates])
  storage.mode(x) <- "double"
  list(x = x, y = offset_response(train_data, response, offset),
       weights = observation_weights(train_data, gamma))
}

# Fit one model with the chosen backend and attach the attributes that
# get_prediction() reads. get_model() adds the contract and caches it;
# revision_forecast_multi() also uses it directly for unsaved and bundled fits.
fit_model <- function(inputs, taus, lambda, gamma, lp_solver, model_backend,
                      time_limit = NULL, offset = NULL, extras_penalty = "fixed",
                      extras_c = 1.1, extras_clip = NULL) {
  if (model_backend == "quantreg") {
    obj <- fit_quantreg_lasso(
      inputs$x, inputs$y, taus = taus, lambda = lambda, case_weights = inputs$weights,
      standardize = TRUE, extras_penalty = extras_penalty, extras_c = extras_c
    )
  } else {
    if (!requireNamespace("quantgen", quietly = TRUE)) {
      stop("The optional 'quantgen' package is required only when model_backend='quantgen'. ",
           "Install quantgen or use the default model_backend='quantreg'.")
    }
    quantgen_args <- list(
      inputs$x, inputs$y, tau = taus, lambda = lambda, standardize = TRUE,
      lp_solver = lp_solver, intercept = TRUE, weights = inputs$weights
    )
    if (!is.null(time_limit)) quantgen_args$time_limit <- time_limit
    obj <- do.call(quantgen::quantile_lasso, quantgen_args)
  }
  attr(obj, "gamma") <- gamma
  attr(obj, "lambda") <- lambda
  attr(obj, "lp_solver") <- lp_solver
  attr(obj, "model_backend") <- model_backend
  attr(obj, "offset") <- offset
  if (!is.null(extras_clip)) attr(obj, "extras_clip") <- extras_clip_bounds(inputs$x, extras_clip)
  obj
}

#' Fit weighted lasso quantile regressions with quantreg
#'
#' `quantreg` ignores its ordinary `weights` argument for penalized fits. This
#' adapter implements case-weighted check loss exactly by multiplying each
#' standardized design row (including the intercept) and its response by the
#' non-negative case weight before calling [quantreg::rq.fit.lasso()]. Since
#' the check loss is positively homogeneous,
#' `rho_tau(w * residual) = w * rho_tau(residual)` for `w >= 0`.
#' Linearly dependent predictor columns are omitted during fitting and assigned
#' zero coefficients in the returned model so that prediction still accepts the
#' original predictor matrix.
#'
#' `rq.fit.lasso` uses quantreg's Frisch-Newton interior-point solver, which can
#' stop with "singular design" on heavily tied data (for example many zero
#' counts and duplicated rows) even when the design has full rank. Only for that
#' failure, the same objective is solved with quantreg's simplex solver
#' ([quantreg::rq.fit.br()]). `rq.fit.lasso` minimizes
#' `sum_i rho_tau(y_i - x_i b) + sum_j lambda_j |b_j| / 2` (its penalty rows
#' enter the dual with weight 1/2); each penalized coefficient `j` therefore
#' contributes two pseudo-observations, rows `(lambda_j / 2) e_j` and
#' `-(lambda_j / 2) e_j` with response 0, whose check losses add to
#' `lambda_j |b_j| / 2` for every `tau`. A fit that the interior-point solver
#' completes is returned unchanged, as the same object; a model that used the
#' fallback records the solver of each quantile in `solvers`. A fallback entry
#' of `fits` has the fields of an `rq.fit.lasso` result (`coefficients`,
#' `residuals`, `tau`, `lambda`, `it`), with `it` (iteration counts) `NA`
#' because the simplex does not report them, followed by `solver` and
#' `fallback_reason`.
#'
#' @param x Numeric predictor matrix.
#' @param y Numeric response vector.
#' @param taus Quantile levels to fit. Duplicate levels are removed while
#'   preserving first-occurrence order.
#' @param lambda Non-negative lasso penalty. The intercept is unpenalized.
#' @param case_weights Optional non-negative observation weights.
#' @param standardize Whether to center and scale predictors before fitting.
#' @param extras_penalty `"fixed"` (default): every predictor gets `lambda`.
#'   `"pivotal"`: each predictor matching `log_delta_*` or `W*_issue` gets, at
#'   quantile level `tau`, the penalty
#'   `extras_c * sqrt(tau * (1 - tau)) * qnorm(1 - extras_alpha / (2 * p)) *
#'   sqrt(sum((w * x_j)^2))`, where `x_j` is its standardized column, `w` the
#'   case weights and `p` the number of fitted predictors. This is the pivotal
#'   penalty of Belloni and Chernozhukov (2011), with their simulated quantile
#'   of the score's maximum replaced by its Gaussian union bound
#'   `qnorm(1 - extras_alpha / (2 * p))`. The other predictors keep `lambda`.
#' @param extras_c Positive multiplier of the pivotal penalty (their `c`).
#' @param extras_alpha Level of the pivotal penalty's normal quantile (their
#'   `alpha`).
#' @return A `delphirf_quantreg_lasso` object. With `extras_penalty =
#'   "pivotal"` it also holds `extras_penalty`: the method, `extras_c`,
#'   `extras_alpha` and the penalty matrix (fitted predictors by quantile).
#' @references Belloni, A. and Chernozhukov, V. (2011). l1-penalized quantile
#'   regression in high-dimensional sparse models. *The Annals of Statistics*,
#'   39(1), 82-130. \doi{10.1214/10-AOS827}
#' @export
fit_quantreg_lasso <- function(x, y, taus, lambda = 0.1,
                               case_weights = NULL, standardize = TRUE,
                               extras_penalty = c("fixed", "pivotal"),
                               extras_c = 1.1, extras_alpha = 0.1) {
  extras_penalty <- match.arg(extras_penalty)
  pivotal <- identical(extras_penalty, "pivotal")
  if (pivotal) {
    check_extras_c(extras_c)
    if (length(extras_alpha) != 1L || !is.finite(extras_alpha) ||
        extras_alpha <= 0 || extras_alpha >= 1) {
      stop("extras_alpha must lie strictly between zero and one.")
    }
  }
  x <- as.matrix(x)
  storage.mode(x) <- "double"
  y <- as.numeric(y)
  taus <- normalize_taus(taus)
  if (nrow(x) != length(y)) stop("x and y have incompatible lengths.")
  if (!nrow(x) || !ncol(x)) stop("x must contain rows and predictors.")
  if (any(!is.finite(x)) || any(!is.finite(y))) {
    stop("x and y must be finite.")
  }
  if (length(lambda) != 1L || !is.finite(lambda) || lambda < 0) {
    stop("lambda must be one finite non-negative value.")
  }
  if (is.null(case_weights)) case_weights <- rep(1, nrow(x))
  case_weights <- as.numeric(case_weights)
  if (length(case_weights) != nrow(x) || any(!is.finite(case_weights)) ||
      any(case_weights < 0)) {
    stop("case_weights must be finite, non-negative, and match x rows.")
  }
  keep <- case_weights > 0
  if (!any(keep)) stop("At least one case weight must be positive.")
  x <- x[keep, , drop = FALSE]
  y <- y[keep]
  case_weights <- case_weights[keep]

  centers <- if (standardize) colMeans(x) else rep(0, ncol(x))
  scales <- if (standardize) apply(x, 2L, stats::sd) else rep(1, ncol(x))
  scales[!is.finite(scales) | scales <= sqrt(.Machine$double.eps)] <- 1
  standardized_x <- sweep(sweep(x, 2L, centers, "-"), 2L, scales, "/")
  design <- cbind(`(Intercept)` = 1, standardized_x)

  # rq.fit.lasso requires a full-rank design. Retain one column from each
  # linearly dependent set for fitting, then restore zero coefficients for the
  # omitted columns so prediction continues to accept the original matrix.
  design_qr <- qr(design, tol = sqrt(.Machine$double.eps), LAPACK = FALSE)
  active_columns <- sort(design_qr$pivot[seq_len(design_qr$rank)])
  dropped_columns <- setdiff(seq_len(ncol(design)), active_columns)
  fit_design <- design[, active_columns, drop = FALSE]

  # For non-negative w, rho_tau(w * (y - x beta)) equals
  # w * rho_tau(y - x beta). Scaling both y and the complete design row is
  # therefore an exact weighted-loss transformation; the lasso pseudo-rows
  # constructed inside rq.fit.lasso remain unweighted.
  weighted_design <- fit_design * case_weights
  weighted_y <- y * case_weights
  penalty <- c(0, rep(lambda, ncol(x)))[active_columns]
  if (pivotal) {
    # Pivotal penalty (Belloni and Chernozhukov 2011, Annals of Statistics
    # 39(1):82-130, doi:10.1214/10-AOS827): lambda_j(tau) = c * sqrt(tau(1-tau))
    # * z * ||w x_j||, the scale that column j's quantile score reaches from
    # noise alone, with z = qnorm(1 - alpha / (2p)) the Gaussian union bound in
    # place of their simulated quantile. A feature is kept only when its effect
    # exceeds that; predictors that are not extras keep the fixed lambda.
    is_extra <- c(FALSE, grepl(EXTRAS_PATTERN, colnames(x)))[active_columns]
    extras_z <- stats::qnorm(1 - extras_alpha / (2 * (ncol(weighted_design) - 1L)))
    extras_norm <- sqrt(colSums(weighted_design^2))
    penalty_for <- function(tau) {
      out <- penalty
      out[is_extra] <- extras_c * sqrt(tau * (1 - tau)) * extras_z * extras_norm[is_extra]
      out
    }
  }
  fits <- lapply(taus, function(tau) {
    if (pivotal) penalty <- penalty_for(tau)
    tryCatch(
      quantreg::rq.fit.lasso(
        weighted_design, weighted_y, tau = tau, lambda = penalty
      ),
      error = function(e) {
        # Only the interior-point solver's numerical failure; any other error
        # is raised as before.
        if (!is_interior_point_failure(e)) stop(e)
        lasso_by_simplex(weighted_design, weighted_y, tau, penalty,
                         conditionMessage(e))
      }
    )
  })
  solvers <- vapply(fits, function(fit) {
    if (is.null(fit$solver)) "interior point" else fit$solver
  }, character(1))
  names(solvers) <- paste0("tau", taus)
  active_coefficients <- vapply(
    fits, function(fit) as.numeric(fit$coefficients),
    numeric(length(active_columns))
  )
  coefficients <- matrix(0, nrow = ncol(design), ncol = length(taus))
  coefficients[active_columns, ] <- active_coefficients
  rownames(coefficients) <- colnames(design)
  colnames(coefficients) <- paste0("tau", taus)
  model <- list(coefficients = coefficients, taus = taus,
                centers = centers, scales = scales,
                predictor_names = colnames(x), fits = fits,
                training_weights = case_weights,
                dropped_predictors = colnames(design)[dropped_columns])
  # Recorded only when the fallback was used, so a model fitted entirely by
  # the interior-point solver is the same object as before the fallback.
  if (any(solvers != "interior point")) model$solvers <- solvers
  # Likewise recorded only for the pivotal extras penalty.
  if (pivotal) {
    penalties <- vapply(taus, penalty_for, numeric(length(active_columns)))
    penalties <- matrix(penalties, nrow = length(active_columns))
    dimnames(penalties) <- list(colnames(design)[active_columns], paste0("tau", taus))
    model$extras_penalty <- list(method = "pivotal", extras_c = extras_c,
                                 extras_alpha = extras_alpha, penalty = penalties)
  }
  structure(model, class = "delphirf_quantreg_lasso")
}

# quantreg's Frisch-Newton routines report a numerically singular step as
# "Error info = k in stepy2: singular design" (or stepy).
is_interior_point_failure <- function(e) {
  grepl("singular design|stepy", conditionMessage(e))
}

# Solve rq.fit.lasso's problem, min_b sum_i rho_tau(y_i - x_i b) +
# sum_j penalty_j |b_j| / 2, exactly with quantreg's simplex solver. For
# penalty_j > 0 the two pseudo-observations (penalty_j / 2 e_j, 0) and
# (-penalty_j / 2 e_j, 0) contribute rho_tau(-c) + rho_tau(c) = |c| with
# c = penalty_j b_j / 2.
lasso_by_simplex <- function(x, y, tau, penalty, reason = NULL) {
  penalized <- which(penalty > 0)
  pseudo <- diag(penalty / 2, nrow = ncol(x))[penalized, , drop = FALSE]
  augmented_x <- rbind(x, pseudo, -pseudo)
  augmented_y <- c(y, rep(0, 2L * length(penalized)))
  # Ties make the optimum non-unique; the simplex returns one optimal vertex.
  fit <- withCallingHandlers(
    quantreg::rq.fit.br(augmented_x, augmented_y, tau = tau),
    warning = function(w) {
      if (grepl("nonunique", conditionMessage(w))) invokeRestart("muffleWarning")
    }
  )
  coefficients <- as.numeric(fit$coefficients)
  names(coefficients) <- dimnames(x)[[2]]
  # The fields of an rq.fit.lasso result, in its order; the simplex reports no
  # iteration counts, so `it` is NA (of the same length), then the solver record.
  list(coefficients = coefficients,
       residuals = y - x %*% coefficients,
       tau = tau, lambda = penalty, it = rep(NA_integer_, 3L),
       solver = "simplex fallback", fallback_reason = reason)
}

#' Predict using a fitted DelphiRF quantile-lasso model
#'
#' @param object A fitted `delphirf_quantreg_lasso` object.
#' @param newx A matrix or data frame of predictor values. When it has column
#'   names, they must match the fitted predictors and are reordered to the
#'   training order before prediction. An unnamed matrix is interpreted by
#'   position.
#' @param ... Additional arguments, currently ignored.
#' @return A numeric vector or matrix of quantile predictions.
#' @export
predict.delphirf_quantreg_lasso <- function(object, newx, ...) {
  predictor_names <- object$predictor_names
  supplied_names <- colnames(newx)
  if (length(predictor_names) && !is.null(supplied_names)) {
    missing_predictors <- setdiff(predictor_names, supplied_names)
    unexpected_predictors <- setdiff(supplied_names, predictor_names)
    duplicated_predictors <- unique(supplied_names[duplicated(supplied_names)])
    if (length(missing_predictors) || length(unexpected_predictors) ||
        length(duplicated_predictors)) {
      problems <- c(
        if (length(missing_predictors)) {
          paste0("missing: ", paste(missing_predictors, collapse = ", "))
        },
        if (length(unexpected_predictors)) {
          paste0("unexpected: ", paste(unexpected_predictors, collapse = ", "))
        },
        if (length(duplicated_predictors)) {
          paste0("duplicated: ", paste(duplicated_predictors, collapse = ", "))
        }
      )
      stop("newx predictor mismatch (", paste(problems, collapse = "; "), ").",
           call. = FALSE)
    }
    newx <- newx[, predictor_names, drop = FALSE]
  }
  newx <- as.matrix(newx)
  storage.mode(newx) <- "double"
  if (ncol(newx) != length(object$centers)) {
    stop("newx does not have the fitted number of predictors.")
  }
  standardized_x <- sweep(
    sweep(newx, 2L, object$centers, "-"), 2L, object$scales, "/"
  )
  prediction <- cbind(`(Intercept)` = 1, standardized_x) %*%
    object$coefficients
  if (length(object$taus) == 1L) as.numeric(prediction) else prediction
}

#' Extract coefficients from a fitted DelphiRF quantile-lasso model
#'
#' @param object A fitted `delphirf_quantreg_lasso` object.
#' @param ... Additional arguments, currently ignored.
#' @return A named coefficient vector or coefficient matrix.
#' @export
coef.delphirf_quantreg_lasso <- function(object, ...) {
  if (length(object$taus) == 1L) {
    stats::setNames(as.numeric(object$coefficients),
                    rownames(object$coefficients))
  } else {
    object$coefficients
  }
}

#' Construct filename for model with given parameters
#'
#' @template indicator-template
#' @template signal-template
#' @template geo_level-template
#' @template geo-template
#' @template signal_suffix-template
#' @template lambda-template
#' @template gamma-template
#' @template value_type-template
#' @template test_lag_group-template
#' @template training_end_date-template
#' @template training_days-template
#' @template model_save_dir-template
#'
#' @return Path to the `.rds` file of a model fitted at every quantile level
#'   (the name records `tau_all`).
#'
#' @importFrom stringr str_interp
#'
generate_filename <- function(indicator, signal,
                              geo_level, signal_suffix, lambda, gamma,
                              training_end_date, training_days=365, geo="",
                              value_type = "", test_lag_group="",
                              model_save_dir=default_model_save_dir()) {
  if (lambda != "") {
    lambda <- str_interp("lambda${lambda}")
  }
  if (gamma!= "") {
    gamma <- str_interp("gamma${gamma}")
  }
  if (test_lag_group != "") {
    test_lag_group <- str_interp("lag${test_lag_group}")
  }
  if (is.numeric(training_days)) {
    training_days <- str_interp("tw${as.character(training_days)}")
  }
  # One model holds every quantile level.
  tau <- "tau_all"
  training_end_date <- tryCatch(
    format(as.Date(training_end_date), "%Y%m%d"),
    error = function(e) {
      # Fallback action if formatting fails
      ""
    }
  )
  folder_components <- c(indicator, signal, signal_suffix, value_type, geo_level)
  filename_components <- c(training_end_date, geo, test_lag_group,
                           tau, training_days, lambda, gamma)

  foldername <- paste(folder_components[folder_components != ""], collapse="_")

  filename <- paste0(
    # Drop any empty strings.
    paste(filename_components[filename_components != ""], collapse="_"),
    ".rds"
  )
  return(file.path(model_save_dir, foldername, filename))
}


#' Create a Predictor-Name Vector
#'
#' This function generates a character vector of predictor names from the
#' training data and requested lag values. It dynamically constructs the
#' feature names and adds the inverse-lag predictor when the data contain more
#' than one reporting lag.
#'
#' @param train_data Data frame containing training data, including lag values.
#' @param lagged_term_list Numeric vector specifying the lags to be considered.
#' @param temporal_resol Character; either "daily" or "weekly" resolution.
#' @details For daily data, all seven weekday indicators remain in the
#'   preprocessed data, while the model parameter list omits `Sun_ref` and
#'   `Sun_issue` to provide identifiable baseline categories.
#'
#' @return A character vector naming the predictor columns.
#' @export
#'
create_params_list <- function(train_data, lagged_term_list, temporal_resol) {
  params_list <- c(
    WEEK_ISSUES[1],
    Y7DAV,
    paste0("log_value_7dav_lag", lagged_term_list),
    paste0("log_delta_value_7dav_lag", lagged_term_list)
  )
  if (length(unique(train_data$lag)) > 1) {
    params_list <- c(params_list, LOG_LAG)
  }

  modeled_weekdays <- setdiff(WEEKDAYS_ABBR, "Sun")
  weekday_params <- c(
    paste0(modeled_weekdays, "_ref"),
    paste0(modeled_weekdays, "_issue")
  )

  if (resolution_spec(temporal_resol)$weekday_indicators) c(params_list, weekday_params) else params_list
}
