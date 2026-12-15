# Convert a user-supplied vector to Date and give failures a useful context.
as_delphirf_date <- function(x, argument) {
  out <- tryCatch(as.Date(x), error = function(e) rep(as.Date(NA), length(x)))
  if (length(out) != length(x) || anyNA(out)) {
    stop(argument, " must contain valid, non-missing dates.", call. = FALSE)
  }
  out
}

validate_nowcast_dots <- function(dots) {
  reserved <- intersect(
    names(dots),
    c("df", "testing_start_date", "log1p_scale", "upper_bound", "geo", "value_type",
      "temporal_resol", "model_save_dir", "training_days", "genuine_training",
      "genuine_testing", "model_backend", "time_limit")
  )
  if (length(reserved)) {
    stop("Do not pass wrapper-controlled argument(s) through ...: ",
         paste(reserved, collapse = ", "), call. = FALSE)
  }
  invisible(dots)
}

bind_nowcast_results <- function(results, dropped) {
  out <- tibble::as_tibble(dplyr::bind_rows(results))
  attr(out, "dropped_test_rows") <- as.data.frame(dplyr::bind_rows(dropped))
  out
}

# Check a raw revision archive: a data frame with the value, reference-date and
# lag columns, valid dates and whole non-negative lags. Returns the archive
# with numeric lags and the reference and report dates of its rows.
validate_archive <- function(data, value_col, value_type, refd_col, lag_col) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  if (!length(value_col)) stop("value_col must name at least one column.", call. = FALSE)
  used_value_col <- if (value_type == "count") value_col[1] else value_col[seq_len(min(2, length(value_col)))]
  required <- unique(c(used_value_col, refd_col, lag_col))
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop("data is missing required column(s): ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  reference_date <- as_delphirf_date(data[[refd_col]], refd_col)
  lag <- suppressWarnings(as.numeric(data[[lag_col]]))
  if (anyNA(lag) || any(!is.finite(lag)) || any(lag < 0) ||
      any(lag != floor(lag))) {
    stop(lag_col, " must contain non-negative whole numbers of days.",
         call. = FALSE)
  }
  data[[lag_col]] <- lag
  list(data = data, reference_date = reference_date, report_date = reference_date + lag)
}

# Forecasts issued at each origin, for every location of `data`: each location
# is prepared once (targets known by `target_as_of`), then nowcast at every
# origin, keeping the rows reported on that origin. The forecasts and the
# left-out test rows carry the origin in `forecast_date` and, when `geo_col`
# is present, the location.
nowcast_at_origins <- function(data, origins, target_as_of, resolution, value_col,
                               refd_col, lag_col, ref_lag, geo_col, suffixes,
                               lagged_term_list, value_type, smoothed, smoothed_target,
                               real_reference_dates_only, model_save_dir, training_days,
                               genuine_training, genuine_testing, model_backend,
                               time_limit, log1p_scale, upper_bound, dots) {
  has_geo <- !is.null(geo_col) && geo_col %in% names(data)
  if (has_geo && anyNA(data[[geo_col]])) {
    stop(geo_col, " must not contain missing locations.", call. = FALSE)
  }
  rows_by_geo <- if (has_geo) {
    split(seq_len(nrow(data)), as.character(data[[geo_col]]), drop = TRUE)
  } else {
    list(all = seq_len(nrow(data)))
  }
  # Label rows with their origin and location.
  label <- function(rows_out, origin, rows) {
    rows_out$forecast_date <- origin
    if (has_geo) rows_out[[geo_col]] <- data[[geo_col]][rows[1L]]
    rows_out
  }
  results <- list()
  dropped <- list()
  for (geo_name in names(rows_by_geo)) {
    rows <- rows_by_geo[[geo_name]]
    prepared <- data_preprocessing(
      data[rows, , drop = FALSE], value_col = value_col, refd_col = refd_col,
      lag_col = lag_col, ref_lag = ref_lag, suffixes = suffixes,
      lagged_term_list = lagged_term_list, value_type = value_type,
      temporal_resol = resolution, smoothed = smoothed,
      real_reference_dates_only = real_reference_dates_only,
      log1p_scale = log1p_scale, upper_bound = upper_bound,
      target_as_of_date = target_as_of)
    if (!nrow(prepared)) next
    for (i in seq_along(origins)) {
      origin <- origins[[i]]
      call_args <- c(list(
        df = prepared, testing_start_date = origin,
        smoothed_target = smoothed_target,
        lagged_term_list = lagged_term_list, temporal_resol = resolution,
        geo = geo_name, value_type = value_type, log1p_scale = log1p_scale,
        model_save_dir = model_save_dir, training_days = training_days,
        genuine_training = genuine_training, genuine_testing = genuine_testing,
        model_backend = model_backend, time_limit = time_limit), dots)
      result <- do.call(delphirf_nowcast_preprocessed, call_args)
      geo_dropped <- attr(result, "dropped_test_rows")
      if (nrow(result)) {
        result <- result[result$report_date == origin, , drop = FALSE]
        if (nrow(result)) results[[length(results) + 1L]] <- label(result, origin, rows)
      }
      if (!is.null(geo_dropped) && nrow(geo_dropped)) {
        geo_dropped <- geo_dropped[geo_dropped$report_date == origin, , drop = FALSE]
        if (nrow(geo_dropped)) dropped[[length(dropped) + 1L]] <- label(geo_dropped, origin, rows)
      }
    }
  }
  bind_nowcast_results(results, dropped)
}

#' Produce an operational DelphiRF nowcast from a revision archive
#'
#' This is the main user-facing entry point for one forecast origin. It accepts
#' a raw revision archive, preprocesses each location independently, fits the
#' DelphiRF models, and returns forecasts
#' on the original reporting scale. Rows reported after `as_of` are removed
#' before preprocessing, so they cannot affect an historical nowcast.
#'
#' @param data A raw revision archive containing one row per observed release.
#' @param as_of Forecast origin. The default is the latest report date in
#'   `data`.
#' @param value_col One observed-value column for counts or directly supplied
#'   fractions, or two columns containing a fraction numerator and denominator.
#' @param refd_col Name of the reference-date column.
#' @param lag_col Name of the required reporting-lag column, in whole days.
#' @param ref_lag Target lag, in days, defining the completed value to nowcast.
#' @param geo_col Optional location column. When present, locations are
#'   preprocessed and modeled independently. When absent, the archive is
#'   treated as one series.
#' @param suffixes Suffixes passed to [data_preprocessing()].
#' @param lagged_term_list Optional positive feature lags, in days.
#' @param value_type `"count"` uses only the first `value_col`; `"fraction"`
#'   uses one supplied ratio/percentage column directly or the first two
#'   columns as numerator and denominator.
#' @param temporal_resol `"daily"` (default) or `"weekly"`, chosen by the
#'   user; DelphiRF does not detect it. `"daily"` keeps every report date: use
#'   it for daily data and for weekly reference dates revised on any day (with
#'   `smoothed = TRUE` and `real_reference_dates_only = TRUE` for weekly
#'   values). `"weekly"` treats the data as strictly weekly: reference and
#'   report dates are moved to the end of their epiweek (Saturday), only the
#'   last report within each epiweek is kept, the value counts as already
#'   smoothed, lag terms are whole weeks, and no weekday indicators are used.
#' @param smoothed Whether the supplied value is already smoothed.
#' @param smoothed_target Whether to model the prepared seven-day-average
#'   target. By default this follows `smoothed`.
#' @param real_reference_dates_only Passed to [data_preprocessing()]. `TRUE`
#'   builds only the reference dates present in `data` (much faster with weekly
#'   reference dates on a daily grid, when `smoothed = TRUE`); the grid's
#'   zero-filled reference dates in between are then not forecast. `FALSE`
#'   (default) keeps them.
#' @param model_save_dir Directory used for fitted-model caching.
#' @param training_days Length of the training window in days.
#' @param genuine_training Whether to fit only on usable raw observations.
#' @param genuine_testing Whether to forecast only usable raw observations.
#'   The default is `FALSE` so operational nowcasts include rows created while
#'   completing the current reporting triangle.
#' @param model_backend Quantile-regression backend.
#' @param time_limit Optional solver time limit for the `quantgen` backend.
#' @param log1p_scale Scale `a` of `log1p(x / a)`. `NULL` chooses the adaptive
#'   per-location, per-origin scale; a positive number fixes it.
#' @param upper_bound Upper bound of the values and predictions on the
#'   reporting scale, passed to [data_preprocessing()]. For one value column,
#'   values above it are capped before target and feature construction; for two
#'   columns, it applies to the derived fraction. Predicted quantiles are capped
#'   after the inverse transformation. `NULL` (default) is 1 for two value
#'   columns and none for one; a positive number (for example `100` for a
#'   percentage) or `NA` (no bound) overrides it.
#' @param ... Additional modeling arguments accepted by
#'   [delphirf_nowcast_preprocessed()], such as `taus`, `test_lag_groups`,
#'   `lambda`, `gamma`, `lag_pad`, and `params_list`. Arguments controlled by
#'   this wrapper cannot be supplied through `...`.
#'
#' @return A tibble of forecasts. `forecast_date` identifies the forecast
#'   origin. If `geo_col` is present, that column is restored in the output.
#'   Quantile columns named `predicted_tau*` are on the reporting scale.
#' @export
delphirf_nowcast <- function(
    data, as_of = NULL, value_col = "value", refd_col = "reference_date",
    lag_col = "lag", ref_lag = REF_LAG,
    geo_col = "geo_value", suffixes = "", lagged_term_list = NULL,
    value_type = c("count", "fraction"),
    temporal_resol = c("daily", "weekly"), smoothed = FALSE,
    smoothed_target = smoothed, model_save_dir = default_model_save_dir(),
    training_days = TRAINING_DAYS, genuine_training = TRUE,
    genuine_testing = FALSE, model_backend = c("quantreg", "quantgen"),
    time_limit = NULL, real_reference_dates_only = FALSE, log1p_scale = NULL,
    upper_bound = NULL, ...) {
  value_type <- match.arg(value_type)
  log1p_scale <- check_log1p_scale(log1p_scale, allow_null = TRUE)
  upper_bound <- check_upper_bound_arg(upper_bound)
  temporal_resol <- match.arg(temporal_resol)
  model_backend <- match.arg(model_backend)
  dots <- list(...)
  validate_nowcast_dots(dots)
  archive <- validate_archive(data, value_col, value_type, refd_col, lag_col)

  if (is.null(as_of)) as_of <- max(archive$report_date)
  as_of <- as_delphirf_date(as_of, "as_of")
  if (length(as_of) != 1L) stop("as_of must be one date.", call. = FALSE)
  # An operational nowcast sees only the releases reported by its origin.
  known <- archive$report_date <= as_of
  data <- archive$data[known, , drop = FALSE]
  if (!nrow(data)) stop("No releases were reported on or before as_of.", call. = FALSE)

  nowcast_at_origins(
    data, origins = as_of, target_as_of = as_of,
    resolution = temporal_resol,
    value_col = value_col, refd_col = refd_col, lag_col = lag_col, ref_lag = ref_lag,
    geo_col = geo_col, suffixes = suffixes, lagged_term_list = lagged_term_list,
    value_type = value_type, smoothed = smoothed, smoothed_target = smoothed_target,
    real_reference_dates_only = real_reference_dates_only, model_save_dir = model_save_dir,
    training_days = training_days, genuine_training = genuine_training,
    genuine_testing = genuine_testing, model_backend = model_backend,
    time_limit = time_limit, log1p_scale = log1p_scale, upper_bound = upper_bound,
    dots = dots)
}

#' Produce pseudoprospective DelphiRF nowcasts at multiple origins
#'
#' The complete archive is preprocessed once per location and reused at every
#' requested origin. [delphirf_nowcast_preprocessed()] still restricts model
#' training, weight anchors, and origin-date predictors to information available
#' by each `forecast_date`. Later releases supply retrospective target values
#' for evaluation but do not enter an earlier fit or its predictors.
#'
#' @inheritParams delphirf_nowcast
#' @param test_dates Dates at which to issue pseudoprospective nowcasts.
#' @param model_save_dir Directory used for fitted-model caching. One directory
#'   is shared across origins, allowing compatible fitted models to be reused.
#'
#' @return A tibble containing the forecasts from all requested origins, with
#'   the origin in `forecast_date`. Origins are run in increasing date order.
#'   When the complete archive contains a target matured after an origin, the
#'   corresponding retrospective WIS values are included.
#' @export
delphirf_backtest <- function(
    data, test_dates, value_col = "value", refd_col = "reference_date",
    lag_col = "lag", ref_lag = REF_LAG,
    geo_col = "geo_value", suffixes = "", lagged_term_list = NULL,
    value_type = c("count", "fraction"),
    temporal_resol = c("daily", "weekly"), smoothed = FALSE,
    smoothed_target = smoothed, model_save_dir = default_model_save_dir(),
    training_days = TRAINING_DAYS, genuine_training = TRUE,
    genuine_testing = FALSE, model_backend = c("quantreg", "quantgen"),
    time_limit = NULL, real_reference_dates_only = FALSE, log1p_scale = NULL,
    upper_bound = NULL, ...) {
  value_type <- match.arg(value_type)
  log1p_scale <- check_log1p_scale(log1p_scale, allow_null = TRUE)
  upper_bound <- check_upper_bound_arg(upper_bound)
  temporal_resol <- match.arg(temporal_resol)
  model_backend <- match.arg(model_backend)
  dots <- list(...)
  validate_nowcast_dots(dots)
  test_dates <- as_delphirf_date(test_dates, "test_dates")
  if (!length(test_dates)) stop("test_dates must contain at least one date.",
                                call. = FALSE)
  test_dates <- sort(unique(test_dates))
  archive <- validate_archive(data, value_col, value_type, refd_col, lag_col)
  archive_end <- max(archive$report_date)
  if (any(test_dates > archive_end)) {
    stop("test_dates cannot be later than the latest report date in data (",
         archive_end, ").", call. = FALSE)
  }

  # The whole archive is prepared once; each origin's fit uses only what was
  # known by then, and later releases supply the retrospective targets.
  nowcast_at_origins(
    archive$data, origins = test_dates, target_as_of = archive_end,
    resolution = temporal_resol,
    value_col = value_col, refd_col = refd_col, lag_col = lag_col, ref_lag = ref_lag,
    geo_col = geo_col, suffixes = suffixes, lagged_term_list = lagged_term_list,
    value_type = value_type, smoothed = smoothed, smoothed_target = smoothed_target,
    real_reference_dates_only = real_reference_dates_only, model_save_dir = model_save_dir,
    training_days = training_days, genuine_training = genuine_training,
    genuine_testing = genuine_testing, model_backend = model_backend,
    time_limit = time_limit, log1p_scale = log1p_scale, upper_bound = upper_bound,
    dots = dots)
}
