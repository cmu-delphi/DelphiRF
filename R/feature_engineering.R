#' Add One-Hot Encoding for Day of the Week Based on Reference and Issue Dates
#'
#' This function adds one-hot encoded columns for the day of the week based on a specified date column.
#' Each unique day in the `wd` vector gets a corresponding binary column indicating whether the date falls on that day.
#'
#' @param df A data frame containing the date column to be encoded.
#' @param time_col A string specifying the column name that contains the date information.
#' @param suffix A string suffix to distinguish the encoded columns (e.g., "_ref" for reference dates).
#' @param wd A character vector specifying the days of the week. Defaults to
#'   all seven stable English abbreviations in `WEEKDAYS_ABBR`.
#'
#' @return A data frame with additional columns representing one-hot encoded days of the week.
#' @importFrom dplyr mutate
#' @importFrom rlang .data
#' @export
add_dayofweek <- function(df, time_col, suffix, wd = WEEKDAYS_ABBR) {
  # Ensure the time column is in Date format
  df[[time_col]] <- as.Date(df[[time_col]])

  # Convert numeric ISO weekdays to the package's stable abbreviations. This
  # avoids locale-dependent labels and preserves the historical "Thurs" name.
  dayofweek <- WEEKDAYS_ABBR[as.integer(format(df[[time_col]], format = "%u"))]

  # Generate one-hot encoded columns
  for (i in seq_along(wd)) {
    df[[paste0(wd[i], suffix)]] <- as.numeric(dayofweek == wd[i])
  }
  return (df)
}


#' Add one-hot encoding for week of the month based on issue date
#'
#' This function calculates the week of the month for each date in the specified
#' column and adds corresponding one-hot encoded columns.
#'
#' @param df Data frame containing the date column.
#' @param time_col Name of the column containing date values.
#' @param wm Character vector naming indicator columns. The default creates
#'   `W1_issue`, `W2_issue`, and `W3_issue`; week 4 is the baseline category.
#'
#' @details
#' - The function first determines the week of the month for each date in `time_col`.
#' - It then creates one-hot encoded columns representing each week in `wm`.
#' - If a month has 5 or 6 weeks, the last week is merged with the first week.
#'
#' @return A modified data frame with additional one-hot encoded columns for the
#'         week of the month.
#'
#' @export
add_weekofmonth <- function(df, time_col, wm = WEEK_ISSUES) {
  weekofmonth <- get_weekofmonth(df[[time_col]])
  for (i in seq_along(wm)) {
    df[[paste0(wm[i])]] <- as.numeric(weekofmonth == i)
  }
  return (df)
}

#' Add 7-day moving average (7dav) to the dataset
#'
#' This function calculates the 7-day moving average (`7dav`) for a given value column,
#' grouped by `report_date`, which is determined using the reference date and lag column.
#'
#' @param df A data frame containing time series data.
#' @param value_col The name of the column containing values for which the 7-day moving average is computed.
#' @param refd_col The name of the column representing the reference date.
#' @param lag_col The name of the column indicating the lag in days.
#'
#' @details
#' - The function first computes `report_date` as `refd_col + lag_col`.
#' - It then calculates the trailing **7-day moving average** (`7dav`) over
#'   reference dates within each `report_date`, ensuring proper ordering of
#'   reference dates.
#' - The first six reference dates in each `report_date` group have no
#'   complete 7-day window, so their `value_7dav` is `NA`. After
#'   [fill_missing_updates()] these are the first six reference dates of the
#'   series, at every lag.
#'
#' @importFrom dplyr group_by mutate ungroup
#'
#' @return A modified data frame with an additional `value_7dav` column.
#'
#' @export
add_7davs <- function(df, value_col, refd_col, lag_col) {
  if (!all(c(value_col, refd_col, lag_col) %in% names(df))) {
    stop("One or more specified columns do not exist in the dataframe.")
  }
  # Calculate the 7-day moving average grouped by report_date
  df <- df %>%
    dplyr::mutate(report_date = !!sym(refd_col) + !!sym(lag_col)) %>%
    dplyr::group_by(report_date) %>%
    dplyr::arrange(!!sym(refd_col)) %>%
    dplyr::mutate(value_7dav = trailing_mean_7(!!sym(value_col))) %>%
    ungroup()
  return (as.data.frame(df))
}

# Base-R equivalent of zoo::rollapply(x, 7, mean, fill = NA,
# align = "right"). stats::filter() propagates a missing value anywhere in
# the seven-value window, matching mean(..., na.rm = FALSE).
trailing_mean_7 <- function(x) {
  if (length(x) < 7L) return(rep(NA_real_, length(x)))
  as.numeric(stats::filter(as.numeric(x), rep(1 / 7, 7L), sides = 1L))
}

# Lag terms are reference-date gaps in days: positive whole numbers of grid
# steps (whole weeks for weekly data, where reference dates are 7 days apart).
check_lagged_term_list <- function(lagged_term_list, temporal_resol) {
  step <- resolution_spec(temporal_resol)$step
  if (!is.numeric(lagged_term_list) || !length(lagged_term_list) ||
      any(!is.finite(lagged_term_list)) || any(lagged_term_list <= 0) ||
      any(lagged_term_list != round(lagged_term_list))) {
    stop("lagged_term_list must contain positive whole numbers of days, e.g. c(1, 7) ",
         "for daily data or c(7, 14) for weekly data.", call. = FALSE)
  }
  if (any(lagged_term_list %% step != 0)) {
    stop("For weekly data, lagged_term_list must be whole weeks in days (multiples of 7, ",
         "e.g. c(7, 14)); got ", paste(lagged_term_list, collapse = ", "), ".", call. = FALSE)
  }
  invisible(TRUE)
}

# The lagged terms used when none are given: days 1 and 7 for daily data,
# 7 and 14 for weekly data.
default_lagged_term_list <- function(lagged_term_list, temporal_resol) {
  if (is.null(lagged_term_list)) resolution_spec(temporal_resol)$default_lag_terms else lagged_term_list
}

# The usable reports of a raw archive: rows with every value column, with
# their report dates, normalized to epiweeks for weekly data. Validity filters
# are left to the caller.
usable_raw_reports <- function(df, value_col, refd_col, lag_col, temporal_resol) {
  if (nrow(df) == 0L) return(data.frame())
  raw <- df[, unique(c(refd_col, lag_col, value_col)), drop = FALSE]
  # A missing value represents no observed update. For a ratio, both the
  # numerator and denominator are required for the report to be usable.
  raw <- raw[stats::complete.cases(raw[, value_col, drop = FALSE]), , drop = FALSE]
  if (nrow(raw) == 0L) return(raw)
  spec <- resolution_spec(temporal_resol)
  raw[[refd_col]] <- as.Date(raw[[refd_col]])
  raw$report_date <- raw[[refd_col]] + raw[[lag_col]]
  spec$normalize(raw, refd_col, lag_col)
}

#' Add Lagged Terms Based on Temporal Resolution
#'
#' This function creates lagged versions of a specified value column based on
#' user-defined time steps and temporal resolution (daily or weekly).
#'
#' @param df Data frame containing time-series data.
#' @param value_col Character. Name of the column containing values to be lagged.
#' @param refd_col Character. Name of the reference date column.
#' @param lag_col Character. Name of the column containing lag values.
#' @param lagged_term_list Numeric vector. List of lag values to be applied. Default is `1:7`.
#' @param temporal_resol Character. Temporal resolution, either `"weekly"` or `"daily"`.
#'                       Default is `"weekly"`. Determines how lag shifts are applied.
#' @param start_lag Numeric, data frame, or `NULL`. A numeric value applies one
#'   initial-report lag, \eqn{l_{min}}, to every episode. A data frame supplies
#'   episode-specific initial lags and must contain the columns named by
#'   `refd_col` and `lag_col`, with one starting lag per reference date.
#'   `NULL` (default) uses the smallest lag present in `df`.
#'
#' @details
#' - The revision magnitude for lag `k` is
#'   `log1p(value_lagk / a) - log1p(value_start_lagk / a)`, with `a = log1p_scale`,
#'   where the start value is the value of the source episode at its
#'   corresponding `start_lag`.
#' - If `temporal_resol = "weekly"`, lag values are divided by 7 to match weekly steps.
#' - If `temporal_resol = "daily"`, lag values are applied directly.
#' - The function groups data by `report_date`, sorts it by `refd_col`, and applies lags.
#' - For each lag `X`, the function creates `<value_col>_lagX`,
#'   `<value_col>_start_lagX`, and `log_delta_<value_col>_lagX`.
#'
#' @param grid_max_lag `NULL` (default) or the largest lag of a reporting grid
#'   that lists only the reference dates present (see
#'   [fill_missing_updates()]'s `real_reference_dates_only`). With a value,
#'   each lag-`k` term is looked up by date -- the same report date's value of
#'   reference date `reference - k` -- instead of `k / timestep` rows back on a
#'   grid with every daily reference date. A date inside the grid (on or after
#'   the first reference date, lag + `k` <= `grid_max_lag`) that is not listed
#'   was a zero-filled grid row there and gives `0`; outside the grid the term
#'   is `NA`, as the row shift gave.
#' @template log1p_scale-template
#'
#' @return A modified data frame with additional lagged columns.
#'
#' @importFrom dplyr %>% group_by mutate across ungroup
#' @importFrom rlang sym
#' @export
add_lagged_terms <- function(df, value_col, refd_col, lag_col, lagged_term_list=1:7, temporal_resol = "weekly",
                             start_lag = NULL, grid_max_lag = NULL, log1p_scale = 1) {
  check_lagged_term_list(lagged_term_list, temporal_resol)
  log1p_scale <- check_log1p_scale(log1p_scale)

  # Set time step based on resolution
  timestep <- resolution_spec(temporal_resol)$step

  df$report_date <- df[[refd_col]] + df[[lag_col]]

  if (is.null(grid_max_lag)) {
    df <- df %>%
      group_by(report_date) %>%  # Group by report_date
      dplyr::arrange(!!sym(refd_col), .by_group = TRUE) %>%  # Use refd_col for sorting
      dplyr::mutate(dplyr::across(
        .cols = !!sym(value_col),
        .fns = list(
          !!!rlang::set_names(
            lapply(lagged_term_list, function(x) ~ dplyr::lag(., x / timestep)),  # Apply lags, its the lag for timestep
            paste0("lag", lagged_term_list )  # Dynamically name shifted columns
          )
        )
      )) %>%
      ungroup()
  } else {
    # Same row order as the grouped arrange above: report date, then reference date.
    df <- as.data.frame(df)
    df <- df[order(df$report_date, df[[refd_col]]), , drop = FALSE]
    rownames(df) <- NULL
    ref_num <- as.numeric(df[[refd_col]])
    rep_num <- as.numeric(df$report_date)
    key_scale <- 1e6
    keys <- ref_num * key_scale + rep_num
    first_reference <- min(ref_num)
    for (k in lagged_term_list) {
      value <- df[[value_col]][match((ref_num - k) * key_scale + rep_num, keys)]
      inside <- (ref_num - k) >= first_reference & (df[[lag_col]] + k) <= grid_max_lag
      value[is.na(value) & inside] <- 0
      value[!inside] <- NA
      df[[paste0(value_col, "_lag", k)]] <- value
    }
  }

  # ``start_lag`` may be one explicit lag shared by every episode or a
  # two-column lookup giving each reference date's first raw reporting lag.
  # The lookup keeps later-starting episodes anchored to their observed initial
  # report rather than to zeros introduced by grid completion.
  if (is.data.frame(start_lag)) {
    start_lookup <- start_lag[, c(refd_col, lag_col), drop = FALSE]
    start_lookup <- start_lookup[!is.na(start_lookup[[refd_col]]) &
                                   !is.na(start_lookup[[lag_col]]), , drop = FALSE]
    start_lookup <- stats::aggregate(start_lookup[[lag_col]],
                                     by = list(start_lookup[[refd_col]]), FUN = min)
    names(start_lookup) <- c(refd_col, lag_col)
    start_df <- merge(df, start_lookup, by = c(refd_col, lag_col))
    start_df <- start_df[, c(refd_col, value_col), drop = FALSE]
  } else {
    min_lag <- if (is.null(start_lag)) min(df[[lag_col]]) else start_lag
    start_df <- df[df[[lag_col]] == min_lag, c(refd_col, value_col)]
  }
  for (lag in lagged_term_list) {
    # Select and adjust the previous lagged data
    start_df_prev <- start_df
    start_df_prev[[refd_col]] <- start_df_prev[[refd_col]] + lag  # Adjust reference column
    colnames(start_df_prev)[colnames(start_df_prev) == value_col] <- paste0(value_col, "_start_lag", lag)

    # Merge back to original dataframe, ensuring distinct rows
    df <- merge(df,
                start_df_prev %>% distinct(.keep_all = TRUE),
                by=refd_col, all.x=TRUE)

    # Compute log difference, ensuring safety in calculations
    start_col <- paste0(value_col, "_start_lag", lag)
    current_col <- paste0(value_col, "_lag", lag)
    df[[paste0("log_delta_", value_col, "_lag", lag)]] <-
      log1p(df[[current_col]] / log1p_scale) - log1p(df[[start_col]] / log1p_scale)
  }
  return (as.data.frame(df))
}

#' Construct one target record per reference date
#'
#' For a requested target lag `L`, the target matures on
#' `reference_date + L`. Its value is the latest raw report available at or
#' before lag `L`; an exact release at lag `L` is not required. The requested
#' target lag and maturity date are fixed across episodes, while the source
#' report lag is retained separately for auditing. The returned table is sparse
#' (one row per reference date) and is intended to be joined after feature-grid
#' filling.
#'
#' @param df Raw reporting-triangle data frame.
#' @param value_col Name or names of the raw value columns. These columns are
#'   retained while constructing the raw report history used for target lookup.
#' @param refd_col Name of the reference-date column.
#' @param lag_col Name of the day-based reporting-lag column.
#' @param ref_lag Requested target lag, in days. One value applies to the whole
#'   dataset.
#' @param temporal_resol Either `"daily"` or `"weekly"`.
#' @param target_as_of_date Optional date limiting target selection to reports
#'   available on or before that date. Targets whose maturity dates fall after
#'   this date are unavailable. When `NULL`, the maximum raw report date is
#'   used.
#' @return A compact data frame with one target record per reference date,
#'   including the requested `target_lag` and fixed `target_date`. Before that
#'   date is available, `target_source_lag` and `target_value_source` are
#'   missing; afterward they record the observed source lag and either
#'   `"exact_release"` or `"carried_forward"`. If an episode has no report at
#'   or before `ref_lag`, its target remains unavailable after maturity.
#' @export
create_target_lookup <- function(df, value_col, refd_col, lag_col, ref_lag,
                                 temporal_resol = "daily",
                                 target_as_of_date = NULL) {
  empty_target_lookup <- function() {
    data.frame(reference_date = as.Date(character()),
               target_date = as.Date(character()),
               target_lag = numeric(), target_source_lag = numeric(),
               target_value_source = character())
  }
  raw <- usable_raw_reports(df, value_col, refd_col, lag_col, temporal_resol)
  if (nrow(raw) == 0L) {
    return(empty_target_lookup())
  }
  valid <- !is.na(raw[[refd_col]]) & !is.na(raw[[lag_col]]) &
    is.finite(raw[[lag_col]]) & raw[[lag_col]] >= 0 &
    !is.na(raw$report_date)
  raw <- raw[valid, , drop = FALSE]
  if (nrow(raw) == 0L) {
    return(empty_target_lookup())
  }
  raw <- raw[order(raw[[refd_col]], raw[[lag_col]], raw$report_date), , drop = FALSE]
  if (is.null(target_as_of_date)) {
    target_as_of_date <- max(raw$report_date, na.rm = TRUE)
  }
  target_as_of_date <- as.Date(target_as_of_date)

  chosen <- lapply(split(raw, raw[[refd_col]]), function(g) {
    maturity_date <- as.Date(g[[refd_col]][1]) + ref_lag
    candidates <- which(g[[lag_col]] <= ref_lag)
    # The maturity date is part of the target contract even when it lies after
    # the archive's as-of date. In that case the target value and its source
    # audit fields remain unavailable, but consumers can still apply the
    # authoritative ``target_date <= as_of_date`` rule.
    if (maturity_date > target_as_of_date || length(candidates) == 0) {
      return(data.frame(
        reference_date = as.Date(g[[refd_col]][1]),
        target_date = maturity_date,
        target_lag = as.numeric(ref_lag),
        target_source_lag = NA_real_,
        target_value_source = NA_character_
      ))
    }
    idx <- utils::tail(candidates, 1)
    source_lag <- as.numeric(g[[lag_col]][idx])
    data.frame(
      reference_date = as.Date(g[[refd_col]][idx]),
      target_date = maturity_date,
      target_lag = as.numeric(ref_lag),
      target_source_lag = source_lag,
      target_value_source = if (source_lag == ref_lag) {
        "exact_release"
      } else {
        "carried_forward"
      }
    )
  })
  result <- dplyr::bind_rows(chosen)
  if (nrow(result) == 0) {
    return(empty_target_lookup())
  }
  result
}

attach_target_lookup <- function(df, target_lookup) {
  target_values <- df %>%
    dplyr::select(reference_date, target_date = report_date,
                  value_target = value_raw, value_target_7dav = value_7dav)
  attached <- df %>%
    left_join(target_lookup, by = "reference_date") %>%
    left_join(target_values, by = c("reference_date", "target_date"))
  unavailable <- is.na(attached$target_source_lag)
  attached$value_target[unavailable] <- NA_real_
  attached$value_target_7dav[unavailable] <- NA_real_
  attached
}

# Build a sparse lookup of usable observations in the raw archive. A row must
# contain every value required by the working scale; unchanged usable reports
# are retained, while raw-but-missing and grid-created rows are not.
create_genuine_event_lookup <- function(df, value_col, refd_col, lag_col,
                                        temporal_resol = "daily") {
  # Raw rows without every value needed for the working scale are missing
  # updates, not genuine observations. Unchanged non-missing reports remain.
  raw <- usable_raw_reports(df, value_col, refd_col, lag_col, temporal_resol)
  if (nrow(raw)) {
    raw <- raw[!is.na(raw[[refd_col]]) & !is.na(raw$report_date) &
                 !is.na(raw[[lag_col]]) & raw[[lag_col]] >= 0, , drop = FALSE]
    raw <- raw[order(raw[[refd_col]], raw$report_date), , drop = FALSE]
  }
  if (nrow(raw) == 0L) {
    return(data.frame(
      reference_date = as.Date(character()),
      report_date = as.Date(character()),
      genuine_event = logical()
    ))
  }

  events <- data.frame(
    reference_date = as.Date(raw[[refd_col]]),
    report_date = as.Date(raw$report_date),
    genuine_event = TRUE
  )
  events <- events[!duplicated(events[c("reference_date", "report_date")]), , drop = FALSE]
  rownames(events) <- NULL
  events
}


#' Add log-transformed columns for specified numerical variables
#'
#' Applies the working-scale transformation `log1p(x / a)`, with
#' `a = log1p_scale`, to the value-related columns. Applied to prepared data, it
#' re-transforms them with another scale.
#'
#' @param df Data frame containing the numerical columns to be transformed.
#' @param lagged_term_list A vector of integers specifying the lagged columns
#'   to transform. `NULL` (default) uses every `value_7dav_lag<k>` column.
#' @param log1p_scale Positive scale `a` of the working-scale transformation
#'   `z = log1p(x / a)` (default `1`): one number, or one per row of `df`
#'   (for example, each location's scale in data pooled across locations).
#'
#' @details
#' - The function creates log-transformed versions of the following columns:
#'   `"value_raw"`, `"value_7dav"`, `"value_target"`, `"value_target_7dav"`,
#'   and the lagged columns specified in `lagged_term_list` (e.g., `"value_7dav_lag1"`, `"value_7dav_lag2"`, etc.).
#' - When both `value_7dav_lagk` and `value_7dav_start_lagk` are present, the
#'   revision magnitude `log_delta_value_7dav_lagk` is (re)computed as
#'   `log1p(value_7dav_lagk / a) - log1p(value_7dav_start_lagk / a)`.
#' - The scale is recorded in a `log1p_scale` column, which the forecasting
#'   functions use to return predictions to the reporting scale.
#'
#' @return A modified data frame with additional log-transformed columns.
#'
#' @export
add_log_transformed <- function(df, lagged_term_list = NULL, log1p_scale = 1) {
  log1p_scale <- check_row_log1p_scale(log1p_scale, nrow(df))
  if (is.null(lagged_term_list)) {
    lag_cols <- grep("^value_7dav_lag[0-9]+$", colnames(df), value = TRUE)
    lagged_term_list <- as.numeric(sub("^value_7dav_lag", "", lag_cols))
  }
  cols <- c(c("value_raw", "value_7dav", "value_target", "value_target_7dav"),
            paste0("value_7dav_lag", lagged_term_list))

  for (col in cols) {
    if (col %in% colnames(df)) {  # Ensure the column exists in df before applying transformation
      df[[paste0("log_", col)]] <- log1p(df[[col]] / log1p_scale)
    }
  }
  for (lag in lagged_term_list) {
    current_col <- paste0("value_7dav_lag", lag)
    start_col <- paste0("value_7dav_start_lag", lag)
    if (all(c(current_col, start_col) %in% colnames(df))) {
      df[[paste0("log_delta_value_7dav_lag", lag)]] <-
        log1p(df[[current_col]] / log1p_scale) - log1p(df[[start_col]] / log1p_scale)
    }
  }
  df$log1p_scale <- log1p_scale
  return (as.data.frame(df))
}

# Reporting-scale fraction from numerator and denominator columns:
# num / max(denom, num, 1), which lies in [0, 1] for non-negative inputs.
combine_fraction <- function(numerator, denominator) {
  numerator / pmax(denominator, numerator, 1)
}

#' Add date-related parameters to the dataset
#'
#' This function adds features related to the reference date and issue date,
#' including day-of-week and week-of-month effects.
#'
#' @param df Data frame containing the date columns.
#' @param refd_col Column name representing the reference date.
#' @param lag_col Column name representing the lag between the reference and issue date.
#' @param temporal_resol A string indicating the temporal resolution ("daily" or "weekly").
#'                       Defaults to "daily".
#' @details
#' - If `temporal_resol` is "daily", all seven one-hot encoded weekday
#'   columns are added for both `refd_col` and `"report_date"`.
#' - One-hot encoded week-of-month columns are added for `"report_date"` in all cases.
#'
#' @return A modified data frame with additional date-related feature columns.
#'
#' @export
add_params_for_dates <- function(df, refd_col, lag_col, temporal_resol = "daily") {
  df$report_date <- df[[refd_col]] + df[[lag_col]]
  if (resolution_spec(temporal_resol)$weekday_indicators) {
    df <- add_dayofweek(df, refd_col, "_ref", WEEKDAYS_ABBR)
    df <- add_dayofweek(df, "report_date", "_issue", WEEKDAYS_ABBR)
  }
  df <- add_weekofmonth(df, "report_date", WEEK_ISSUES)
  return(as.data.frame(df))
}

#' Data Preprocessing Function
#'
#' This function processes input data by handling missing values, computing lagged terms,
#' generating smoothed values, and transforming data for further analysis.
#' One value column is used as given, whatever it measures (a count, a
#' proportion or a percentage). Two value columns are a numerator and a
#' denominator, combined into a fraction.
#'
#' @param df Data frame containing the input data.
#' @param value_col Character vector specifying the column(s) containing values.
#' @param refd_col Name of the raw reference-date column.
#' @param lag_col Name of the raw reporting-lag column, measured in days.
#' @param ref_lag Target lag \eqn{L}, in days. The target of each reference
#'   date is its latest raw report at or before lag \eqn{L}.
#' @param suffixes Suffixes used to distinguish numerator and denominator
#'   feature columns when two value columns are supplied.
#' @param lagged_term_list Reference-date gaps, in days, for the lagged value
#'   and revision-magnitude features (see [add_lagged_terms()]). When `NULL`,
#'   `c(1, 7)` for daily data and `c(7, 14)` for weekly data.
#' @param value_type Character indicating the type of values (`"count"` or
#'   `"fraction"`). Its behavior is described below.
#' @param temporal_resol `"daily"` or `"weekly"`, chosen by the user. `"weekly"`
#'   treats the archive as strictly weekly: reference and report dates are moved
#'   to the end of their epiweek and only the last report in each epiweek is
#'   kept, with a warning when that ignores reports (data revised more often
#'   than weekly, such as weekly reference dates with daily revisions).
#' @param smoothed Logical indicating that supplied values are already smoothed.
#'   When `TRUE`, preprocessing skips its seven-day moving average.
#' @param target_as_of_date Optional date limiting target construction to
#'   reports available on or before that date. When `NULL`, the maximum raw
#'   report date is used.
#' @param revision_start_lag Numeric, data frame, or `NULL`. A numeric lag
#'   applies one common initial report to every episode. A lookup data frame
#'   supplies the initial lag separately by reference date. `NULL` (default)
#'   builds that lookup internally from each episode's first genuine raw report,
#'   so later-starting episodes are not compared with zeros introduced by grid
#'   completion.
#' @param real_reference_dates_only Logical. `FALSE` (default) lays daily
#'   reference dates out day by day, so with weekly reference dates on a daily
#'   grid the other six weekdays are returned as zero-filled rows. `TRUE`
#'   returns only the reference dates present in `df`, with the same values and
#'   features for them (lag terms are looked up by date; see
#'   [add_lagged_terms()]); this is much faster. It applies only when no 7-day
#'   average is taken (`smoothed = TRUE` with daily data); otherwise every
#'   daily reference date is still built, because the average spans them.
#' @param log1p_scale Scale `a` of the working-scale transformation
#'   `z = log1p(x / a)`, recorded in the returned `log1p_scale` column. `NULL`
#'   (default) is adaptive: [adaptive_log1p_scale()], the median of the positive
#'   `x` of the raw releases reported by `target_as_of_date` at lags below
#'   `ref_lag`. A positive number
#'   fixes `a`. The adaptive scale uses every release in `df` up to
#'   `target_as_of_date`, so prepared data used at an earlier origin carry a
#'   scale that later releases influenced. [delphirf_nowcast_preprocessed()]
#'   (and so [delphirf_nowcast()] and [delphirf_backtest()]) therefore
#'   recomputes it at each forecast origin from the releases reported by then;
#'   when calling [revision_forecast()] or [cv_revision_forecast()] directly,
#'   prepare the data with `target_as_of_date` at the origin, or re-transform
#'   them with [add_log_transformed()].
#' @param upper_bound Upper bound of the values on the reporting scale, for
#'   example `100` for a percentage. For one value column, values above it are
#'   capped before target and feature construction, with a warning giving how
#'   many reported values were capped. For two value columns, the bound applies
#'   to the derived fractions, not to numerator and denominator separately.
#'   Forecasting functions cap every predicted quantile after the inverse
#'   transformation. The bound is recorded in the returned `upper_bound`
#'   column and saved-model contract. `NULL` (default) follows the input
#'   structure: 1 for two value columns (a fraction), none for one. `NA` sets
#'   none. Values and predictions are never negative either way.
#' @details Lag 7 is always added to `lagged_term_list`, because weekly-change
#'   features are required downstream. Output rows have `lag < ref_lag`, and
#'   raw date and lag columns are normalized to `reference_date`, `report_date`,
#'   and `lag`. Internally the reporting grid keeps lags up to `ref_lag + 100`
#'   days (more if a lag term needs it), which covers every 7-day average and
#'   lag term of the returned rows. Rows are ordered by `reference_date`, then
#'   `report_date`.
#'
#'   The returned data includes a logical `genuine_event` column. `TRUE`
#'   identifies raw reports with a usable observed value, including unchanged
#'   repeated reports. A fraction report is usable only when both its numerator
#'   and denominator are present. Raw rows with missing required values, rows
#'   created by grid completion, and carry-forward rows are `FALSE`. Episodes
#'   with no usable raw report are excluded before grid completion. Within each
#'   retained episode, filling is performed before genuine-only training or
#'   testing filters are applied, so completed values can contribute to
#'   seven-day averages and lagged features. For two-column fractions,
#'   numerator and denominator are filled component-wise: a partial raw report
#'   is non-genuine, but its observed component can affect later constructed
#'   features. [delphirf_nowcast_preprocessed()] can independently retain only
#'   genuine rows for
#'   training and testing. Negative raw values are first changed to `NA` and
#'   follow the same missing-value handling. With `value_type = "count"`, only
#'   the first value column is used. With `value_type = "fraction"`, one column
#'   is used directly as a ratio or percentage; two columns are treated as
#'   numerator and denominator. Values are modelled on the working scale
#'   `z = log1p(x / a)`, with `a = log1p_scale`, where `x` is that selected single
#'   column, or, for numerator and denominator columns, `numerator / max(denominator,
#'   numerator, 1)`. With two columns the seven-day averages, lagged values and
#'   targets are built for the numerator and denominator separately (kept in
#'   the suffixed columns) and then combined into `x` this way. The returned
#'   `upper_bound` column is `upper_bound` when given, else `1` for two columns
#'   and `NA` (none) for one: the
#'   forecasting functions return predictions `a * expm1(z)`, non-negative and,
#'   where it is set, at most `upper_bound`. For daily data, preprocessing
#'   retains all seven weekday indicators for reference and report dates;
#'   automatic model construction omits Sunday from each set as the baseline.
#' @return A tibble containing the prepared reporting triangle and model
#'   features.
#'
#' @importFrom dplyr full_join left_join distinct
#'
#' @export
data_preprocessing <- function(df, value_col, refd_col, lag_col, ref_lag,
                               suffixes=c(""), lagged_term_list = NULL, value_type="count",
                               temporal_resol="daily", smoothed=FALSE,
                               target_as_of_date = NULL,
                               revision_start_lag = NULL,
                               real_reference_dates_only = FALSE,
                               log1p_scale = NULL, upper_bound = NULL) {
  log1p_scale <- check_log1p_scale(log1p_scale, allow_null = TRUE)
  upper_bound <- check_upper_bound_arg(upper_bound)
  value_type <- match.arg(value_type, c("count", "fraction"))
  if (!length(value_col)) stop("value_col must name at least one column.", call. = FALSE)
  if (value_type == "count") {
    if (length(value_col) > 1) {
      warning("value_type = \"count\" uses only the first value_col; the remaining columns are ignored.",
              call. = FALSE)
    }
    value_col <- value_col[1]
    if (length(suffixes) > 1) {
      warning("Multiple suffixes provided; only the first one will be used.", call. = FALSE)
    }
    suffixes <- suffixes[1]
  } else {
    if (length(value_col) > 2) {
      warning("value_type = \"fraction\" uses only the first two value_col entries.",
              call. = FALSE)
      value_col <- value_col[1:2]
    }
    if (length(value_col) == 1) {
      warning(if (is.null(upper_bound) || is.na(upper_bound)) {
        "A one-column fraction is used directly as the supplied ratio or percentage; it is not rescaled or bounded."
      } else {
        sprintf(paste0("A one-column fraction is used directly as the supplied ratio or percentage; ",
                       "it is not rescaled, and values above upper_bound = %s are capped."),
                format(upper_bound))
      }, call. = FALSE)
      suffixes <- ""
    } else {
      warning(sprintf("For value_type = \"fraction\", \"%s\" is the numerator and \"%s\" is the denominator.",
                      value_col[1], value_col[2]), call. = FALSE)
    }
  }
  if (length(value_col) == 2) {
    if (length(suffixes) > 2L) {
      warning("More than two suffixes provided; only the first two will be used.",
              call. = FALSE)
      suffixes <- suffixes[1:2]
    }
    if (length(suffixes) < 2L) {
      warning("Insufficient suffixes provided for numerator and denominator; default suffixes '_num' and '_denom' will be used.",
              call. = FALSE)
      suffixes <- c("_num", "_denom")
    } else if (anyDuplicated(suffixes)) {
      warning("Duplicate suffixes provided for numerator and denominator; default suffixes '_num' and '_denom' will be used.",
              call. = FALSE)
      suffixes <- c("_num", "_denom")
    }
  }

  # The bound on reporting-scale values: upper_bound when given, else 1 for a
  # two-column fraction and none (NA) for one value column.
  value_bound <- if (!is.null(upper_bound)) upper_bound else if (length(value_col) == 2) 1 else NA_real_
  lagged_term_list <- default_lagged_term_list(lagged_term_list, temporal_resol)
  if (!7 %in% lagged_term_list) {
    lagged_term_list <- c(lagged_term_list, 7)
  } # Make sure we always have the lagged term from last week
  check_lagged_term_list(lagged_term_list, temporal_resol)
  spec <- resolution_spec(temporal_resol)
  if (ref_lag %% spec$step != 0) {
    warning(sprintf(paste0(
      "The target lag of %s days is not a whole number of weeks. Weekly reports ",
      "fall on 7-day steps, so no report lands exactly at the target lag and every ",
      "target will be missing; choose a target lag that is a multiple of 7."), ref_lag),
      call. = FALSE)
  }

  # Identify reference-date episodes from the raw archive before completing
  # the reporting grid. An episode with no row containing every required value
  # is excluded entirely. Missing rows within a usable episode remain in the
  # input so fill_missing_updates() can carry the preceding value forward.
  spec$check_reports(df, value_col, refd_col, lag_col)
  # Negative raw values are unusable observations. Treat them like other
  # missing raw values so genuine-event marking, filling, target construction
  # and complete-case filtering all use the package's existing NA path.
  for (column in value_col) {
    negative <- !is.na(df[[column]]) & df[[column]] < 0
    df[[column]][negative] <- NA_real_
  }
  raw_reference_dates <- spec$as_reference_date(as.Date(df[[refd_col]]))
  usable_rows <- stats::complete.cases(df[, value_col, drop = FALSE])
  eligible_reference_dates <- unique(raw_reference_dates[
    usable_rows & !is.na(raw_reference_dates)
  ])
  raw_episode_dates <- unique(raw_reference_dates[!is.na(raw_reference_dates)])
  excluded_reference_dates <- setdiff(raw_episode_dates, eligible_reference_dates)
  if (!length(eligible_reference_dates)) {
    return(tibble::tibble())
  }
  df <- df[
    !is.na(raw_reference_dates) & raw_reference_dates %in% eligible_reference_dates,
    , drop = FALSE
  ]

  # For a single reported value, enforce its valid range before genuine-event
  # recording, target construction, filling, smoothing and lagged features, so
  # an impossible raw value cannot affect any derived feature. A two-column
  # fraction is bounded only after its components have been combined below;
  # clipping numerator and denominator separately would change the fraction.
  if (length(value_col) == 1L && !is.na(value_bound)) {
    above <- !is.na(df[[value_col]]) & df[[value_col]] > value_bound
    if (any(above)) {
      warning(sprintf(paste0(
        "%d reported value(s) above upper_bound = %s were capped before ",
        "target and feature construction."), sum(above), format(value_bound)),
        call. = FALSE)
      df[[value_col]][above] <- value_bound
    }
  }

  genuine_event_lookup <- create_genuine_event_lookup(
    df, value_col, refd_col, lag_col, temporal_resol
  )
  # Revision magnitudes are measured against each episode's initial genuine
  # report. Reporting cadence can change between reference dates, so one
  # dataset-wide minimum lag would compare later-starting episodes with a zero
  # introduced by grid completion.
  if (is.null(revision_start_lag) && nrow(genuine_event_lookup) > 0) {
    revision_start_lag <- genuine_event_lookup
    revision_start_lag[[lag_col]] <- as.numeric(
      revision_start_lag$report_date - revision_start_lag$reference_date)
    revision_start_lag <- revision_start_lag[, c("reference_date", lag_col), drop = FALSE]
  }

  effective_target_as_of_date <- if (is.null(target_as_of_date)) {
    max(as.Date(df[[refd_col]]) + df[[lag_col]], na.rm = TRUE)
  } else {
    as.Date(target_as_of_date)
  }
  target_lookup <- create_target_lookup(
    df, value_col, refd_col, lag_col, ref_lag, temporal_resol,
    target_as_of_date = effective_target_as_of_date
  )

  # Adaptive scale: the median positive reporting-scale value x of the raw
  # releases reported by the as-of date at lags below the target lag (the
  # releases the returned rows hold).
  if (is.null(log1p_scale)) {
    released <- as.Date(df[[refd_col]]) + df[[lag_col]] <= effective_target_as_of_date &
      df[[lag_col]] < ref_lag
    released <- !is.na(released) & released
    x <- if (length(value_col) > 1) {
      combine_fraction(df[[value_col[1]]][released], df[[value_col[2]]][released])
    } else {
      df[[value_col]][released]
    }
    # Single-column values were already bounded above. Fractions are combined
    # here before their bound can be applied.
    if (length(value_col) > 1L && !is.na(value_bound)) x <- pmin(x, value_bound)
    log1p_scale <- adaptive_log1p_scale(x)
  }

  # Only rows with lag < ref_lag are returned, but their 7-day averages and
  # lag terms read the same report date's earlier reference dates, at lags up
  # to ref_lag - 1 + max(lagged_term_list) + 6. The grid keeps a generous
  # ref_lag + 100 days (more if a lag term needs it) and drops larger lags.
  max_feature_lag <- ref_lag + max(100, max(lagged_term_list) + 6)
  # Only the reference dates present are needed when no 7-day average spans
  # the days between them.
  real_only <- isTRUE(real_reference_dates_only) && isTRUE(smoothed) && spec$step == 1
  # A weekly value is already an aggregate; only unsmoothed daily values get a
  # 7-day average.
  already_smoothed <- smoothed || spec$aggregated

  dfList <- lapply(value_col, function(value_col) {
    filled_df <- fill_missing_updates(
      df, value_col, refd_col, lag_col, temporal_resol,
      max_report_override = effective_target_as_of_date,
      max_lag = max_feature_lag,
      real_reference_dates_only = real_only
    )
    if (already_smoothed) {
      filled_df$value_7dav <- filled_df$value_raw
    } else {
      filled_df <- add_7davs(filled_df, "value_raw", "reference_date", "lag")
    }
    filled_df <- add_lagged_terms(filled_df, "value_7dav", "reference_date", "lag", lagged_term_list,
                                  temporal_resol, start_lag = revision_start_lag,
                                  grid_max_lag = if (real_only) max_feature_lag else NULL,
                                  log1p_scale = log1p_scale)
    attach_target_lookup(filled_df, target_lookup)
  })

  merged_df <- Reduce(
    function(x, y) full_join(
      x, y,
      by = c("reference_date", "report_date", "lag", "target_date",
             "target_lag", "target_source_lag", "target_value_source"),
      suffix = suffixes
    ),
    dfList
  )

  # Two columns: combine each numerator-denominator pair into the
  # reporting-scale fraction num / max(denom, num, 1). The components stay in
  # their suffixed columns.
  if (length(value_col) > 1) {
    fraction_cols <- c("value_raw", "value_7dav", "value_target", "value_target_7dav",
                       paste0("value_7dav_lag", lagged_term_list),
                       paste0("value_7dav_start_lag", lagged_term_list))
    for (col in fraction_cols) {
      num_col <- paste0(col, suffixes[1])
      denom_col <- paste0(col, suffixes[2])
      if (all(c(num_col, denom_col) %in% colnames(merged_df))) {
        merged_df[[col]] <- combine_fraction(merged_df[[num_col]], merged_df[[denom_col]])
      }
    }
  }
  # A two-column bound applies to the derived fractions, never to numerator or
  # denominator separately. Single-column values were already bounded before
  # target and feature construction, so they need no second clipping pass.
  if (length(value_col) > 1L && !is.na(value_bound)) {
    bounded_cols <- intersect(
      c("value_raw", "value_7dav", "value_target", "value_target_7dav",
        paste0("value_7dav_lag", lagged_term_list),
        paste0("value_7dav_start_lag", lagged_term_list)),
      colnames(merged_df))
    reported <- combine_fraction(df[[value_col[1]]], df[[value_col[2]]])
    above <- sum(reported > value_bound, na.rm = TRUE)
    if (above) {
      warning(sprintf(paste0(
        "%d reported fraction(s) above upper_bound = %s were capped before ",
        "the log1p transformation."), above, format(value_bound)), call. = FALSE)
    }
    for (col in bounded_cols) merged_df[[col]] <- pmin(merged_df[[col]], value_bound)
  }
  merged_df <- add_log_transformed(merged_df, lagged_term_list, log1p_scale = log1p_scale)
  # Upper bound of predictions on the reporting scale: a two-column fraction
  # lies in [0, 1]; a one-column value has none (NA). Predictions are always
  # non-negative.
  merged_df$upper_bound <- value_bound

  merged_df$inv_log_lag <- 1/(merged_df$lag + 1)
  merged_df <- add_params_for_dates(
    merged_df, "reference_date", "lag", temporal_resol
  )

  merged_df <- dplyr::left_join(
    merged_df, genuine_event_lookup,
    by = c("reference_date", "report_date")
  )
  merged_df$genuine_event <- !is.na(merged_df$genuine_event) &
    merged_df$genuine_event

  merged_df <- merged_df %>%
    filter(!(.data$reference_date %in% excluded_reference_dates)) %>%
    filter(.data$lag < ref_lag) %>%
    dplyr::arrange(.data$reference_date, .data$report_date)

  return(tibble::as_tibble(merged_df))
}


#' Build similarity-weight anchors for a forecast origin
#'
#' The observation weights of a model fit compare each training row with the
#' reporting context at the forecast origin. This function records that
#' context: for every reporting lag it keeps the latest row reported on or
#' before `forecast_origin`. All rows of `df` are eligible, including rows
#' carried forward by [fill_missing_updates()] and rows whose target has not
#' yet matured; only rows reported after the origin, and rows whose
#' `log_value_7dav` or `log_value_7dav_lag7` is missing, are excluded.
#'
#' @param df A data frame from [data_preprocessing()] with `report_date`,
#'   `lag`, `log_value_7dav` and `log_value_7dav_lag7`. Pass the complete data,
#'   not only the training rows.
#' @param forecast_origin Date (or character date) of the forecast origin.
#' @param by Optional character vector of further columns that identify a
#'   series, such as `"geo_value"` when `df` holds several locations; one
#'   anchor is kept per lag within each series.
#' @return A data frame with one row per lag (and `by` group): the `by`
#'   columns, `lag`, `ref_7dav_value` (the anchor's `log_value_7dav`) and
#'   `ref_slope_value` (its `log_value_7dav - log_value_7dav_lag7`).
#' @importFrom dplyr %>% group_by ungroup slice_max filter across all_of transmute
#' @export
create_weight_anchors <- function(df, forecast_origin, by = character()) {
  required <- c("report_date", "lag", "log_value_7dav", "log_value_7dav_lag7", by)
  missing_cols <- setdiff(required, colnames(df))
  if (length(missing_cols)) {
    stop("Missing column(s) for weight anchors: ", paste(missing_cols, collapse = ", "))
  }
  forecast_origin <- as.Date(forecast_origin)
  if (length(forecast_origin) != 1L || is.na(forecast_origin)) {
    stop("forecast_origin must be one valid date.")
  }
  df %>%
    as.data.frame() %>%
    filter(as.Date(.data$report_date) <= forecast_origin,
           is.finite(.data$log_value_7dav), is.finite(.data$log_value_7dav_lag7)) %>%
    group_by(across(all_of(c(by, "lag")))) %>%
    slice_max(.data$report_date, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(across(all_of(c(by, "lag"))),
              ref_7dav_value = .data$log_value_7dav,
              ref_slope_value = .data$log_value_7dav - .data$log_value_7dav_lag7) %>%
    as.data.frame()
}

#' Add Weight-Related Features to a Dataframe
#'
#' This function compares each row's log seven-day-average level and weekly log
#' change with the anchor for its reporting lag, as built by
#' [create_weight_anchors()] at the forecast origin. Apply it to training rows
#' only; test rows do not receive similarity weights. [get_model()] turns the
#' two distances into weights `exp(-gamma * level * trend)`, after min-max
#' normalizing each distance across the training rows of that model fit.
#'
#' @param df A data frame containing `log_value_7dav`, `log_value_7dav_lag7`,
#'   `lag` and any `by` columns used to build `anchors`.
#' @param anchors A data frame from [create_weight_anchors()]. Every column
#'   other than `ref_7dav_value` and `ref_slope_value` is a join key, so it
#'   must hold one anchor per key.
#' @return A data frame with `log_7dav_slope`, `ref_slope_value`,
#'   `ref_7dav_value`, `value_slope_diff`, and `value_7dav_diff` added.
#'   It is an error if a row with complete values has no anchor for its lag.
#' @importFrom dplyr %>% mutate left_join
#' @importFrom rlang .data
#' @export
add_weights_related <- function(df, anchors) {
  if (!all(c("log_value_7dav", "log_value_7dav_lag7", "lag") %in% colnames(df))) {
    stop("Missing required columns when adding weighted related features")
  }
  value_cols <- c("ref_7dav_value", "ref_slope_value")
  if (!is.data.frame(anchors) || !all(c("lag", value_cols) %in% names(anchors))) {
    stop("anchors must be a data frame from create_weight_anchors(), with lag, ",
         "ref_7dav_value and ref_slope_value columns.")
  }
  key <- setdiff(names(anchors), value_cols)
  missing_key <- setdiff(key, colnames(df))
  if (length(missing_key)) {
    stop("df lacks the anchor key column(s): ", paste(missing_key, collapse = ", "))
  }
  if (anyDuplicated(anchors[key])) {
    stop("anchors must contain one row per ", paste(key, collapse = " and "), ".")
  }

  combined_df <- as.data.frame(df) %>%
    dplyr::select(-dplyr::any_of(value_cols)) %>%
    mutate(
      log_7dav_slope = .data$log_value_7dav - .data$log_value_7dav_lag7
    ) %>%
    left_join(anchors, by = key) %>%
    mutate(
      value_slope_diff = abs(.data$log_7dav_slope - .data$ref_slope_value),
      value_7dav_diff = abs(.data$log_value_7dav - .data$ref_7dav_value)
    )

  unanchored <- is.na(combined_df$ref_7dav_value) &
    is.finite(combined_df$log_value_7dav) & is.finite(combined_df$log_value_7dav_lag7)
  if (any(unanchored)) {
    stop("No weight anchor for lag(s) ",
         paste(sort(unique(combined_df$lag[unanchored])), collapse = ", "),
         "; build anchors from the complete data available at the forecast origin.")
  }
  combined_df
}
