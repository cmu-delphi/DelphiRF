# Helpers for completing a reporting triangle. Callers identify the raw value,
# reference-date, and reporting-lag columns; report dates are derived as
# reference date plus lag. Location columns are optional and are not used by
# these helpers.


# What the two temporal resolutions mean, in one place. temporal_resol is chosen
# by the user; DelphiRF does not detect it.
# - step: days between grid reference dates and between grid report dates; lag
#   terms and the target lag are whole steps.
# - default_lag_terms: lag terms used when none are given.
# - aggregated: the value is already a weekly aggregate (no 7-day average).
# - weekday_indicators: reference- and report-weekday indicators are built.
# - as_reference_date(): maps raw reference dates onto the grid.
# - normalize(): maps raw reports onto the grid (weekly: the last report in each
#   epiweek); check_reports() warns about what that ignores.
resolution_spec <- function(temporal_resol) {
  specs <- list(
    daily = list(step = 1, default_lag_terms = c(1, 7), aggregated = FALSE,
                 weekday_indicators = TRUE, as_reference_date = identity,
                 normalize = function(df, refd_col, lag_col) df,
                 check_reports = function(...) invisible(0L)),
    weekly = list(step = 7, default_lag_terms = c(7, 14), aggregated = TRUE,
                  weekday_indicators = FALSE, as_reference_date = epiweek_end,
                  normalize = normalize_weekly_observations,
                  check_reports = warn_sub_weekly_reports)
  )
  if (length(temporal_resol) != 1L || !temporal_resol %in% names(specs)) {
    stop("Invalid temporal_resol. Choose either 'daily' or 'weekly'.")
  }
  specs[[temporal_resol]]
}

# The Saturday ending the epiweek (Sunday to Saturday) that contains each date.
epiweek_end <- function(x) x + ((6L - as.POSIXlt(x)$wday) %% 7L)

# Weekly mode keeps one report per reference epiweek and report epiweek. Warn
# when the archive has more (revisions on several days of a week, or several
# reference dates in a week): all but the last report are ignored.
warn_sub_weekly_reports <- function(df, value_col, refd_col, lag_col) {
  usable <- stats::complete.cases(df[, value_col, drop = FALSE])
  reference_date <- as.Date(df[[refd_col]][usable])
  report_date <- reference_date + df[[lag_col]][usable]
  known <- !is.na(reference_date) & !is.na(report_date)
  pairs <- unique(data.frame(reference_date = reference_date[known],
                             report_date = report_date[known]))
  ignored <- sum(duplicated(paste(epiweek_end(pairs$reference_date),
                                  epiweek_end(pairs$report_date))))
  if (ignored) {
    warning(sprintf(paste0(
      "temporal_resol = \"weekly\": %d report(s) share their reference and report ",
      "epiweek with a later report and are ignored; only the last report in each ",
      "epiweek is kept. The data are revised more often than weekly; use ",
      "temporal_resol = \"daily\" to keep every revision."), ignored), call. = FALSE)
  }
  invisible(ignored)
}

normalize_weekly_observations <- function(df, refd_col, lag_col) {
  if (nrow(df) == 0) return(df)
  original_reference_date <- as.Date(df[[refd_col]])
  original_report_date <- original_reference_date + df[[lag_col]]
  df[[refd_col]] <- epiweek_end(original_reference_date)
  df$report_date <- epiweek_end(original_report_date)
  df[[lag_col]] <- as.numeric(df$report_date - df[[refd_col]])
  ordering <- order(df[[refd_col]], df$report_date,
                    original_report_date, original_reference_date)
  df <- df[ordering, , drop = FALSE]
  key <- paste(df[[refd_col]], df$report_date, sep = "\r")
  df[!duplicated(key, fromLast = TRUE), , drop = FALSE]
}

# Stop when a reference date has two different values on the same report date.
stop_on_conflicting_releases <- function(df, value_col, refd_col) {
  keys <- unique(df[c(refd_col, "report_date", value_col)])
  conflicting <- unique(keys[duplicated(keys[c(refd_col, "report_date")]),
                             c(refd_col, "report_date")])
  if (nrow(conflicting)) {
    shown <- utils::head(conflicting, 5)
    stop(sprintf(
      "%d reference date/report date pair(s) have more than one value in column '%s'; keep one release per pair. First: %s%s",
      nrow(conflicting), value_col,
      paste(sprintf("reference %s reported %s", format(shown[[refd_col]]),
                    format(shown$report_date)), collapse = "; "),
      if (nrow(conflicting) > 5) "; ..." else ""
    ), call. = FALSE)
  }
  invisible(TRUE)
}

#' Fill missing updates in a reporting triangle
#'
#' Creates a complete reference-date/report-date grid, carries the latest
#' previously reported value forward, and uses zero before the first report.
#' A missing value counts as no update, so the previous value is carried
#' forward. Two rows for the same reference and report date with different
#' values are an error that lists the conflicting dates.
#'
#' @param df A data frame containing the dataset with reference and lagged dates.
#' @param value_col A string specifying the column name containing the values
#'   to be filled and processed.
#' @template refd_col-template
#' @template lag_col-template
#' @param temporal_resol A string specifying the temporal resolution of the data.
#'   Accepts `"daily"` (default) or `"weekly"` for processing in daily or weekly intervals.
#' @param max_report_override Optional maximum report date through which missing
#'   updates should be generated.
#' @param max_lag Optional largest reporting lag, in days, to keep on the grid.
#'   `NULL` (default) keeps every lag. Carrying values forward along report
#'   dates never needs a larger lag, so rows up to `max_lag` are unchanged.
#' @param real_reference_dates_only Logical. `FALSE` (default) lays daily
#'   reference dates out day by day, so reference dates absent from `df` are
#'   grid rows filled with zero. `TRUE` keeps only the reference dates present
#'   in `df` (their rows are unchanged). Weekly grids are unaffected.
#' @return A data frame on the completed reporting grid with `value_raw`,
#'   `reference_date`, `report_date`, and `lag` columns, ordered by report date
#'   and then reference date.
#'
#' @details The grid is completed in long form: for each reference date, the
#'   report dates from that reference date (or the first report date) up to
#'   `max_lag`, each carrying the latest value reported on or before it. This
#'   gives the same rows and values as pivoting the triangle to one column per
#'   reference date and filling down, without building the wide table.
#'
#' @importFrom dplyr %>% distinct
#' @export
fill_missing_updates <- function(df, value_col, refd_col, lag_col, temporal_resol = "daily",
                              max_report_override = NULL, max_lag = NULL,
                              real_reference_dates_only = FALSE) {
  df <- df %>% distinct()  # Remove duplicates if any

  if (nrow(df) == 0) {
    return(data.frame())
  }
  spec <- resolution_spec(temporal_resol)
  df$report_date <- df[[refd_col]] + df[[lag_col]]
  stop_on_conflicting_releases(df, value_col, refd_col)
  df <- spec$normalize(df, refd_col, lag_col)

  # Every reference and report date on the grid, one step apart.
  gap <- spec$step
  all_reference_dates <- seq(min(df[[refd_col]]), max(df[[refd_col]]), by = gap)
  all_report_dates <- seq(min(df[["report_date"]]), max(df[["report_date"]]), by = gap)

  if (!is.null(max_report_override)) {
    max_report_override <- as.Date(max_report_override)
    if (max_report_override > max(all_report_dates)) {
      first_extra <- max(all_report_dates) + gap
      # A weekly as-of date can fall between two reporting-grid dates. In that
      # case there is no complete additional week to add; calling seq() with a
      # positive step and an earlier endpoint raises "wrong sign in 'by'".
      if (first_extra <= max_report_override) {
        extra <- seq(first_extra, max_report_override, by = gap)
        all_report_dates <- c(all_report_dates, extra)
      }
    }
  }

  # Grid cells: for each reference date, the report dates on the grid from the
  # reference date up to max_lag days after it (report >= reference).
  rep_num <- as.numeric(all_report_dates)
  max_lag_value <- if (is.null(max_lag)) Inf else max_lag
  grid_cells <- function(ref_num) {
    first <- findInterval(ref_num, rep_num, left.open = TRUE) + 1L
    last <- if (is.finite(max_lag_value)) findInterval(ref_num + max_lag_value, rep_num) else
      rep(length(rep_num), length(ref_num))
    pmax(last - first + 1L, 0L)
  }

  # The report dates of the full grid's cells must be evenly spaced, as the
  # carry-forward runs along them. Checked on every grid reference date, also
  # when only the present ones are built below.
  n_full <- grid_cells(as.numeric(all_reference_dates))
  if (sum(n_full)) {
    first_full <- findInterval(as.numeric(all_reference_dates), rep_num, left.open = TRUE) + 1L
    covered <- rep_num[unique(sequence(n_full, from = first_full))]
    if (any(diff(sort(covered)) != gap)) {
      stop("Risk exists in forward filling due to irregular gaps in lag values.")
    }
  }

  if (isTRUE(real_reference_dates_only) && gap == 1) {
    all_reference_dates <- sort(unique(as.Date(df[[refd_col]])))
  }
  ref_num <- as.numeric(all_reference_dates)
  n <- grid_cells(ref_num)
  first <- findInterval(ref_num, rep_num, left.open = TRUE) + 1L
  cell_ref <- rep(ref_num, n)
  cell_rep <- rep_num[sequence(n, from = first)]

  # Value of each cell: the latest report of its reference date on or before
  # the cell's report date (a missing value is no update), zero before the
  # first report. Cells are grouped by reference date, in report-date order.
  key_scale <- 1e6
  observed <- match(cell_ref * key_scale + cell_rep,
                    as.numeric(df[[refd_col]]) * key_scale + as.numeric(df$report_date))
  # Integer values stay integer (as the pivot kept them); anything else is numeric.
  source_values <- df[[value_col]]
  if (!is.integer(source_values)) source_values <- as.numeric(source_values)
  value <- source_values[observed]
  position <- seq_along(value)
  latest <- cummax(ifelse(is.na(value), 0L, position))
  group_start <- rep(cumsum(c(1L, n[-length(n)])), n)
  filled <- rep(if (is.integer(source_values)) 0L else 0, length(value))
  has_report <- latest >= group_start & latest > 0L
  filled[has_report] <- value[latest[has_report]]

  # Long format ordered by report date, then reference date.
  ord <- order(cell_rep, cell_ref)
  backfill_df <- data.frame(report_date = as.Date(cell_rep[ord], origin = "1970-01-01"))
  backfill_df[[refd_col]] <- as.character(as.Date(cell_ref[ord], origin = "1970-01-01"))
  backfill_df$value_raw <- filled[ord]
  backfill_df$reference_date <- as.Date(backfill_df[[refd_col]])
  backfill_df$lag <- as.numeric(backfill_df$report_date - backfill_df$reference_date)
  backfill_df <- backfill_df[backfill_df$lag >= 0 & backfill_df$lag <= max_lag_value, , drop = FALSE]
  rownames(backfill_df) <- NULL
  backfill_df
}

#' Get week of a month info according to a date
#'
#' Weeks run Sunday to Saturday. The i-th week of the month is labelled i,
#' except the month's last week: its dates share a week with the first days
#' of the next month and are sparse, so they are labelled 1. A month spanning
#' six weeks is therefore labelled 1, 2, 3, 4, 5, 1.
#'
#' @param date A Date object.
#' @return An integer indicating the week number within the month.
get_weekofmonth <- function(date) {
  if (!inherits(date, "Date")) {
    stop("Input must be a Date object.")
  }

  day <- as.integer(format(date, "%d"))
  first_of_month <- as.Date(format(date, "%Y-%m-01"))

  # Compute the day of the week for the first day of the month
  firstdayofmonth <- as.POSIXlt(first_of_month)$wday + 1L
  # as.POSIXlt() uses Sunday = 0, so the increment gives Sunday = 1.
  # Calculate which week the date belongs to
  week_number <- (day + firstdayofmonth - 2) %/% 7 + 1

  first_of_next_month <- as.Date(format(first_of_month + 32, "%Y-%m-01"))
  last_day <- as.integer(first_of_next_month - first_of_month)
  last_day_week <- ((last_day + firstdayofmonth - 2) %/% 7) + 1

  week_number[week_number == last_day_week] <- 1

  return(week_number)
}
