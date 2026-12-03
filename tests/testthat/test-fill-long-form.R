library(testthat)

# The pivot-based implementation fill_missing_updates() used before the grid
# was completed in long form, kept here as the reference the new one must match.
pivot_fill_reference <- function(df, value_col, refd_col, lag_col, temporal_resol = "daily",
                                 max_report_override = NULL, max_lag = NULL) {
  df <- dplyr::distinct(df)
  df$report_date <- df[[refd_col]] + df[[lag_col]]
  if (temporal_resol == "weekly") {
    df <- DelphiRF:::normalize_weekly_observations(df, refd_col, lag_col)
  }
  gap <- if (temporal_resol == "daily") 1 else 7
  by <- if (temporal_resol == "daily") "day" else "7 days"
  all_reference_dates <- seq(min(df[[refd_col]]), max(df[[refd_col]]), by = by)
  all_report_dates <- seq(min(df$report_date), max(df$report_date), by = by)
  if (!is.null(max_report_override)) {
    max_report_override <- as.Date(max_report_override)
    if (max_report_override > max(all_report_dates)) {
      first_extra <- max(all_report_dates) + gap
      if (first_extra <= max_report_override) {
        all_report_dates <- c(all_report_dates, seq(first_extra, max_report_override, by = gap))
      }
    }
  }
  grid <- tidyr::expand_grid(.reference_date = all_reference_dates, report_date = all_report_dates)
  names(grid)[names(grid) == ".reference_date"] <- refd_col
  if (!is.null(max_lag)) {
    grid <- grid[as.numeric(grid$report_date - grid[[refd_col]]) <= max_lag, , drop = FALSE]
  }
  filled <- dplyr::left_join(grid, df, by = c(refd_col, "report_date"))
  filled <- filled[filled$report_date >= filled[[refd_col]], , drop = FALSE]
  wide <- tidyr::pivot_wider(dplyr::arrange(filled, .data$report_date), id_cols = "report_date",
                             names_from = dplyr::all_of(refd_col), values_from = dplyr::all_of(value_col))
  wide <- tidyr::fill(wide, dplyr::everything(), .direction = "down")
  wide[is.na(wide)] <- 0
  long <- tidyr::pivot_longer(wide, -report_date, values_to = "value_raw", names_to = refd_col)
  long$reference_date <- as.Date(long[[refd_col]])
  long$lag <- as.numeric(long$report_date - long$reference_date)
  long <- long[long$lag >= 0 & long$lag <= (if (is.null(max_lag)) Inf else max_lag), , drop = FALSE]
  as.data.frame(long)
}

same_frame <- function(a, b) {
  rownames(a) <- NULL; rownames(b) <- NULL
  expect_identical(a, b)
}

random_triangle <- function(seed, weekly_reference = FALSE, n_ref = 40, n_rows = 300) {
  set.seed(seed)
  start <- as.Date("2023-01-07")
  refs <- if (weekly_reference) start + 7 * (0:(n_ref %/% 7)) else start + 0:(n_ref - 1)
  ref <- sample(refs, n_rows, replace = TRUE)
  lag <- sample(0:30, n_rows, replace = TRUE)
  df <- data.frame(ref_date = ref, lag = lag, value = round(runif(n_rows, 0, 50), 2))
  df <- df[!duplicated(df[c("ref_date", "lag")]), ]
  df$value[sample(nrow(df), 5)] <- NA  # missing values count as no update
  df
}

test_that("long-form fill matches the pivot fill on daily data", {
  for (seed in 1:5) {
    df <- random_triangle(seed)
    for (max_lag in list(NULL, 10, 45)) {
      same_frame(fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = max_lag),
                 pivot_fill_reference(df, "value", "ref_date", "lag", "daily", max_lag = max_lag))
    }
    override <- max(df$ref_date + df$lag) + 9
    same_frame(fill_missing_updates(df, "value", "ref_date", "lag", "daily",
                                    max_report_override = override, max_lag = 20),
               pivot_fill_reference(df, "value", "ref_date", "lag", "daily",
                                    max_report_override = override, max_lag = 20))
  }
})

test_that("long-form fill matches the pivot fill on weekly data", {
  for (seed in 1:3) {
    df <- random_triangle(seed, weekly_reference = TRUE, n_ref = 70)
    df$lag <- 7 * (df$lag %/% 7)
    df <- df[!duplicated(df[c("ref_date", "lag")]), ]
    same_frame(fill_missing_updates(df, "value", "ref_date", "lag", "weekly", max_lag = 21),
               pivot_fill_reference(df, "value", "ref_date", "lag", "weekly", max_lag = 21))
  }
})

test_that("real_reference_dates_only keeps the rows of the reference dates present", {
  df <- random_triangle(7, weekly_reference = TRUE, n_ref = 70)
  all_days <- fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = 40)
  real <- fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = 40,
                               real_reference_dates_only = TRUE)
  expect_setequal(unique(real$reference_date), unique(df$ref_date))
  same_frame(real, all_days[all_days$reference_date %in% df$ref_date, ])
})

test_that("data_preprocessing with real_reference_dates_only matches on the real reference dates", {
  for (seed in 1:3) {
    df <- random_triangle(seed, weekly_reference = TRUE, n_ref = 120, n_rows = 600)
    df$value[is.na(df$value)] <- 1
    args <- list(df = df, value_col = "value", refd_col = "ref_date", lag_col = "lag", ref_lag = 14,
                 lagged_term_list = c(7, 14), value_type = "count", temporal_resol = "daily",
                 smoothed = TRUE)
    full <- as.data.frame(do.call(data_preprocessing, args))
    real <- as.data.frame(do.call(data_preprocessing, c(args, list(real_reference_dates_only = TRUE))))
    keep <- full[full$reference_date %in% df$ref_date, , drop = FALSE]
    rownames(keep) <- NULL; rownames(real) <- NULL
    expect_identical(real, keep)
  }
})

test_that("real_reference_dates_only builds every day when a 7-day average is taken", {
  df <- random_triangle(3, weekly_reference = TRUE, n_ref = 120, n_rows = 600)
  df$value[is.na(df$value)] <- 1
  args <- list(df = df, value_col = "value", refd_col = "ref_date", lag_col = "lag", ref_lag = 14,
               lagged_term_list = c(7, 14), value_type = "count", temporal_resol = "daily",
               smoothed = FALSE)
  expect_identical(do.call(data_preprocessing, c(args, list(real_reference_dates_only = TRUE))),
                   do.call(data_preprocessing, args))
})

test_that("real_reference_dates_only accepts reference dates further apart than max_lag", {
  # Two reference weeks 140 days apart with max_lag 40: the present dates alone
  # leave report dates without a cell, the full daily grid does not.
  df <- data.frame(ref_date = as.Date(c("2023-01-07", "2023-01-07", "2023-05-27", "2023-05-27")),
                   lag = c(4, 11, 4, 11), value = c(1, 2, 3, 4))
  all_days <- fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = 40)
  real <- fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = 40,
                               real_reference_dates_only = TRUE)
  same_frame(real, all_days[all_days$reference_date %in% df$ref_date, ])
  same_frame(all_days, pivot_fill_reference(df, "value", "ref_date", "lag", "daily", max_lag = 40))
})

test_that("integer values stay integer, as with the pivot fill", {
  df <- data.frame(ref_date = as.Date("2023-01-01") + c(0, 0, 1, 2, 2), lag = c(0L, 2L, 0L, 1L, 3L),
                   value = c(1L, 3L, NA, 7L, 9L))
  for (max_lag in list(NULL, 2)) {
    filled <- fill_missing_updates(df, "value", "ref_date", "lag", "daily", max_lag = max_lag)
    expect_type(filled$value_raw, "integer")
    same_frame(filled, pivot_fill_reference(df, "value", "ref_date", "lag", "daily", max_lag = max_lag))
  }
})

test_that("the high-level wrappers pass real_reference_dates_only through", {
  df <- data.frame(reference_date = as.Date("2023-01-07") + 7 * (0:3), lag = 4,
                   value = 1:4, geo_value = "g")
  for (real in c(FALSE, TRUE)) {
    seen <- list()
    local_mocked_bindings(data_preprocessing = function(...) {
      seen[[length(seen) + 1L]] <<- list(...)$real_reference_dates_only
      tibble::tibble()
    })
    suppressWarnings(delphirf_nowcast(df, as_of = as.Date("2023-02-01"), ref_lag = 14,
                                      temporal_resol = "daily", real_reference_dates_only = real,
                                      model_save_dir = tempfile("wrapper-")))
    suppressWarnings(delphirf_backtest(df, test_dates = as.Date("2023-02-01"), ref_lag = 14,
                                       temporal_resol = "daily", real_reference_dates_only = real,
                                       model_save_dir = tempfile("wrapper-")))
    expect_identical(seen, list(real, real))
  }
  expect_false(formals(delphirf_nowcast)$real_reference_dates_only)
  expect_false(formals(delphirf_backtest)$real_reference_dates_only)
})
