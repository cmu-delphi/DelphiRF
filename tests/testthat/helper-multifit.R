# Two-spec fixture for revision_forecast_multi(): each spec has its own lag and
# revision pattern, a provisional value (the offset of revision_offset = TRUE)
# and a log-delta extra predictor; one test row's log-delta lies outside the
# training range, so clipping acts on it.
make_multifit_fixture <- function(taus = 0.5) {
  n_per_spec <- 14L
  spec_id <- rep(c("a", "b"), each = n_per_spec)
  day <- rep(seq_len(n_per_spec) - 1L, 2L)
  lag <- rep(c(1, 2), each = n_per_spec)
  predictor <- rep(seq(0.2, 1.5, length.out = n_per_spec), 2L) +
    rep(c(0, 0.25), each = n_per_spec)
  provisional <- 0.5 + 0.3 * sin(day) + rep(c(0, 0.2), each = n_per_spec)
  delta <- 0.04 * cos(2 * day)
  report_date <- as.Date("2023-01-02") + day
  train <- data.frame(
    spec_id = spec_id, reference_date = report_date - lag, lag = lag,
    report_date = report_date, target_date = report_date, predictor = predictor,
    log_delta_value_7dav_lag7 = delta,
    value_slope_diff = abs(predictor - mean(predictor)),
    value_7dav_diff = abs(predictor - stats::median(predictor)),
    log_value_raw = provisional,
    log_value_target = provisional + 0.1 + 0.3 * predictor + 0.5 * delta + 0.05 * cos(3 * day)
  )
  test <- data.frame(
    spec_id = rep(c("a", "b"), each = 2L), reference_date = as.Date("2023-01-20") + 0:3,
    lag = rep(c(1, 2), each = 2L), report_date = as.Date("2023-01-21") + 0:3,
    predictor = c(0.4, 1.1, 0.7, 1.4), log_delta_value_7dav_lag7 = c(0, 0.02, 0.3, -0.01),
    log_value_raw = c(0.3, 0.8, 0.5, 1.2), log_value_target = c(0.6, 1.3, 0.9, 1.6)
  )
  specs <- lapply(c("a", "b"), function(id) list(
    train_rows = which(train$spec_id == id), test_rows = which(test$spec_id == id),
    params_list = c("predictor", "log_delta_value_7dav_lag7"), geo = id,
    test_lag_group = as.character(unique(train$lag[train$spec_id == id]))
  ))
  list(train = train, test = test, specs = specs,
       args = list(taus = taus, smoothed_target = FALSE, working_scale = "log_value",
                   training_end_date = as.Date("2023-01-31"), training_days = 30,
                   lambda = 0.1, gamma = 0.2))
}

run_multifit_fixture <- function(fixture, ...) {
  do.call(revision_forecast_multi, c(list(
    train_data = fixture$train, test_data = fixture$test, specs = fixture$specs
  ), fixture$args, list(...)))
}

# The fitting settings the multi-fit equivalence tests run under.
MULTIFIT_SETTINGS <- list(
  `offset off` = list(revision_offset = FALSE),
  `offset on` = list(revision_offset = TRUE),
  `offset on, pivotal extras penalty and clipping` = list(
    revision_offset = TRUE, extras_penalty = "pivotal", extras_clip = c(0.005, 0.995))
)
