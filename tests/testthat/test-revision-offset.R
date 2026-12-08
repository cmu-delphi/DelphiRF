library(testthat)

# Fixture as in test-forecast-multi.R, with a provisional value column.
offset_fixture <- function() {
  n <- 14L
  day <- seq_len(n) - 1L
  report_date <- as.Date("2023-01-02") + day
  predictor <- seq(0.2, 1.5, length.out = n)
  provisional <- 0.5 + 0.3 * sin(day)
  train <- data.frame(
    reference_date = report_date - 1, lag = 1, report_date = report_date,
    target_date = report_date, predictor = predictor,
    value_slope_diff = abs(predictor - mean(predictor)),
    value_7dav_diff = abs(predictor - stats::median(predictor)),
    log_value_raw = provisional,
    log_value_target = provisional + 0.2 + 0.4 * predictor
  )
  test <- data.frame(
    reference_date = as.Date("2023-01-20") + 0:2, lag = 1,
    report_date = as.Date("2023-01-21") + 0:2,
    predictor = c(0.4, 0.9, 1.3), log_value_raw = c(0.1, 0.6, 1.0),
    log_value_target = NA_real_
  )
  list(train = train, test = test,
       specs = list(list(train_rows = seq_len(n), test_rows = 1:3, params_list = "predictor",
                         geo = "g", test_lag_group = "1")))
}

run_offset_fixture <- function(fixture, ...) {
  revision_forecast_multi(
    train_data = fixture$train, test_data = fixture$test, specs = fixture$specs,
    taus = 0.5, smoothed_target = FALSE, working_scale = "log_value",
    training_end_date = as.Date("2023-01-31"), training_days = 30,
    lambda = 0, gamma = 0, save_models = "none", ...)[[1L]]
}

test_that("revision_offset_column picks the provisional value at the target's smoothing", {
  expect_null(DelphiRF:::revision_offset_column(FALSE, TRUE))
  expect_identical(DelphiRF:::revision_offset_column(TRUE, TRUE), "log_value_7dav")
  expect_identical(DelphiRF:::revision_offset_column(TRUE, FALSE), "log_value_raw")
  expect_error(DelphiRF:::revision_offset_column(NA, FALSE), "TRUE or FALSE")
})

test_that("offset_response subtracts the offset column", {
  frame <- data.frame(y = c(2, 3), z = c(0.5, 1))
  expect_identical(DelphiRF:::offset_response(frame, "y"), c(2, 3))
  expect_identical(DelphiRF:::offset_response(frame, "y", "z"), c(1.5, 2))
  expect_error(DelphiRF:::offset_response(frame, "y", "w"), "missing")
})

test_that("the offset fit predicts provisional value plus the fitted remaining revision", {
  fixture <- offset_fixture()
  with_offset <- run_offset_fixture(fixture, revision_offset = TRUE)
  # The remaining revision is exactly 0.2 + 0.4 * predictor, so the unpenalized
  # median fit recovers it and the prediction adds the provisional value back
  # (predictions are returned on the reporting scale, exp(working) - 1).
  working <- fixture$test$log_value_raw + 0.2 + 0.4 * fixture$test$predictor
  expect_equal(with_offset$predicted_tau0.5, exp(working) - 1, tolerance = 1e-6)
})

test_that("revision_offset = TRUE is the default of every forecasting entry point", {
  for (f in c("revision_forecast", "revision_forecast_multi", "cv_revision_forecast",
              "delphirf_nowcast_preprocessed")) {
    expect_identical(formals(getFromNamespace(f, "DelphiRF"))$revision_offset, TRUE, label = f)
  }
  fixture <- offset_fixture()
  expect_identical(run_offset_fixture(fixture), run_offset_fixture(fixture, revision_offset = TRUE))
})

test_that("a test row without the offset value is not forecast", {
  fixture <- offset_fixture()
  fixture$test$log_value_raw[2] <- NA
  result <- run_offset_fixture(fixture, revision_offset = TRUE)
  expect_equal(nrow(result), 2L)
})

# Two specs with different revision patterns, for the fitting modes of revision_forecast_multi().
offset_multi_fixture <- function() {
  n <- 14L
  day <- rep(seq_len(n) - 1L, 2L)
  spec_id <- rep(c("a", "b"), each = n)
  lag <- rep(c(1, 2), each = n)
  report_date <- as.Date("2023-01-02") + day
  predictor <- rep(seq(0.2, 1.5, length.out = n), 2L) + rep(c(0, 0.25), each = n)
  provisional <- 0.5 + 0.3 * sin(day) + rep(c(0, 0.2), each = n)
  train <- data.frame(
    spec_id = spec_id, reference_date = report_date - lag, lag = lag, report_date = report_date,
    target_date = report_date, predictor = predictor,
    value_slope_diff = abs(predictor - mean(predictor)),
    value_7dav_diff = abs(predictor - stats::median(predictor)),
    log_value_raw = provisional,
    log_value_target = provisional + 0.1 + 0.3 * predictor + 0.05 * cos(3 * day))
  test <- data.frame(
    spec_id = rep(c("a", "b"), each = 2L), reference_date = as.Date("2023-01-20") + 0:3,
    lag = rep(c(1, 2), each = 2L), report_date = as.Date("2023-01-21") + 0:3,
    predictor = c(0.4, 1.1, 0.7, 1.4), log_value_raw = c(0.3, 0.8, 0.5, 1.2),
    log_value_target = NA_real_)
  specs <- lapply(c("a", "b"), function(id) list(
    train_rows = which(train$spec_id == id), test_rows = which(test$spec_id == id),
    params_list = "predictor", geo = id,
    test_lag_group = as.character(unique(train$lag[train$spec_id == id]))))
  list(train = train, test = test, specs = specs,
       args = list(taus = c(0.25, 0.5, 0.75), smoothed_target = FALSE, working_scale = "log_value",
                   training_end_date = as.Date("2023-01-31"), training_days = 30,
                   lambda = 0.1, gamma = 0.2))
}

run_offset_multi <- function(fixture, ...) {
  do.call(revision_forecast_multi, c(list(train_data = fixture$train, test_data = fixture$test,
                                          specs = fixture$specs), fixture$args, list(...)))
}

test_that("with the offset, multi-fit matches one revision_forecast() call per spec", {
  fixture <- offset_multi_fixture()
  cache <- tempfile("offset-single-")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  single <- lapply(fixture$specs, function(spec) do.call(revision_forecast, c(list(
    train_data = fixture$train[spec$train_rows, , drop = FALSE],
    test_data = fixture$test[spec$test_rows, , drop = FALSE],
    params_list = spec$params_list, geo = spec$geo, test_lag_group = spec$test_lag_group,
    model_save_dir = cache, revision_offset = TRUE), fixture$args)))
  multi <- run_offset_multi(fixture, save_models = "none", revision_offset = TRUE)
  expect_identical(multi, single)
  # The offset changes the fit.
  expect_false(isTRUE(all.equal(multi, run_offset_multi(
    fixture, save_models = "none", revision_offset = FALSE))))
})

test_that("cached offset models reload with their offset and are not mixed with plain fits", {
  fixture <- offset_multi_fixture()
  cache <- tempfile("offset-cache-")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  fitted <- run_offset_multi(fixture, save_models = "per_fit", model_save_dir = cache,
                             revision_offset = TRUE)
  files <- list.files(cache, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
  expect_length(files, 2L)
  expect_true(all(vapply(files, function(f) identical(attr(readRDS(f), "offset"), "log_value_raw"),
                         logical(1))))
  reloaded <- suppressMessages(run_offset_multi(
    fixture, save_models = "per_fit", model_save_dir = cache, train_models = FALSE,
    revision_offset = TRUE))
  expect_identical(reloaded, fitted)

  # A cache of plain fits is not used for an offset fit: the contract differs, so
  # the offset models are fitted afresh and give the offset forecasts.
  plain_cache <- tempfile("offset-plain-cache-")
  on.exit(unlink(plain_cache, recursive = TRUE), add = TRUE)
  run_offset_multi(fixture, save_models = "per_fit", model_save_dir = plain_cache,
                   revision_offset = FALSE)
  from_plain_cache <- suppressWarnings(suppressMessages(run_offset_multi(
    fixture, save_models = "per_fit", model_save_dir = plain_cache, train_models = FALSE,
    revision_offset = TRUE)))
  expect_identical(from_plain_cache, fitted)
})

test_that("bundled offset models carry the offset and forecast as the per-fit cache", {
  fixture <- offset_multi_fixture()
  per_fit_cache <- tempfile("offset-per-fit-")
  bundle_cache <- tempfile("offset-bundle-")
  on.exit(unlink(c(per_fit_cache, bundle_cache), recursive = TRUE), add = TRUE)
  per_fit <- run_offset_multi(fixture, save_models = "per_fit", model_save_dir = per_fit_cache,
                              revision_offset = TRUE)
  bundled <- run_offset_multi(fixture, save_models = "bundle", model_save_dir = bundle_cache,
                              bundle_name = "offset.rds", revision_offset = TRUE)
  expect_identical(bundled, per_fit)
  bundle <- readRDS(file.path(bundle_cache, "offset.rds"))
  expect_length(bundle, 2L)
  expect_true(all(vapply(bundle, function(x) identical(attr(x$model, "offset"), "log_value_raw"),
                         logical(1))))
})

test_that("parallel and sequential offset fits are identical", {
  skip_on_os("windows")
  fixture <- offset_multi_fixture()
  sequential <- run_offset_multi(fixture, save_models = "none", n_cores = 1L, revision_offset = TRUE)
  parallel <- run_offset_multi(fixture, save_models = "none", n_cores = 2L, revision_offset = TRUE)
  expect_identical(parallel, sequential)
})
