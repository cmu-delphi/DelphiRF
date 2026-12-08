library(testthat)

# Design with one core predictor and the two kinds of extras: a noise
# log-delta column (with one extreme value) and a week-of-month indicator.
extras_design <- function(n = 120L, seed = 1L) {
  set.seed(seed)
  x <- cbind(log_value_7dav = rnorm(n),
             log_delta_value_7dav_lag7 = c(rnorm(n - 1L, sd = 0.1), 3),
             W1_issue = rep(c(1, 0, 0, 0), length.out = n))
  y <- 0.5 + 1.2 * x[, "log_value_7dav"] + rnorm(n, sd = 0.3)
  list(x = x, y = y, w = runif(n, 0.5, 1.5))
}

test_that("the default extras options leave fit_quantreg_lasso unchanged", {
  d <- extras_design()
  taus <- c(0.1, 0.5, 0.9)
  default_fit <- fit_quantreg_lasso(d$x, d$y, taus, lambda = 0.1, case_weights = d$w)
  fixed_fit <- fit_quantreg_lasso(d$x, d$y, taus, lambda = 0.1, case_weights = d$w,
                                  extras_penalty = "fixed", extras_c = 5)
  expect_identical(default_fit, fixed_fit)
  expect_null(default_fit$extras_penalty)
})

test_that("the pivotal penalty follows its formula and leaves core predictors at lambda", {
  d <- extras_design()
  taus <- c(0.01, 0.5, 0.9)
  fit <- fit_quantreg_lasso(d$x, d$y, taus, lambda = 0.1, case_weights = d$w,
                            extras_penalty = "pivotal", extras_c = 1.1, extras_alpha = 0.1)
  # Expected penalty from the standardized, case-weighted design.
  sx <- scale(d$x)
  wd <- cbind(1, sx) * d$w
  z <- qnorm(1 - 0.1 / (2 * ncol(d$x)))
  norms <- sqrt(colSums(wd^2))
  for (k in seq_along(taus)) {
    tau <- taus[k]
    expected <- c(0, 0.1, 1.1 * sqrt(tau * (1 - tau)) * z * norms[3:4])
    expect_equal(unname(fit$extras_penalty$penalty[, k]), unname(expected), tolerance = 1e-10)
  }
  expect_identical(rownames(fit$extras_penalty$penalty), c("(Intercept)", colnames(d$x)))
  expect_identical(fit$extras_penalty$method, "pivotal")
  # Each fit used that penalty.
  expect_equal(unname(fit$fits[[2]]$lambda), unname(fit$extras_penalty$penalty[, 2]))
})

test_that("a pivotal penalty large enough removes the extras and keeps the core", {
  d <- extras_design()
  fit <- fit_quantreg_lasso(d$x, d$y, 0.5, lambda = 0.1, case_weights = d$w,
                            extras_penalty = "pivotal", extras_c = 1e3)
  expect_equal(unname(fit$coefficients[c("log_delta_value_7dav_lag7", "W1_issue"), 1]),
               c(0, 0), tolerance = 1e-8)
  expect_gt(abs(fit$coefficients["log_value_7dav", 1]), 0.5)
})

test_that("pivotal penalty arguments are checked", {
  d <- extras_design()
  expect_error(fit_quantreg_lasso(d$x, d$y, 0.5, extras_penalty = "pivotal", extras_c = 0),
               "extras_c")
  expect_error(fit_quantreg_lasso(d$x, d$y, 0.5, extras_penalty = "pivotal", extras_alpha = 1),
               "extras_alpha")
  expect_error(fit_quantreg_lasso(d$x, d$y, 0.5, extras_penalty = "other"))
  expect_error(DelphiRF:::check_extras_options("pivotal", 1.1, NULL, "quantgen"), "quantreg")
  expect_error(DelphiRF:::check_extras_options("fixed", 1.1, c(0.9, 0.1), "quantreg"), "extras_clip")
  expect_error(DelphiRF:::check_extras_options("fixed", 1.1, 0.5, "quantreg"), "extras_clip")
})

test_that("clip bounds are training quantiles of the log-delta columns only", {
  d <- extras_design()
  b <- DelphiRF:::extras_clip_bounds(d$x, c(0.005, 0.995))
  expect_identical(names(b$bounds), "log_delta_value_7dav_lag7")
  expect_equal(b$bounds[[1]],
               quantile(d$x[, "log_delta_value_7dav_lag7"], c(0.005, 0.995), names = FALSE))
  newx <- rbind(d$x[1, ], d$x[1, ])
  newx[, "log_delta_value_7dav_lag7"] <- c(-50, 50)
  newx[, "W1_issue"] <- c(7, 7)
  clipped <- DelphiRF:::clip_extras(newx, b)
  expect_equal(clipped[, "log_delta_value_7dav_lag7"], b$bounds[[1]])
  expect_equal(clipped[, "W1_issue"], c(7, 7))
  expect_identical(DelphiRF:::clip_extras(newx, NULL), newx)
})

test_that("the defaults add nothing to the fit contract", {
  expect_length(DelphiRF:::extras_contract("fixed", 1.1, NULL), 0L)
  expect_length(DelphiRF:::extras_contract("fixed", 7, NULL), 0L)
  expect_named(DelphiRF:::extras_contract("pivotal", 1.1, c(0.005, 0.995)),
               c("extras_penalty", "extras_c", "extras_clip"))
})

# Forecast fixture with extras columns; the last test row has an extreme log-delta.
extras_fixture <- function(n = 60L, seed = 2L) {
  set.seed(seed)
  report_date <- as.Date("2023-01-02") + seq_len(n) - 1L
  core <- seq(0.2, 1.5, length.out = n) + rnorm(n, sd = 0.05)
  delta <- rnorm(n, sd = 0.05)
  train <- data.frame(
    reference_date = report_date - 1, lag = 1, report_date = report_date,
    target_date = report_date, log_value_7dav = core,
    log_delta_value_7dav_lag7 = delta, W1_issue = rep(c(1, 0, 0, 0), length.out = n),
    value_slope_diff = abs(core - mean(core)), value_7dav_diff = abs(core - median(core)),
    log_value_target_7dav = 0.3 + core + 0.8 * delta + rnorm(n, sd = 0.05)
  )
  test <- data.frame(
    reference_date = as.Date("2023-03-10") + 0:2, lag = 1,
    report_date = as.Date("2023-03-11") + 0:2,
    log_value_7dav = c(0.5, 0.9, 1.2), log_delta_value_7dav_lag7 = c(0, 0.02, 2),
    W1_issue = c(1, 0, 0), log_value_target_7dav = NA_real_
  )
  params <- c("log_value_7dav", "log_delta_value_7dav_lag7", "W1_issue")
  list(train = train, test = test, params = params,
       specs = list(list(train_rows = seq_len(n), test_rows = 1:3, params_list = params,
                         geo = "g", test_lag_group = "1")))
}

run_extras <- function(fixture, ...) {
  revision_forecast_multi(
    train_data = fixture$train, test_data = fixture$test, specs = fixture$specs,
    taus = c(0.1, 0.5, 0.9), working_scale = "log_value",
    training_end_date = as.Date("2023-03-31"), training_days = 90,
    save_models = "none", ...)[[1L]]
}

test_that("revision_forecast_multi defaults equal the previous behaviour, stated explicitly", {
  fx <- extras_fixture()
  expect_identical(run_extras(fx),
                   run_extras(fx, extras_penalty = "fixed", extras_c = 1.1, extras_clip = NULL))
})

test_that("clipping changes only forecast rows outside the training range", {
  fx <- extras_fixture()
  plain <- run_extras(fx)
  clipped <- run_extras(fx, extras_clip = c(0.005, 0.995))
  cols <- paste0("predicted_tau", c(0.1, 0.5, 0.9))
  expect_equal(as.matrix(clipped[1:2, cols]), as.matrix(plain[1:2, cols]))
  # Row 3's log-delta (2) is set to the training 99.5% quantile.
  hi <- quantile(fx$train$log_delta_value_7dav_lag7, 0.995, names = FALSE)
  fx_at_bound <- fx
  fx_at_bound$test$log_delta_value_7dav_lag7[3] <- hi
  expect_equal(as.matrix(clipped[3, cols]), as.matrix(run_extras(fx_at_bound)[3, cols]))
  expect_false(isTRUE(all.equal(as.matrix(clipped[3, cols]), as.matrix(plain[3, cols]))))
  # The returned test columns keep their original values.
  expect_equal(clipped$log_delta_value_7dav_lag7, fx$test$log_delta_value_7dav_lag7)
})

test_that("revision_forecast_multi matches revision_forecast with the extras options", {
  fx <- extras_fixture()
  opts <- list(extras_penalty = "pivotal", extras_c = 1.1, extras_clip = c(0.005, 0.995))
  multi <- do.call(run_extras, c(list(fx), opts))
  single <- do.call(revision_forecast, c(list(
    train_data = fx$train, test_data = fx$test, taus = c(0.1, 0.5, 0.9),
    params_list = fx$params, working_scale = "log_value", geo = "g", test_lag_group = "1",
    training_end_date = as.Date("2023-03-31"), training_days = 90,
    model_save_dir = withr::local_tempdir()), opts))
  cols <- paste0("predicted_tau", c(0.1, 0.5, 0.9))
  expect_equal(as.matrix(multi[cols]), as.matrix(single[cols]))
})

test_that("cached models keep their names at the defaults and reload their clip bounds", {
  fx <- extras_fixture()
  dir <- withr::local_tempdir()
  forecast <- function(train_models, ...) revision_forecast(
    train_data = fx$train, test_data = fx$test, taus = c(0.1, 0.5, 0.9),
    params_list = fx$params, working_scale = "log_value", geo = "g", test_lag_group = "1",
    training_end_date = as.Date("2023-03-31"), training_days = 90,
    model_save_dir = dir, train_models = train_models, ...)
  files <- function() list.files(dir, recursive = TRUE, full.names = TRUE)
  forecast(TRUE)
  default_files <- files()
  forecast(TRUE, extras_penalty = "fixed", extras_c = 3)
  expect_identical(files(), default_files)

  fitted <- forecast(TRUE, extras_penalty = "pivotal", extras_clip = c(0.005, 0.995))
  new_file <- setdiff(files(), default_files)
  expect_length(new_file, 1L)
  reloaded <- suppressMessages(forecast(FALSE, extras_penalty = "pivotal",
                                        extras_clip = c(0.005, 0.995)))
  expect_identical(fitted, reloaded)
  model <- readRDS(new_file)
  expect_identical(names(attr(model, "extras_clip")$bounds), "log_delta_value_7dav_lag7")
  expect_identical(attr(model, "fit_contract")$extras_penalty, "pivotal")
})

test_that("a rank-deficient extra column is dropped and the others are penalized", {
  d <- extras_design()
  x <- cbind(d$x, log_delta_value_7dav_lag14 = d$x[, "log_delta_value_7dav_lag7"])
  fit <- fit_quantreg_lasso(x, d$y, 0.5, lambda = 0.1, case_weights = d$w,
                            extras_penalty = "pivotal")
  expect_identical(fit$dropped_predictors, "log_delta_value_7dav_lag14")
  expect_identical(rownames(fit$extras_penalty$penalty),
                   c("(Intercept)", colnames(d$x)))
  expect_equal(unname(fit$coefficients["log_delta_value_7dav_lag14", 1]), 0)
})

test_that("bundled models keep their clip bounds and forecast as unsaved fits", {
  fx <- extras_fixture()
  dir <- withr::local_tempdir()
  opts <- list(extras_penalty = "pivotal", extras_clip = c(0.005, 0.995))
  unsaved <- do.call(run_extras, c(list(fx), opts))
  bundled <- revision_forecast_multi(
    train_data = fx$train, test_data = fx$test, specs = fx$specs,
    taus = c(0.1, 0.5, 0.9), working_scale = "log_value",
    training_end_date = as.Date("2023-03-31"), training_days = 90,
    save_models = "bundle", model_save_dir = dir,
    extras_penalty = "pivotal", extras_clip = c(0.005, 0.995))[[1L]]
  expect_identical(bundled, unsaved)
  bundle <- readRDS(file.path(dir, "models_bundle.rds"))
  expect_identical(names(attr(bundle[[1]]$model, "extras_clip")$bounds),
                   "log_delta_value_7dav_lag7")
})

test_that("the wrappers pass the extras options to revision_forecast", {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, extras_penalty, extras_c,
                                 extras_clip, ...) {
      seen$args <- list(extras_penalty, extras_c, extras_clip)
      data.frame(wis_working = 0)
    },
    .package = "DelphiRF"
  )
  expected <- list("pivotal", 2, c(0.01, 0.99))

  df <- data.frame(
    reference_date = as.Date("2024-01-01") + 0:39,
    report_date = as.Date("2024-01-02") + 0:39,
    target_date = as.Date("2024-02-01"), lag = 8L
  )
  cv_revision_forecast(df, test_lag = 8L, taus = 0.5, working_scale = "log_value",
                       lambda_candidates = 0.1, gamma_candidates = 0.1,
                       lag_pad_candidates = 0, n_folds = 2,
                       genuine_training = FALSE, genuine_testing = FALSE,
                       extras_penalty = "pivotal", extras_c = 2, extras_clip = c(0.01, 0.99))
  expect_identical(seen$args, expected)

  seen$args <- NULL
  cutoff <- as.Date("2024-01-10")
  values <- 1:14
  nowcast_df <- data.frame(
    reference_date = cutoff - 12L + 0:13, report_date = cutoff - 12L + 0:13,
    target_date = cutoff, genuine_event = TRUE, lag = 8L,
    value_7dav = values, value_7dav_lag7 = values,
    log_value_7dav = log1p(values), log_value_7dav_lag7 = log1p(values)
  )
  delphirf_nowcast_preprocessed(
    nowcast_df, testing_start_date = cutoff, working_scale = "log_value",
    test_lag_groups = 8, lag_pad = 0, training_days = 30,
    extras_penalty = "pivotal", extras_c = 2, extras_clip = c(0.01, 0.99))
  expect_identical(seen$args, expected)

  expect_error(
    cv_revision_forecast(df, test_lag = 8L, taus = 0.5, working_scale = "log_value",
                         model_backend = "quantgen", extras_penalty = "pivotal"),
    "quantreg")
})
