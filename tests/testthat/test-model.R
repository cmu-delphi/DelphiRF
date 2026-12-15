# Load testthat for unit testing
library(testthat)
library(dplyr)
library(stringr)

set.seed(20261005)

# Constants
indicator <- "chng"
signal <- "outpatient"
geo_level <- "state"
signal_suffix <- ""
lambda <- 0.1
gamma <- 0.1
test_lag_group <- 1
model_save_dir <- tempfile("delphirf-model-cache-")
geo <- "pa"
value_type <- "fraction"
date_format = "%Y%m%d"
training_days <- 7
training_end_date <- as.Date("2022-01-01")

# Generate Test Data
n_train <- 1000
n_test <- 60
main_covariate <- c("log_value_7dav")
weights_related <- c("value_7dav_diff", "value_slope_diff")
dayofweek_covariate <- c("Mon_ref")
response <- "log_value_target"
train_beta_vs <- log(rbeta(n_train, 2, 5))
test_beta_vs <- log(rbeta(n_test, 2, 5))
train_data <- data.frame(log_value_7dav = train_beta_vs,
                         log_value_target = train_beta_vs)
test_data <- data.frame(log_value_7dav = test_beta_vs,
                        log_value_target = test_beta_vs)
for (cov in weights_related){
  train_data[[cov]] <- rnorm(n_train, 0, 1)
  test_data[[cov]] <- rnorm(n_test, 0, 1)
}
for (cov in c(dayofweek_covariate)){
  train_data[[cov]] <- sample(c(0, 1), n_train, replace = TRUE)
  test_data[[cov]] <- sample(c(0, 1), n_test, replace = TRUE)
}
covariates <- c(main_covariate, dayofweek_covariate)

# Training rows at one reporting lag for the revision_forecast() tests: random
# predictor and target around `level`, weights features in [0, 1].
single_lag_train <- function(nn, lag = 3L, start = as.Date("2021-01-01"), seed = NULL,
                             target_delay = lag, level = 0) {
  if (!is.null(seed)) set.seed(seed)
  dates <- seq(start, by = "day", length.out = nn)
  data.frame(reference_date = dates, report_date = dates + lag, target_date = dates + target_delay,
             lag = lag, log_value_7dav = rnorm(nn, level), log_value_target = rnorm(nn, level),
             value_7dav_diff = runif(nn), value_slope_diff = runif(nn))
}

test_that("testing the generation of model filename prefix", {
  model_file_name <- generate_filename(indicator, signal,
                                       geo_level, signal_suffix, lambda, gamma,
                                       training_end_date=training_end_date,
                                       model_save_dir=model_save_dir)
  expected <- str_interp(
    file.path(
      model_save_dir,
      "chng_outpatient_state/${format(training_end_date, date_format)}_tau_all_tw365_lambda0.1_gamma0.1.rds"
    )
  )
  expect_equal(model_file_name, expected)

  unlink(file.path(model_save_dir, "chng_outpatient_state"), recursive = TRUE)
})

test_that("model APIs default to the persistent user cache, except cross-validation", {
  expected_default <- quote(default_model_save_dir())
  expected_dir <- if (getRversion() >= "4.0.0") {
    tools::R_user_dir("DelphiRF", "cache")
  } else {
    file.path(tempdir(), "DelphiRF", "models")
  }

  expect_identical(formals(generate_filename)$model_save_dir, expected_default)
  expect_identical(formals(revision_forecast)$model_save_dir, expected_default)
  # Fold models are tuning by-products and go to a temporary directory.
  expect_null(formals(cv_revision_forecast)$model_save_dir)
  expect_identical(formals(delphirf_nowcast_preprocessed)$model_save_dir, expected_default)
  expect_identical(default_model_save_dir(), expected_dir)
})

test_that("generating a model filename does not create its cache directory", {
  cache_dir <- tempfile("delphirf-filename-only-")

  path <- generate_filename(
    indicator, signal, geo_level, signal_suffix, lambda, gamma,
    training_end_date = training_end_date,
    model_save_dir = cache_dir
  )

  expect_false(dir.exists(cache_dir))
  expect_true(startsWith(path, cache_dir))
})

test_that("testing prediction column exponentiation", {
  # Basic example
  input <- data.frame(
    reference_date = 5,
    predicted_tau0.1 = c(0, 1, 1),
    predicted_tau0.5 = c(2, 0, 1)
  )
  expected <- data.frame(
    reference_date = 5,
    predicted_tau0.1 = exp(c(0, 1, 1)) - 1,
    predicted_tau0.5 = exp(c(2, 0, 1)) - 1,
    predicted_tau0.1_working = c(0, 1, 1),
    predicted_tau0.5_working = c(2, 0, 1)
  )
  expect_equal(expected, exponentiate_preds(input, c(0.1, 0.5)))
  expect_error(exponentiate_preds(input, c(0.1, 0.5), log1p_scale = 0), "log1p_scale must be")
  expect_error(exponentiate_preds(input, c(0.1, 0.5), log1p_scale = c(1, 2)), "log1p_scale must be")
  expect_error(exponentiate_preds(input, c(0.1, 0.5), upper_bound = -1), "upper_bound must be")
  expect_error(exponentiate_preds(input, c(0.1, 0.5), upper_bound = c(1, 1)), "upper_bound must be")


  # Realistic test df
  pred_cols = paste0("predicted_tau", TAUS)
  test_data <- mutate(test_data, reference_date = as.Date("2022-12-02"))

  for (tau in TAUS){
    test_data[[paste0("predicted_tau", as.character(tau))]] <- log(quantile(exp(train_beta_vs), tau))
  }

  expected <- test_data
  for (col_name in pred_cols){
    expected[[paste0(col_name, "_working")]] <- test_data[[col_name]]
    # Counts are clamped below at zero.
    expected[[col_name]] <- pmax(exp(test_data[[col_name]]) - 1, 0)
  }

  result <- exponentiate_preds(test_data, TAUS)
  expect_equal(result, expected)

  # Fractions: a * expm1(z), clamped to [0, 1].
  fraction_input <- data.frame(predicted_tau0.1 = log1p(c(0.001, 0.3, 0.9) / 0.01),
                               predicted_tau0.5 = c(log1p(49), log1p(200), -1))
  fraction_result <- exponentiate_preds(
    fraction_input, c(0.1, 0.5), log1p_scale = 0.01, upper_bound = 1
  )
  expect_equal(fraction_result$predicted_tau0.1, c(0.001, 0.3, 0.9))
  expect_equal(fraction_result$predicted_tau0.5, c(0.49, 1, 0))
  expect_equal(fraction_result$predicted_tau0.1_working, fraction_input$predicted_tau0.1)
  expect_equal(fraction_result$predicted_tau0.5_working, fraction_input$predicted_tau0.5)

  # Counts: a * expm1(z), clamped below at zero only.
  count_result <- exponentiate_preds(
    data.frame(predicted_tau0.5 = c(-1, 0, log1p(499))), 0.5, log1p_scale = 2
  )
  expect_equal(count_result$predicted_tau0.5, c(0, 0, 998))
})

test_that("testing generating or loading the model", {
  # Check the model that does not exist
  tau <- 0.5
  gamma <- 0.1
  lambda <- 0.1
  model_file_name <- generate_filename(indicator, signal,
                                       geo_level, signal_suffix, lambda, gamma,
                                       geo=geo, test_lag_group=test_lag_group,
                                       training_end_date=training_end_date,
                                       training_days=training_days,
                                       model_save_dir=model_save_dir)
  # Generate the model and check again
  obj <- get_model(model_file_name, train_data, covariates, response, TAUS,
                   lambda, gamma, "glpk", train_models=TRUE)
  saved <- attr(obj, "model_path")
  # The file name carries the first eight characters of the contract hash.
  expect_match(basename(saved), "_c[0-9a-f]{8}[.]rds$")
  expect_equal(sub("_c[0-9a-f]{8}[.]rds$", ".rds", saved), model_file_name)
  expect_true(file.exists(saved))
  created <- file.info(saved)$ctime
  expect_equal(attr(obj, "gamma"), gamma)
  expect_equal(attr(obj, "lambda"), lambda)

  # Check that the model was not generated again.
  # Load existed model
  obj <- get_model(model_file_name, train_data, covariates, response, TAUS,
                   lambda, gamma, "glpk", train_models=FALSE)
  expect_equal(attr(obj, "model_path"), saved)
  expect_equal(file.info(saved)$ctime, created)
  # No temporary file is left behind by the atomic write.
  expect_equal(list.files(dirname(saved), all.files = TRUE, no.. = TRUE), basename(saved))

  unlink(file.path(model_save_dir, "chng_outpatient_state"), recursive = TRUE)
})

test_that("each fitting contract has its own cache file and a mismatch is caught", {
  cache <- tempfile("contract-cache-")
  path <- file.path(cache, "model.rds")
  on.exit(unlink(cache, recursive = TRUE))
  contract <- list(training_end_date = "2022-01-01", target_lag = 14)
  fit <- function(train_models, data = train_data, taus = c(0.1, 0.5, 0.9),
                  fit_contract = contract, lam = lambda) {
    get_model(path, data, covariates, response, taus, lam, gamma, "glpk",
              train_models = train_models, fit_contract = fit_contract)
  }

  fitted <- fit(TRUE)
  stored <- attr(fitted, "fit_contract")
  expect_equal(stored$taus, c(0.1, 0.5, 0.9))
  expect_equal(stored$covariates, covariates)
  expect_equal(stored$target_lag, 14)

  expect_message(loaded <- fit(FALSE), "Loading from")
  expect_equal(coef(loaded), coef(fitted))
  expect_equal(attr(loaded, "model_path"), attr(fitted, "model_path"))

  # A different contract maps to a different file: it is never loaded in
  # place of the first model, and both files are kept.
  shifted <- train_data
  shifted$log_value_target <- shifted$log_value_target + 1
  variants <- list(
    taus = function() fit(FALSE, taus = c(0.25, 0.5, 0.75)),
    data = function() fit(FALSE, data = shifted),
    cutoff = function() fit(FALSE, fit_contract = modifyList(contract, list(training_end_date = "2022-02-01"))),
    lambda = function() fit(FALSE, lam = 1)
  )
  for (name in names(variants)) {
    expect_warning(other <- variants[[name]](), "does not exist; training new model")
    expect_false(identical(attr(other, "model_path"), attr(fitted, "model_path")), info = name)
  }
  expect_length(list.files(cache), 1L + length(variants))

  # Safety net: a file whose stored contract differs from its name is rejected.
  wrong <- fitted
  attr(wrong, "fit_contract")$taus <- c(0.25, 0.5, 0.75)
  saveRDS(wrong, attr(fitted, "model_path"))
  expect_error(fit(FALSE), "differing field\\(s\\): taus")
  attr(wrong, "fit_contract") <- NULL
  saveRDS(wrong, attr(fitted, "model_path"))
  expect_error(fit(FALSE), "has no fitting contract")
})

test_that("quantreg backend implements non-negative case weights", {
  x <- matrix(1, nrow = 3, ncol = 1,
              dimnames = list(NULL, "constant_predictor"))
  y <- c(0, 10, 10)
  weighted <- fit_quantreg_lasso(
    x, y, taus = 0.5, lambda = 0.1, case_weights = c(10, 1, 1)
  )
  unweighted <- fit_quantreg_lasso(
    x, y, taus = 0.5, lambda = 0.1, case_weights = rep(1, 3)
  )
  newx <- matrix(1, nrow = 1, ncol = 1)
  expect_lt(abs(predict(weighted, newx)), 1e-5)
  expect_equal(as.numeric(predict(unweighted, newx)), 10, tolerance = 1e-5)
  expect_error(
    fit_quantreg_lasso(x, y, 0.5, case_weights = c(1, -1, 1)),
    "non-negative"
  )
})

test_that("default quantreg backend supports multiple quantiles and records backend", {
  x <- matrix(seq_len(30), ncol = 2,
              dimnames = list(NULL, c("x1", "x2")))
  y <- seq_len(15)
  fit <- fit_quantreg_lasso(x, y, taus = c(0.1, 0.5, 0.9), lambda = 0.1)
  prediction <- predict(fit, x[1:4, , drop = FALSE])
  expect_equal(dim(prediction), c(4L, 3L))

  path <- tempfile(fileext = ".rds")
  obj <- get_model(
    path, train_data, covariates, response, 0.5,
    lambda, gamma, "glpk", TRUE,
    model_backend = "quantreg"
  )
  expect_s3_class(obj, "delphirf_quantreg_lasso")
  expect_equal(attr(obj, "model_backend"), "quantreg")
  unlink(path)
})

test_that("duplicate quantile levels are fitted and predicted only once", {
  x <- cbind(first = seq_len(20), second = (seq_len(20))^2)
  y <- 3 * x[, "first"] - 0.5 * x[, "second"]
  fit <- fit_quantreg_lasso(x, y, taus = c(0.5, 0.1, 0.5, 0.1), lambda = 0)

  expect_identical(fit$taus, c(0.5, 0.1))
  expect_equal(ncol(fit$coefficients), 2L)

  test_data <- data.frame(
    first = x[1:3, "first"],
    second = x[1:3, "second"],
    response = y[1:3]
  )
  result <- get_prediction(
    test_data, taus = c(0.5, 0.1, 0.5, 0.1),
    covariates = c("first", "second"), obj = fit
  )
  expect_equal(
    grep("^predicted_tau", names(result), value = TRUE),
    c("predicted_tau0.5", "predicted_tau0.1")
  )
})

test_that("quantreg backend handles rank-deficient predictors", {
  x <- cbind(
    original = seq_len(30),
    duplicate = 2 * seq_len(30),
    constant = 1
  )
  y <- seq_len(30) + rep(c(-1, 0, 1), 10)

  fit <- fit_quantreg_lasso(x, y, taus = c(0.1, 0.5, 0.9))
  predictions <- predict(fit, newx = x[1:3, , drop = FALSE])

  expect_equal(dim(predictions), c(3L, 3L))
  expect_true(all(is.finite(predictions)))
  expect_true(length(fit$dropped_predictors) >= 2L)
  expect_equal(nrow(fit$coefficients), ncol(x) + 1L)
})

test_that("named prediction data are validated and reordered", {
  x <- data.frame(first = seq_len(20), second = (seq_len(20))^2)
  y <- 3 * x$first - 0.5 * x$second
  fit <- fit_quantreg_lasso(x, y, taus = 0.5, lambda = 0)

  expected <- predict(fit, x[1:4, , drop = FALSE])
  reordered <- x[1:4, c("second", "first"), drop = FALSE]
  expect_equal(predict(fit, reordered), expected)

  expect_error(
    predict(fit, x[1:4, "first", drop = FALSE]),
    "missing: second"
  )
  with_extra <- x[1:4, , drop = FALSE]
  with_extra$other <- 1
  expect_error(predict(fit, with_extra), "unexpected: other")

  duplicated <- as.matrix(x[1:4, , drop = FALSE])
  colnames(duplicated) <- c("first", "first")
  expect_error(
    predict(fit, duplicated),
    "missing: second; duplicated: first"
  )
})

test_that("unnamed prediction matrices retain positional behavior", {
  x <- cbind(first = seq_len(20), second = (seq_len(20))^2)
  y <- 3 * x[, "first"] - 0.5 * x[, "second"]
  fit <- fit_quantreg_lasso(x, y, taus = 0.5, lambda = 0)
  newx <- unname(x[1:4, , drop = FALSE])

  expect_equal(predict(fit, newx), predict(fit, x[1:4, , drop = FALSE]))
  expect_error(
    predict(fit, newx[, 1, drop = FALSE]),
    "does not have the fitted number of predictors"
  )
})

test_that("optional quantgen backend records its backend", {
  skip_if_not_installed("quantgen")
  legacy_path <- tempfile(fileext = ".rds")
  legacy <- get_model(
    legacy_path, train_data, covariates, response, 0.5,
    lambda, gamma, "glpk", TRUE,
    model_backend = "quantgen"
  )
  expect_equal(attr(legacy, "model_backend"), "quantgen")
  expect_true(is.finite(as.numeric(predict(
    legacy, newx = as.matrix(test_data[1, covariates, drop = FALSE])
  ))))
  unlink(legacy_path)
})

test_that("testing making predictions", {
  # Mock model object for testing
  tau <- 0.5
  model_file_name <- generate_filename(indicator, signal,
                                       geo_level, signal_suffix, lambda, gamma,
                                       geo=geo, test_lag_group=test_lag_group,
                                       training_end_date=training_end_date,
                                       training_days=training_days,
                                       model_save_dir=model_save_dir)

  obj <- get_model(model_file_name, train_data, covariates, response, tau,
                   lambda, gamma, "glpk", train_models=TRUE)

  expect_error(get_prediction(test_data, tau, covariates, NULL),
               "Model not found. Ensure the model is trained or loaded before prediction.")

  result <- get_prediction(test_data, tau, covariates, obj)

  expect_s3_class(result, "tbl_df")
  expect_true("predicted_tau0.5" %in% colnames(result))
  expect_equal(nrow(result), nrow(test_data))
  expect_false(any(is.na(result$predicted_tau0.5)))
  expect_true("gamma" %in% colnames(result))
  expect_true("lambda" %in% colnames(result))
  expect_equal(unique(result$gamma), gamma)
  expect_equal(unique(result$lambda), lambda)
  unlink(file.path(model_save_dir, "chng_outpatient_state"), recursive = TRUE)
})


test_that("evaluate uses twice mean pinball loss and preserves missing rows", {
  taus <- c(0.1, 0.5, 0.9)
  test_data <- data.frame(
    reference_date = c(as.Date("2022-01-01"), as.Date("2022-01-02")),
    report_date = c(as.Date("2022-01-02"), as.Date("2022-01-02")),
    location = "test_location",
    predicted_tau0.1 = c(8, NA),
    predicted_tau0.5 = c(9, NA),
    predicted_tau0.9 = c(13, NA),
    response = c(10, NA)
  )

  result <- evaluate(test_data, taus, "response")

  expect_s3_class(result, "data.frame")
  expect_true("wis" %in% colnames(result))
  expect_type(result$wis, "double")
  expected <- mean(c(0.4, 1.0, 0.6))
  expect_equal(result$wis, c(expected, NA_real_), tolerance = 1e-12)
})

test_that("median-only WIS equals absolute error for either error sign", {
  test_data <- data.frame(
    predicted_tau0.5 = c(8, 12, 10),
    response = c(10, 10, 10)
  )

  result <- evaluate(test_data, 0.5, "response")

  expect_equal(result$wis, c(2, 2, 0))
  expect_equal(result$wis, abs(test_data$predicted_tau0.5 - test_data$response))
})

test_that("testing data_filteration", {
  data <- data.frame(lag = -5:5, value = rnorm(11))

  # Test with lag_pad as a single value
  result <- data_filteration(test_lag = 0, data = data, lag_pad = 2)
  expected_lags <- -2:2
  expect_equal(result$lag, expected_lags)

  # Test with lag_pad as a vector (different left and right padding)
  result <- data_filteration(test_lag = 0, data = data, lag_pad = c(3, 1))
  expected_lags <- -3:1
  expect_equal(result$lag, expected_lags)

  # Test with lag_pad larger than two elements (should issue a warning)
  expect_warning(
    data_filteration(test_lag = 0, data = data, lag_pad = c(2, 1, 5)),
    "lag_pad has more than two elements. Only the first two will be used."
  )

  # Test edge case: when no data matches the filtering condition
  result <- data_filteration(test_lag = 10, data = data, lag_pad = 1)
  expect_equal(nrow(result), 0)  # Should return an empty dataframe

  # Test with test_lag as a vector
  result <- data_filteration(test_lag = c(-1, 1), data = data, lag_pad = 2)
  expected_lags <- -3:3
  expect_equal(result$lag, expected_lags)

  # Test with test_lag larger than two elements
  expect_warning(
    data_filteration(test_lag = c(-1, 0, 1), data = data, lag_pad = 2),
    "test_lag has more than two elements. Only the first two will be used."
  )

  # Test with lag_pad as a vector as while test_lag_group as a vector
  result <- data_filteration(test_lag = c(-1, 1), data = data, lag_pad = c(1, 2))
  expected_lags <- -2:3
  expect_equal(result$lag, expected_lags)

})

test_that("revision_forecast with train_models=FALSE loads cached model and produces identical predictions", {
  tmpdir <- tempfile()
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE))

  set.seed(42)
  nn_train <- 200
  nn_test  <- 30

  make_rf_data <- function(nn, start_date) {
    dates <- seq(as.Date(start_date), by = "day", length.out = nn)
    data.frame(
      reference_date   = dates,
      report_date      = dates + 3L,
      target_date      = dates + 3L,
      lag              = 3L,
      value_7dav       = runif(nn, 0, 1),
      log_value_7dav   = rnorm(nn),
      log_value_target = rnorm(nn),
      value_7dav_diff  = rnorm(nn),
      value_slope_diff = rnorm(nn),
      Mon_ref          = sample(c(0L, 1L), nn, replace = TRUE)
    )
  }

  train_data <- make_rf_data(nn_train, "2021-01-01")
  test_data  <- make_rf_data(nn_test,  "2021-07-20")

  rf_args <- list(
    taus             = 0.5,
    smoothed_target  = FALSE,
    params_list      = c("log_value_7dav", "Mon_ref"),
    temporal_resol   = "daily",
    lambda           = 0.1,
    gamma            = 0.1,
    lp_solver        = "glpk",
    model_save_dir   = tmpdir,
    indicator        = "test",
    signal           = "sig",
    geo_level        = "state",
    geo              = "pa",
    training_days    = nn_train,
    make_predictions = TRUE,
    revision_offset  = FALSE
  )

  result_fit <- do.call(
    revision_forecast,
    c(list(train_data = train_data, test_data = test_data, train_models = TRUE), rf_args)
  )
  expect_s3_class(result_fit, "tbl_df")
  expect_gt(nrow(result_fit), 0)

  result_cached <- do.call(
    revision_forecast,
    c(list(train_data = train_data, test_data = test_data, train_models = FALSE), rf_args)
  )
  expect_gt(nrow(result_cached), 0)
  expect_equal(result_fit$predicted_tau0.5, result_cached$predicted_tau0.5)
})

test_that("revision_forecast without predictions still fits every lambda-gamma model", {
  tmpdir <- tempfile()
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE))

  nn <- 60
  train_data <- single_lag_train(nn, seed = 7)

  result <- revision_forecast(
    train_data = train_data, test_data = train_data[0, ], taus = 0.5,
    smoothed_target = FALSE, params_list = "log_value_7dav",
    lambda = c(0.1, 1), gamma = c(0.1, 1),
    model_save_dir = tmpdir, indicator = "test", signal = "sig",
    geo = "pa", training_days = nn, train_models = TRUE, make_predictions = FALSE, revision_offset = FALSE
  )

  expect_equal(nrow(result), 0L)
  saved <- list.files(tmpdir, pattern = "[.]rds$", recursive = TRUE)
  expect_length(saved, 4L)
  for (combo in c("lambda0.1_gamma0.1", "lambda0.1_gamma1",
                  "lambda1_gamma0.1", "lambda1_gamma1")) {
    expect_true(any(grepl(combo, saved, fixed = TRUE)), info = combo)
  }
})

test_that("preprocessed nowcasting trains through the cutoff", {
  cutoff <- as.Date("2024-01-10")
  n_train <- 12L
  n_test <- 2L
  values <- seq_len(n_train + n_test)
  df <- data.frame(
    reference_date = seq(cutoff - n_train, by = "day", length.out = n_train + n_test),
    report_date = c(seq(cutoff - n_train, cutoff - 1L, by = "day"),
                    seq(cutoff, by = "day", length.out = n_test)),
    target_date = rep(cutoff, n_train + n_test),
    genuine_event = rep(TRUE, n_train + n_test),
    lag = rep(8L, n_train + n_test),
    value_7dav = values,
    value_7dav_lag7 = values,
    log_value_7dav = log1p(values),
    log_value_7dav_lag7 = log1p(values)
  )

  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, ...) {
      test_data$latest_training_report_date <- max(train_data$report_date)
      test_data
    },
    .package = "DelphiRF"
  )

  result <- delphirf_nowcast_preprocessed(
    df,
    testing_start_date = cutoff,
    test_lag_groups = 8,
    lag_pad = 0,
    training_days = 30
  )

  expect_s3_class(result, "tbl_df")
  expect_true(all(result$latest_training_report_date <= cutoff))
  expect_equal(unique(result$latest_training_report_date), cutoff)
})

test_that("preprocessed nowcasting honors an explicit training end date", {
  cutoff <- as.Date("2024-01-10")
  training_end <- cutoff - 3L
  dates <- seq(cutoff - 12L, cutoff + 1L, by = "day")
  values <- seq_along(dates)
  df <- data.frame(
    reference_date = dates,
    report_date = dates,
    target_date = dates,
    genuine_event = TRUE,
    lag = 8L,
    value_7dav = values,
    value_7dav_lag7 = values,
    log_value_7dav = log1p(values),
    log_value_7dav_lag7 = log1p(values)
  )

  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, training_end_date, ...) {
      test_data$latest_training_report_date <- max(train_data$report_date)
      test_data$received_training_end_date <- as.Date(training_end_date)
      test_data
    },
    .package = "DelphiRF"
  )

  result <- delphirf_nowcast_preprocessed(
    df,
    testing_start_date = cutoff,
    training_end_date = training_end,
    test_lag_groups = 8,
    lag_pad = 0,
    training_days = 30,
    genuine_training = FALSE,
    genuine_testing = FALSE
  )

  expect_true(all(result$latest_training_report_date <= training_end))
  expect_equal(unique(result$received_training_end_date), training_end)
  expect_error(
    delphirf_nowcast_preprocessed(df, testing_start_date = cutoff,
    training_end_date = cutoff + 1L),
    "cannot be after the forecast origin"
  )
})

test_that("forecast entry points validate the training cutoff", {
  minimal <- data.frame(
    report_date = as.Date("2024-01-01"),
    target_date = as.Date("2024-01-01"),
    lag = 1
  )

  expect_error(
    revision_forecast(
      minimal, minimal[0, ], taus = 0.5,
      training_end_date = "not-a-date"
    ),
    "training_end_date must be empty or one valid date"
  )
  expect_error(
    revision_forecast(
      minimal, minimal[0, ], taus = 0.5,
      training_end_date = c("2024-01-01", "2024-01-02")
    ),
    "training_end_date must be empty or one valid date"
  )
  expect_error(
    cv_revision_forecast(
      minimal, test_lag = 1, taus = 0.5,
      training_end_date = "not-a-date",
      genuine_training = FALSE, genuine_testing = FALSE
    ),
    "training_end_date must be empty or one valid date"
  )
})

test_that("cross-validation respects its training window", {
  training_end <- as.Date("2024-02-01")
  target_dates <- c(
    rep(as.Date("2024-01-01"), 10),
    rep(seq(training_end - 9L, training_end, by = "day"), each = 3),
    rep(training_end + 1L, 10)
  )
  nn <- length(target_dates)
  df <- data.frame(
    reference_date = as.Date("2023-12-01") + seq_len(nn),
    report_date = rep(training_end, nn),
    target_date = target_dates,
    lag = rep(8L, nn)
  )
  seen <- new.env(parent = emptyenv())
  seen$training_target_dates <- list()
  seen$validation_target_dates <- list()

  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, ...) {
      seen$training_target_dates[[length(seen$training_target_dates) + 1L]] <-
        train_data$target_date
      seen$validation_target_dates[[length(seen$validation_target_dates) + 1L]] <-
        test_data$target_date
      data.frame(wis_reporting = 0)
    },
    .package = "DelphiRF"
  )

  cv_revision_forecast(
    df, test_lag = 8L, taus = 0.5, lambda_candidates = 0.1, gamma_candidates = 0.1,
    lag_pad_candidates = 0, n_folds = 2,
    training_end_date = training_end, training_days = 10,
    genuine_training = FALSE, genuine_testing = FALSE
  )

  used_dates <- c(
    unlist(seen$training_target_dates),
    unlist(seen$validation_target_dates)
  )
  expect_gt(length(used_dates), 0L)
  expect_true(all(used_dates > training_end - 10L))
  expect_true(all(used_dates <= training_end))
})

test_that("quantile rearrangement sorts each prediction row", {
  predictions <- matrix(c(
    0.4, 0.2, 0.1, 0.9, 0.3,
    1.0, 1.0, 0.5, 2.0, 1.5
  ), nrow = 2, byrow = TRUE)
  rearranged <- rearrange_quantile_predictions(predictions)
  expect_equal(rearranged[1, ], c(0.1, 0.2, 0.3, 0.4, 0.9))
  expect_equal(rearranged[2, ], c(0.5, 1.0, 1.0, 1.5, 2.0))
  expect_true(all(apply(rearranged, 1, function(x) all(diff(x) >= 0))))
})

test_that("get_prediction returns monotone quantiles", {
  test_data <- data.frame(x = c(0, 1), truth = c(0, 0))
  fake_model <- structure(list(), gamma = 0.1, lambda = 0.1)
  local_mocked_bindings(
    predict = function(object, newx) {
      matrix(rep(c(0.4, 0.2, 0.1, 0.9, 0.3), each = nrow(newx)),
             nrow = nrow(newx))
    },
    .package = "DelphiRF"
  )
  result <- get_prediction(test_data, c(.1, .2, .5, .8, .9), "x", fake_model)
  expect_equal(as.numeric(result[1, paste0("predicted_tau", c(.1,.2,.5,.8,.9))]),
               c(0.1, 0.2, 0.3, 0.4, 0.9))
})

test_that("forecasts carry WIS only on the reporting scale", {
  cache <- tempfile("wis-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  train <- single_lag_train(60, seed = 3, level = 5)
  test <- train[1:5, ]
  taus <- c(0.1, 0.5, 0.9)
  # One value column (no upper bound) and a two-column fraction (bounded by 1).
  for (scale in list(list(shift = 1, bound = NA_real_), list(shift = 0.01, bound = 1))) {
    train$upper_bound <- scale$bound
    test$upper_bound <- scale$bound
    result <- revision_forecast(train, test, taus = taus, smoothed_target = FALSE,
                                params_list = "log_value_7dav", log1p_scale = scale$shift,
                                model_save_dir = cache, revision_offset = FALSE)
    expect_false("wis" %in% names(result))
    working <- as.matrix(result[paste0("predicted_tau", taus, "_working")])
    reporting <- as.matrix(result[paste0("predicted_tau", taus)])
    truth_reporting <- pmax(scale$shift * expm1(result$log_value_target), 0)
    if (!is.na(scale$bound)) truth_reporting <- pmin(truth_reporting, scale$bound)
    expect_equal(reporting, pmin(pmax(scale$shift * expm1(working), 0),
                                 if (is.na(scale$bound)) Inf else scale$bound),
                 ignore_attr = TRUE)
    expect_false("wis_working" %in% names(result))
    for (i in seq_len(nrow(result))) {
      expect_equal(result$wis_reporting[i],
                   weighted_interval_score(taus, reporting[i, ] - truth_reporting[i]))
    }
  }
})

test_that("a group whose test rows all lack predictors returns no forecasts", {
  cache <- tempfile("empty-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  train <- single_lag_train(40, seed = 4)
  test <- train[1:3, ]
  test$log_value_7dav <- NA_real_
  result <- revision_forecast(train, test, taus = c(0.1, 0.5, 0.9), smoothed_target = FALSE,
                              params_list = "log_value_7dav", model_save_dir = cache, revision_offset = FALSE)
  expect_equal(nrow(result), 0L)
  # The model is still fitted and saved for this group.
  expect_length(list.files(cache, pattern = "[.]rds$", recursive = TRUE), 1L)
})

test_that("cross-validation writes fold models to a temporary directory", {
  df <- data.frame(
    reference_date = as.Date("2024-01-01") + 0:39,
    report_date = as.Date("2024-01-02") + 0:39,
    target_date = as.Date("2024-02-01"), lag = 8L
  )
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, model_save_dir, ...) {
      seen$dir <- model_save_dir
      dir.create(model_save_dir, recursive = TRUE, showWarnings = FALSE)
      data.frame(wis_reporting = 0)
    },
    .package = "DelphiRF"
  )
  cv_revision_forecast(df, test_lag = 8L, taus = 0.5, lambda_candidates = 0.1, gamma_candidates = 0.1,
                       lag_pad_candidates = 0, n_folds = 2,
                       genuine_training = FALSE, genuine_testing = FALSE)
  expect_true(startsWith(normalizePath(dirname(seen$dir)), normalizePath(tempdir())))
  expect_false(identical(seen$dir, default_model_save_dir()))
  expect_false(dir.exists(seen$dir))
})

test_that("cross-validation assigns balanced folds from eligible test-lag rows", {
  reference_dates <- as.Date("2024-01-01") + 0:19
  df <- expand.grid(
    reference_date = reference_dates,
    lag = 6:8,
    KEEP.OUT.ATTRS = FALSE
  )
  df$report_date <- df$reference_date + df$lag
  df$target_date <- df$report_date
  df$genuine_event <- TRUE
  df$genuine_event[df$lag == 7L & seq_len(nrow(df)) %% 7L == 0L] <- FALSE
  df$row_key <- paste(df$reference_date, df$lag)

  seen <- new.env(parent = emptyenv())
  run_cv <- function(input) {
    seen$calls <- list()
    cv_revision_forecast(
      input, test_lag = 7L, taus = 0.5, lambda_candidates = 0.1, gamma_candidates = 0.1,
      lag_pad_candidates = 1L, n_folds = 5,
      genuine_training = FALSE, genuine_testing = TRUE
    )
    seen$calls
  }

  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, ...) {
      seen$calls[[length(seen$calls) + 1L]] <- list(
        train = train_data,
        validation = test_data
      )
      data.frame(wis_reporting = 0)
    },
    .package = "DelphiRF"
  )

  original <- run_cv(df)
  reordered <- run_cv(df[sample(seq_len(nrow(df))), , drop = FALSE])

  original_validation <- lapply(original, function(x) x$validation$row_key)
  reordered_validation <- lapply(reordered, function(x) x$validation$row_key)
  expect_identical(original_validation, reordered_validation)

  fold_sizes <- lengths(original_validation)
  expect_lte(max(fold_sizes) - min(fold_sizes), 1L)
  expect_true(all(fold_sizes > 0L))

  validation_rows <- do.call(rbind, lapply(original, `[[`, "validation"))
  expected_rows <- df[df$lag == 7L & df$genuine_event, , drop = FALSE]
  expect_true(all(validation_rows$lag == 7L))
  expect_true(all(validation_rows$genuine_event))
  expect_setequal(validation_rows$row_key, expected_rows$row_key)
  expect_equal(anyDuplicated(validation_rows$row_key), 0L)

  expect_true(all(vapply(original, function(x) {
    all(c(6L, 7L, 8L) %in% x$train$lag)
  }, logical(1))))
  expect_true(all(vapply(original, function(x) {
    !any(x$validation$row_key %in% x$train$row_key)
  }, logical(1))))
})

test_that("cross-validation handles fewer eligible rows than requested folds", {
  df <- data.frame(
    reference_date = as.Date("2024-01-01") + 0:14,
    report_date = as.Date("2024-01-08") + 0:14,
    target_date = as.Date("2024-01-08") + 0:14,
    lag = 7L,
    genuine_event = seq_len(15) <= 3L
  )
  calls <- 0L
  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, ...) {
      calls <<- calls + 1L
      expect_equal(nrow(test_data), 1L)
      data.frame(wis_reporting = 0)
    },
    .package = "DelphiRF"
  )

  expect_warning(
    cv_revision_forecast(
      df, test_lag = 7L, taus = 0.5, lambda_candidates = 0.1, gamma_candidates = 0.1,
      lag_pad_candidates = 0L, n_folds = 5,
      genuine_training = FALSE, genuine_testing = TRUE
    ),
    "using 3 folds instead of 5"
  )
  expect_equal(calls, 3L)

  df$genuine_event <- FALSE
  expect_warning(
    result <- cv_revision_forecast(
      df, test_lag = 7L, taus = 0.5, lambda_candidates = 0.1, gamma_candidates = 0.1,
      lag_pad_candidates = 0L, n_folds = 5,
      genuine_training = FALSE, genuine_testing = TRUE
    ),
    "No rows are eligible"
  )
  expect_true(is.na(result$scores$mean_wis_reporting))
  expect_equal(calls, 3L)
})

test_that("cross-validation supports all-row and equal-location aggregation", {
  df <- data.frame(
    reference_date = as.Date("2024-01-01") + 0:19,
    report_date = as.Date("2024-01-08") + 0:19,
    target_date = as.Date("2024-01-08") + 0:19,
    lag = 7L,
    geo_value = c(rep("large", 15), rep("small", 5))
  )
  local_mocked_bindings(
    revision_forecast = function(train_data, test_data, ...) {
      data.frame(
        geo_value = test_data$geo_value,
        wis_reporting = ifelse(test_data$geo_value == "large", 1, 10)
      )
    },
    .package = "DelphiRF"
  )
  run <- function(aggregation) cv_revision_forecast(
    df, test_lag = 7L, taus = 0.5,
    lambda_candidates = 0.1, gamma_candidates = 0.1,
    lag_pad_candidates = 0L, n_folds = 2,
    genuine_training = FALSE, genuine_testing = FALSE,
    score_aggregation = aggregation
  )$scores$mean_wis_reporting

  expect_equal(run("all_rows"), 3.25)
  expect_equal(run("equal_locations"), 5.5)
  expect_error(run("unknown"), "should be one of")
})

test_that("training rows whose target matures after the training end date are dropped", {
  cache <- tempfile("maturity-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  train <- single_lag_train(40, lag = 2L, start = as.Date("2024-01-01"), seed = 5,
                            target_delay = 7L)
  end <- train$reference_date[30]
  fit_once <- function(data) {
    revision_forecast(data, data[1:2, ], taus = 0.5, smoothed_target = FALSE,
                      params_list = "log_value_7dav", training_end_date = as.character(end), model_save_dir = cache,
                      make_predictions = FALSE, revision_offset = FALSE)
    path <- list.files(cache, pattern = "[.]rds$", full.names = TRUE, recursive = TRUE)
    model <- readRDS(path)
    unlink(path)
    model
  }
  # Reported by the end date but maturing after it: these rows carry future
  # target values and must not be used.
  expect_true(any(train$report_date <= end & train$target_date > end))
  model <- fit_once(train)
  expect_length(model$training_weights, sum(train$target_date <= end))

  # Changing the targets of rows that are not yet mature changes nothing.
  leaked <- train
  leaked$log_value_target[leaked$target_date > end] <- 1e6
  expect_equal(coef(fit_once(leaked)), coef(model))

  expect_error(revision_forecast(train[setdiff(names(train), "target_date")], train[1:2, ],
                                 taus = 0.5, params_list = "log_value_7dav",
                                 model_save_dir = cache),
               "target_date")
})

test_that("a constant training response is fitted and saved like any other", {
  cache <- tempfile("constant-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  train <- single_lag_train(30, lag = 2L, start = as.Date("2024-01-01"), seed = 9)
  train$log_value_target <- log1p(50)
  test <- train[1:3, ]
  test$log_value_7dav[2] <- NA
  result <- revision_forecast(train, test, taus = c(0.1, 0.5, 0.9), smoothed_target = FALSE,
                              params_list = "log_value_7dav", lambda = c(0.1, 1),
                              gamma = c(0.1, 1), model_save_dir = cache, revision_offset = FALSE)
  # One forecast set per lambda-gamma pair, for the rows with every predictor.
  expect_setequal(paste(result$lambda, result$gamma),
                  c("0.1 0.1", "0.1 1", "1 0.1", "1 1"))
  expect_equal(nrow(result), 4L * 2L)
  expect_false(as.Date("2024-01-02") %in% result$reference_date)
  expect_equal(result$predicted_tau0.5, rep(50, nrow(result)), tolerance = 1e-5)
  # Every model is saved for later use.
  expect_length(list.files(cache, pattern = "[.]rds$", recursive = TRUE), 4L)
})

# ------------------------------------------------- simplex fallback for the interior-point solver
lasso_objective <- function(x, y, tau, penalty, b) {
  r <- y - drop(x %*% b)
  sum(r * (tau - (r < 0))) + sum(penalty * abs(b)) / 2
}

simulated_lasso_data <- function(seed = 7) {
  set.seed(seed)
  x <- matrix(rnorm(400 * 4), ncol = 4, dimnames = list(NULL, paste0("x", 1:4)))
  y <- drop(1 + x %*% c(0.5, -1, 0, 0.2) + rnorm(400))
  list(x = x, y = y)
}

test_that("the simplex solves rq.fit.lasso's problem", {
  d <- simulated_lasso_data()
  design <- cbind(`(Intercept)` = 1, d$x)
  penalty <- c(0, rep(5, 4))
  for (tau in c(0.1, 0.5, 0.9)) {
    interior <- quantreg::rq.fit.lasso(design, d$y, tau = tau, lambda = penalty)$coefficients
    simplex <- lasso_by_simplex(design, d$y, tau, penalty)
    expect_equal(simplex$solver, "simplex fallback")
    expect_equal(unname(simplex$coefficients), unname(interior), tolerance = 1e-6)
    expect_equal(lasso_objective(design, d$y, tau, penalty, simplex$coefficients),
                 lasso_objective(design, d$y, tau, penalty, interior), tolerance = 1e-9)
  }
})

test_that("a fit the interior-point solver completes is unchanged", {
  d <- simulated_lasso_data()
  local_mocked_bindings(lasso_by_simplex = function(...) stop("the fallback must not run"))
  fit <- fit_quantreg_lasso(d$x, d$y, taus = c(0.1, 0.5, 0.9), lambda = 0.1)
  # The same object as before the fallback existed: no solver record.
  expect_named(unclass(fit), c("coefficients", "taus", "centers", "scales", "predictor_names",
                               "fits", "training_weights", "dropped_predictors"))
  expect_null(fit$solvers)
})

test_that("a singular-design failure is solved by the simplex fallback", {
  d <- simulated_lasso_data()
  reference <- fit_quantreg_lasso(d$x, d$y, taus = c(0.1, 0.5), lambda = 0.1)
  original <- quantreg::rq.fit.lasso
  local_mocked_bindings(
    rq.fit.lasso = function(x, y, tau = 0.5, ...) {
      if (tau == 0.5) stop("Error info =  10 in stepy2: singular design")
      original(x, y, tau = tau, ...)
    },
    .package = "quantreg")
  fit <- fit_quantreg_lasso(d$x, d$y, taus = c(0.1, 0.5), lambda = 0.1)
  expect_equal(fit$solvers, c(tau0.1 = "interior point", tau0.5 = "simplex fallback"))
  expect_match(fit$fits[[2]]$fallback_reason, "singular design")
  # A fallback fit has the fields of an rq.fit.lasso result, then the solver record.
  normal <- fit$fits[[1]]; fallback <- fit$fits[[2]]
  expect_identical(names(fallback), c(names(normal), "solver", "fallback_reason"))
  for (field in names(normal)) {
    expect_identical(class(fallback[[field]]), class(normal[[field]]), info = field)
    expect_identical(dim(fallback[[field]]), dim(normal[[field]]), info = field)
    expect_identical(length(fallback[[field]]), length(normal[[field]]), info = field)
  }
  expect_identical(names(fallback$coefficients), names(normal$coefficients))
  expect_identical(fallback$lambda, normal$lambda)
  expect_true(all(is.na(fallback$it)))
  expect_equal(fallback$residuals, reference$fits[[2]]$residuals, tolerance = 1e-6)
  expect_identical(fit$coefficients[, "tau0.1"], reference$coefficients[, "tau0.1"])
  expect_equal(fit$coefficients[, "tau0.5"], reference$coefficients[, "tau0.5"], tolerance = 1e-6)
  expect_equal(predict(fit, d$x[1:5, ]), predict(reference, d$x[1:5, ]), tolerance = 1e-6)
})

test_that("other solver errors are still raised", {
  d <- simulated_lasso_data()
  local_mocked_bindings(rq.fit.lasso = function(...) stop("x and y don't match n"),
                        .package = "quantreg")
  expect_error(fit_quantreg_lasso(d$x, d$y, taus = 0.5), "don't match")
})

test_that("locations pooled on their own scales are returned with each row's scale", {
  cache <- tempfile("pooled-scale-")
  on.exit(unlink(cache, recursive = TRUE))
  set.seed(5)
  nn <- 40
  dates <- seq(as.Date("2021-01-01"), by = "day", length.out = nn)
  one <- function(geo, shift) {
    data.frame(geo_value = geo, reference_date = dates, report_date = dates + 3L,
               target_date = dates + 3L, lag = 3L, log_value_7dav = rnorm(nn, 1),
               log_value_target = rnorm(nn, 1), value_7dav_diff = runif(nn),
               value_slope_diff = runif(nn), log1p_scale = shift)
  }
  train <- rbind(one("a", 10), one("b", 1000))
  test <- train[c(1:3, nn + 1:3), ]
  result <- revision_forecast(train, test, taus = c(0.1, 0.5, 0.9), smoothed_target = FALSE,
                              params_list = "log_value_7dav", model_save_dir = cache,
                              revision_offset = FALSE)
  expect_equal(result$log1p_scale, rep(c(10, 1000), each = 3))
  expect_equal(result$predicted_tau0.5,
               pmax(result$log1p_scale * expm1(result$predicted_tau0.5_working), 0))
  truth <- pmax(result$log1p_scale * expm1(result$log_value_target), 0)
  working <- as.matrix(result[paste0("predicted_tau", c(0.1, 0.5, 0.9))])
  expect_equal(result$wis_reporting[4],
               weighted_interval_score(c(0.1, 0.5, 0.9), working[4, ] - truth[4]))
  # A single requested scale must match the data.
  expect_error(revision_forecast(train, test, taus = 0.5, smoothed_target = FALSE,
                                 params_list = "log_value_7dav", model_save_dir = cache,
                                 revision_offset = FALSE, log1p_scale = 10),
               "differs from the log1p_scale")
})

test_that("one value column is unbounded above and a two-column fraction stays in [0, 1]", {
  z <- log1p(c(-0.5, 0, 0.5, 6, 200))       # working values, a = 1
  input <- data.frame(predicted_tau0.5 = z)
  expect_equal(exponentiate_preds(input, 0.5)$predicted_tau0.5, c(0, 0, 0.5, 6, 200))
  expect_equal(exponentiate_preds(input, 0.5, upper_bound = 1)$predicted_tau0.5, c(0, 0, 0.5, 1, 1))
  # One bound per row: NA leaves that row unbounded.
  expect_equal(exponentiate_preds(input, 0.5, upper_bound = c(1, 1, NA, NA, 1))$predicted_tau0.5,
               c(0, 0, 0.5, 6, 1))
})

test_that("a percentage series is forecast and scored on its own scale end to end", {
  cache <- tempfile("pct-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  set.seed(8)
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 400)
  raw <- do.call(rbind, lapply(seq_along(dates), function(i) {
    level <- 3 + 2.5 * sin(i / 30)                 # an NSSP-like percentage, 0.5 to 5.5
    data.frame(reference_date = dates[i], lag = 0:20,
               value = level * (1 - 0.4 * exp(-(0:20) / 3)))
  }))
  prepared <- data_preprocessing(raw, "value", "reference_date", "lag", ref_lag = 14,
                                 lagged_term_list = c(1, 7), smoothed = TRUE)
  expect_gt(max(prepared$value_raw), 5)
  expect_true(all(is.na(prepared$upper_bound)))
  result <- suppressMessages(delphirf_nowcast_preprocessed(
    prepared, testing_start_date = dates[300], test_lag_groups = c("1", "5"), lag_pad = 1,
    training_days = 200, taus = c(0.1, 0.5, 0.9), smoothed_target = TRUE,
    model_save_dir = cache))
  expect_gt(nrow(result), 0)
  # Predictions, truth and WIS stay on the percentage scale: nothing is capped at 1.
  expect_gt(max(result$predicted_tau0.5), 1)
  expect_equal(result$predicted_tau0.5,
               pmax(result$log1p_scale * expm1(result$predicted_tau0.5_working), 0))
  scored <- result[!is.na(result$log_value_target_7dav), ]
  truth <- scored$log1p_scale * expm1(scored$log_value_target_7dav)
  expect_gt(max(truth), 1)
  reporting <- as.matrix(scored[paste0("predicted_tau", c(0.1, 0.5, 0.9))])
  expect_equal(scored$wis_reporting,
               vapply(seq_len(nrow(scored)), function(i) {
                 weighted_interval_score(c(0.1, 0.5, 0.9), reporting[i, ] - truth[i])
               }, numeric(1)))
})

test_that("a two-column fraction is forecast in [0, 1] and inverted on its own scale", {
  cache <- tempfile("frac-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 300)
  raw <- do.call(rbind, lapply(seq_along(dates), function(i) {
    denominator <- 1000 + 10 * (i %% 7)
    data.frame(reference_date = dates[i], lag = 0:20,
               numerator = round(denominator * 0.05 * (1 + 0.5 * sin(i / 25)) *
                                   (1 - 0.3 * exp(-(0:20) / 3))),
               denominator = round(denominator * (1 - 0.2 * exp(-(0:20) / 4))))
  }))
  prepared <- suppressWarnings(data_preprocessing(
    raw, c("numerator", "denominator"), "reference_date", "lag",
    ref_lag = 14, suffixes = c("_num", "_den"), value_type = "fraction",
    lagged_term_list = c(1, 7), smoothed = TRUE))
  expect_true(all(prepared$upper_bound == 1))
  expect_equal(prepared$value_raw,
               prepared$value_raw_num / pmax(prepared$value_raw_den, prepared$value_raw_num, 1))
  expect_equal(prepared$log_value_raw, log1p(prepared$value_raw / prepared$log1p_scale))
  result <- suppressMessages(delphirf_nowcast_preprocessed(
    prepared, testing_start_date = dates[250], test_lag_groups = c("1", "5"), lag_pad = 1,
    training_days = 150, taus = c(0.1, 0.5, 0.9), smoothed_target = TRUE,
    model_save_dir = cache))
  expect_gt(nrow(result), 0)
  predictions <- unlist(result[paste0("predicted_tau", c(0.1, 0.5, 0.9))])
  expect_true(all(predictions >= 0 & predictions <= 1))
  expect_equal(result$predicted_tau0.5,
               pmin(pmax(result$log1p_scale * expm1(result$predicted_tau0.5_working), 0), 1))
})

test_that("changing the scale a invalidates cached models", {
  cache <- tempfile("scale-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 300)
  raw <- do.call(rbind, lapply(seq_along(dates), function(i) {
    level <- 3 + 2.5 * sin(i / 30)
    data.frame(reference_date = dates[i], lag = 0:10,
               value = level * (1 - 0.4 * exp(-(0:10) / 3)))
  }))
  run <- function(a, train_models) {
    prepared <- data_preprocessing(raw, "value", "reference_date", "lag", ref_lag = 7,
                                   lagged_term_list = c(1, 7), smoothed = TRUE, log1p_scale = a)
    suppressMessages(delphirf_nowcast_preprocessed(
      prepared, testing_start_date = dates[250], test_lag_groups = "1", lag_pad = 1,
      training_days = 150, taus = 0.5, smoothed_target = TRUE, log1p_scale = a,
      model_save_dir = cache, train_models = train_models))
  }
  first <- run(1, TRUE)
  model_files <- list.files(cache, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
  n_files <- length(model_files)
  expect_gt(n_files, 0)
  expect_identical(attr(readRDS(model_files[[1]]), "fit_contract")$log1p_scale, 1)
  # Same scale: the cached model is found and loaded, no warning.
  expect_no_warning(again <- run(1, FALSE))
  expect_equal(again$predicted_tau0.5, first$predicted_tau0.5)
  expect_equal(length(list.files(cache, recursive = TRUE)), n_files)
  # Another scale changes the transformed predictors and response, so the
  # model's fitting contract differs: no cached model matches and it is refit.
  expect_warning(other <- run(10, FALSE), "does not exist; training new model")
  expect_gt(length(list.files(cache, recursive = TRUE)), n_files)
  expect_equal(other$predicted_tau0.5, run(10, TRUE)$predicted_tau0.5)
})

test_that("forecast-only rows must use a scale represented in model training", {
  train <- single_lag_train(20, seed = 17)
  test <- train[1:2, ]
  train$log1p_scale <- 1
  test$log1p_scale <- 2
  expect_error(
    revision_forecast(train, test, taus = 0.5, smoothed_target = FALSE,
                      params_list = "log_value_7dav", revision_offset = FALSE),
    "test data's log1p_scale"
  )
})

test_that("forecast-only rows must use the training upper bound", {
  train <- single_lag_train(20, seed = 18)
  test <- train[1:2, ]
  train$upper_bound <- 100
  test$upper_bound <- 1
  expect_error(
    revision_forecast(train, test, taus = 0.5, smoothed_target = FALSE,
                      params_list = "log_value_7dav", revision_offset = FALSE),
    "test data's upper_bound"
  )
  test$upper_bound <- 100
  expect_silent(check_forecast_upper_bounds(train, test))
})

test_that("a location is checked against its own upper bound; a new location may differ", {
  train <- data.frame(geo_value = rep(c("a", "b"), each = 3),
                      upper_bound = rep(c(1, 100), each = 3))
  expect_silent(check_forecast_upper_bounds(
    train, data.frame(geo_value = "c", upper_bound = 5)))
  expect_silent(check_forecast_upper_bounds(
    train, data.frame(geo_value = "b", upper_bound = 100)))
  expect_error(check_forecast_upper_bounds(
    train, data.frame(geo_value = "a", upper_bound = 100)),
    "test data's upper_bound")
  train$upper_bound <- NA_real_
  expect_silent(check_forecast_upper_bounds(
    train, data.frame(geo_value = "a", upper_bound = NA_real_)))
})

test_that("a location is checked against its own training scale; a new location may have any", {
  train <- data.frame(geo_value = rep(c("a", "b"), each = 3), log1p_scale = rep(c(10, 250), each = 3))
  # A pooled fit may serve a location with no training rows, on its own scale.
  expect_silent(check_forecast_log1p_scales(NULL, train, data.frame(geo_value = "c", log1p_scale = 40)))
  expect_silent(check_forecast_log1p_scales(NULL, train, data.frame(geo_value = "b", log1p_scale = 250)))
  # A trained location on another scale, even one used by another location, is refused.
  expect_error(check_forecast_log1p_scales(NULL, train, data.frame(geo_value = "a", log1p_scale = 250)),
               "test data's log1p_scale")
  # One fixed scale, or no rows, needs no check.
  expect_silent(check_forecast_log1p_scales(5, train, data.frame(geo_value = "a", log1p_scale = 5)))
  expect_silent(check_forecast_log1p_scales(NULL, train[0, ], data.frame(geo_value = "a", log1p_scale = 1)))
})

test_that("a given upper_bound caps the forecasts of a percentage series", {
  cache <- tempfile("bound-cache-")
  on.exit(unlink(cache, recursive = TRUE))
  set.seed(8)
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 400)
  raw <- do.call(rbind, lapply(seq_along(dates), function(i) {
    level <- 3 + 2.5 * sin(i / 30)                 # 0.5 to 5.5
    data.frame(reference_date = dates[i], lag = 0:20,
               value = level * (1 - 0.4 * exp(-(0:20) / 3)))
  }))
  run <- function(bound) {
    prepared <- data_preprocessing(raw, "value", "reference_date", "lag", ref_lag = 14,
                                   lagged_term_list = c(1, 7), smoothed = TRUE,
                                   upper_bound = bound)
    suppressMessages(delphirf_nowcast_preprocessed(
      prepared, testing_start_date = dates[300], test_lag_groups = c("1", "5"), lag_pad = 1,
      training_days = 200, taus = c(0.1, 0.5, 0.9), smoothed_target = TRUE,
      model_save_dir = cache))
  }
  free <- run(NULL)
  # Values above the bound are capped before the log1p transformation...
  expect_warning(capped <- run(4), "capped before target and feature construction")
  quantiles <- paste0("predicted_tau", c(0.1, 0.5, 0.9))
  expect_gt(max(as.matrix(free[quantiles])), 4)
  # ... and every predicted quantile after the inverse.
  expect_true(all(as.matrix(capped[quantiles]) <= 4))
  expect_true(any(as.matrix(capped[quantiles]) == 4))
  for (q in quantiles) {
    expect_equal(capped[[q]], pmin(capped$log1p_scale * expm1(capped[[paste0(q, "_working")]]), 4))
  }
  expect_true(all(capped$upper_bound == 4))
  model_files <- list.files(cache, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
  expect_true(length(model_files) > 0)
  expect_true(any(vapply(model_files, function(path) {
    identical(attr(readRDS(path), "fit_contract")$upper_bound, 4)
  }, logical(1))))
})
