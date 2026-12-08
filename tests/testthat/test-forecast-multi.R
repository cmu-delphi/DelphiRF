library(testthat)

make_multifit_fixture <- function(taus = 0.5) {
  n_per_spec <- 14L
  spec_id <- rep(c("a", "b"), each = n_per_spec)
  day <- rep(seq_len(n_per_spec) - 1L, 2L)
  lag <- rep(c(1, 2), each = n_per_spec)
  predictor <- rep(seq(0.2, 1.5, length.out = n_per_spec), 2L) +
    rep(c(0, 0.25), each = n_per_spec)
  report_date <- as.Date("2023-01-02") + day
  train <- data.frame(
    spec_id = spec_id,
    reference_date = report_date - lag,
    lag = lag,
    report_date = report_date,
    target_date = report_date,
    predictor = predictor,
    value_slope_diff = abs(predictor - mean(predictor)),
    value_7dav_diff = abs(predictor - stats::median(predictor)),
    log_value_target = 0.2 + 0.4 * predictor
  )
  test <- data.frame(
    spec_id = rep(c("a", "b"), each = 2L),
    reference_date = as.Date("2023-01-20") + 0:3,
    lag = rep(c(1, 2), each = 2L),
    report_date = as.Date("2023-01-21") + 0:3,
    predictor = c(0.4, 1.1, 0.7, 1.4),
    log_value_target = 0.2 + 0.4 * c(0.4, 1.1, 0.7, 1.4)
  )
  specs <- lapply(c("a", "b"), function(id) list(
    train_rows = which(train$spec_id == id),
    test_rows = which(test$spec_id == id),
    params_list = "predictor",
    geo = id,
    test_lag_group = as.character(unique(train$lag[train$spec_id == id]))
  ))
  list(
    train = train,
    test = test,
    specs = specs,
    args = list(
      taus = taus,
      smoothed_target = FALSE,
      working_scale = "log_value",
      training_end_date = as.Date("2023-01-31"),
      training_days = 30,
      lambda = 0.1,
      gamma = 0.2,
      # The fixture has no provisional-value column.
      revision_offset = FALSE
    )
  )
}

run_multifit_fixture <- function(fixture, ...) {
  do.call(
    revision_forecast_multi,
    c(list(
      train_data = fixture$train,
      test_data = fixture$test,
      specs = fixture$specs
    ), fixture$args, list(...))
  )
}

test_that("revision_forecast_multi matches separate revision_forecast calls", {
  fixture <- make_multifit_fixture(c(0.25, 0.5, 0.75))
  single_cache <- tempfile("single-equivalence-")
  on.exit(unlink(single_cache, recursive = TRUE), add = TRUE)

  expected <- lapply(fixture$specs, function(spec) {
    do.call(
      revision_forecast,
      c(list(
        train_data = fixture$train[spec$train_rows, , drop = FALSE],
        test_data = fixture$test[spec$test_rows, , drop = FALSE],
        params_list = spec$params_list,
        geo = spec$geo,
        test_lag_group = spec$test_lag_group,
        model_save_dir = single_cache
      ), fixture$args)
    )
  })
  actual <- run_multifit_fixture(fixture, save_models = "none")

  expect_identical(actual, expected)
})

test_that("revision_forecast_multi returns errors in their spec positions", {
  fixture <- make_multifit_fixture()
  fixture$specs[[2L]]$train_rows <- fixture$specs[[2L]]$train_rows[1:5]

  actual <- run_multifit_fixture(fixture, save_models = "none")

  expect_s3_class(actual[[1L]], "tbl_df")
  expect_s3_class(actual[[2L]], "error")
  expect_match(conditionMessage(actual[[2L]]), "Not enough data to train")
})

test_that("revision_forecast_multi returns an empty tibble when training rows are incomplete", {
  n <- 12L
  train <- data.frame(
    reference_date = as.Date("2023-01-01") + seq_len(n) - 1L,
    lag = 1,
    report_date = as.Date("2023-01-02") + seq_len(n) - 1L,
    target_date = as.Date("2023-01-02") + seq_len(n) - 1L,
    predictor = NA_real_,
    value_slope_diff = 0,
    value_7dav_diff = 0,
    log_value_target = 1
  )
  test <- train[1L, , drop = FALSE]

  expected <- suppressWarnings(revision_forecast(
    train,
    test,
    taus = 0.5,
    smoothed_target = FALSE,
    params_list = "predictor",
    working_scale = "log_value",
    model_save_dir = tempfile("single-empty-"),
    revision_offset = FALSE
  ))
  actual <- suppressWarnings(revision_forecast_multi(
    train,
    test,
    specs = list(list(
      train_rows = seq_len(n),
      test_rows = 1L,
      params_list = "predictor"
    )),
    taus = 0.5,
    smoothed_target = FALSE,
    working_scale = "log_value",
    model_save_dir = tempfile("multi-empty-"),
    revision_offset = FALSE
  ))

  expect_length(actual, 1L)
  expect_identical(actual[[1L]], expected)
})

test_that("parallel and sequential multi-fit execution are identical", {
  skip_on_os("windows")
  fixture <- make_multifit_fixture(c(0.25, 0.5, 0.75))

  sequential <- run_multifit_fixture(
    fixture, save_models = "none", n_cores = 1L)
  parallel <- run_multifit_fixture(
    fixture, save_models = "none", n_cores = 2L)

  expect_identical(parallel, sequential)
})

test_that("all multi-fit model-saving modes honor their contracts", {
  fixture <- make_multifit_fixture()
  per_fit_cache <- tempfile("multi-per-fit-")
  bundle_cache <- tempfile("multi-bundle-")
  no_save_cache <- tempfile("multi-no-save-")
  on.exit(unlink(c(per_fit_cache, bundle_cache, no_save_cache), recursive = TRUE),
          add = TRUE)

  per_fit <- run_multifit_fixture(
    fixture, save_models = "per_fit", model_save_dir = per_fit_cache)
  model_files <- list.files(per_fit_cache, pattern = "[.]rds$", recursive = TRUE,
                            full.names = TRUE)
  expect_length(model_files, 2L)
  cached <- suppressMessages(run_multifit_fixture(
    fixture, save_models = "per_fit", model_save_dir = per_fit_cache,
    train_models = FALSE))
  expect_identical(cached, per_fit)

  bundled <- run_multifit_fixture(
    fixture, save_models = "bundle", model_save_dir = bundle_cache,
    bundle_name = "combined.rds")
  bundle_path <- file.path(bundle_cache, "combined.rds")
  expect_true(file.exists(bundle_path))
  bundle <- readRDS(bundle_path)
  expect_length(bundle, 2L)
  expect_true(all(vapply(bundle, function(x) !is.null(x$model), logical(1))))
  expect_identical(bundled, per_fit)

  unsaved <- run_multifit_fixture(
    fixture, save_models = "none", model_save_dir = no_save_cache)
  expect_false(dir.exists(no_save_cache))
  expect_identical(unsaved, per_fit)
  expect_error(
    run_multifit_fixture(
      fixture, save_models = "none", model_save_dir = no_save_cache,
      train_models = FALSE),
    "needs save_models"
  )
})
