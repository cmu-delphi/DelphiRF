library(testthat)

# make_multifit_fixture(), run_multifit_fixture() and MULTIFIT_SETTINGS: helper-multifit.R.

test_that("revision_forecast_multi matches separate revision_forecast calls", {
  fixture <- make_multifit_fixture(c(0.25, 0.5, 0.75))
  single_cache <- tempfile("single-equivalence-")
  on.exit(unlink(single_cache, recursive = TRUE), add = TRUE)
  for (setting in names(MULTIFIT_SETTINGS)) {
    options <- MULTIFIT_SETTINGS[[setting]]
    expected <- lapply(fixture$specs, function(spec) {
      do.call(revision_forecast, c(list(
        train_data = fixture$train[spec$train_rows, , drop = FALSE],
        test_data = fixture$test[spec$test_rows, , drop = FALSE],
        params_list = spec$params_list, geo = spec$geo,
        test_lag_group = spec$test_lag_group, model_save_dir = single_cache
      ), fixture$args, options))
    })
    actual <- do.call(run_multifit_fixture, c(list(fixture, save_models = "none"), options))
    expect_identical(actual, expected, label = setting)
  }
})

test_that("revision_forecast_multi returns errors in their spec positions", {
  # A failed spec does not discard the other specs' forecasts: callers (such as
  # AutoDelphiRF) record that fit as failed and keep the rest.
  fixture <- make_multifit_fixture()
  fixture$specs[[2L]]$train_rows <- fixture$specs[[2L]]$train_rows[1:5]

  actual <- run_multifit_fixture(fixture, save_models = "none")

  expect_s3_class(actual[[1L]], "tbl_df")
  expect_s3_class(actual[[2L]], "error")
  expect_match(conditionMessage(actual[[2L]]), "Not enough data to train")
})

test_that("multi-fit compatibility checks use each spec's training locations", {
  fixture <- make_multifit_fixture()
  fixture$train$geo_value <- fixture$train$spec_id
  fixture$test$geo_value <- fixture$test$spec_id
  fixture$train$upper_bound <- ifelse(fixture$train$spec_id == "a", 1, 100)
  fixture$test$upper_bound <- 5
  fixture$train$log1p_scale <- ifelse(fixture$train$spec_id == "a", 1, 100)
  fixture$test$log1p_scale <- 5
  fixture$args$log1p_scale <- NULL

  # Globally, location b has training rows with bound and scale 100. For this
  # spec, however, only location a is trained and b is a valid new pooled
  # location with its own bound and scale.
  spec <- fixture$specs[[1L]]
  spec$test_rows <- which(fixture$test$spec_id == "b")
  fixture$specs <- list(spec)

  result <- run_multifit_fixture(fixture, save_models = "none")
  expect_length(result, 1L)
  expect_s3_class(result[[1L]], "tbl_df")
  expect_true(nrow(result[[1L]]) > 0)
  expect_true(all(result[[1L]]$upper_bound == 5))
  expect_true(all(result[[1L]]$log1p_scale == 5))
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
    model_save_dir = tempfile("multi-empty-"),
    revision_offset = FALSE
  ))

  expect_length(actual, 1L)
  expect_identical(actual[[1L]], expected)
})

test_that("parallel and sequential multi-fit execution are identical", {
  skip_on_os("windows")
  fixture <- make_multifit_fixture(c(0.25, 0.5, 0.75))
  for (setting in names(MULTIFIT_SETTINGS)) {
    run <- function(cores) do.call(run_multifit_fixture, c(list(
      fixture, save_models = "none", n_cores = cores), MULTIFIT_SETTINGS[[setting]]))
    expect_identical(run(2L), run(1L), label = setting)
  }
})

test_that("all multi-fit model-saving modes honor their contracts", {
  fixture <- make_multifit_fixture()
  for (setting in names(MULTIFIT_SETTINGS)) {
    options <- MULTIFIT_SETTINGS[[setting]]
    run <- function(...) do.call(run_multifit_fixture, c(list(fixture, ...), options))
    per_fit_cache <- tempfile("multi-per-fit-")
    bundle_cache <- tempfile("multi-bundle-")
    no_save_cache <- tempfile("multi-no-save-")
    on.exit(unlink(c(per_fit_cache, bundle_cache, no_save_cache), recursive = TRUE),
            add = TRUE)

    per_fit <- run(save_models = "per_fit", model_save_dir = per_fit_cache)
    model_files <- list.files(per_fit_cache, pattern = "[.]rds$", recursive = TRUE)
    expect_length(model_files, 2L)
    cached <- suppressMessages(run(save_models = "per_fit", model_save_dir = per_fit_cache,
                                   train_models = FALSE))
    expect_identical(cached, per_fit, label = setting)

    bundled <- run(save_models = "bundle", model_save_dir = bundle_cache,
                   bundle_name = "combined.rds")
    bundle <- readRDS(file.path(bundle_cache, "combined.rds"))
    expect_length(bundle, 2L)
    expect_true(all(vapply(bundle, function(x) !is.null(x$model), logical(1))))
    expect_identical(bundled, per_fit, label = setting)

    unsaved <- run(save_models = "none", model_save_dir = no_save_cache)
    expect_false(dir.exists(no_save_cache))
    expect_identical(unsaved, per_fit, label = setting)
  }
  expect_error(
    run_multifit_fixture(fixture, save_models = "none", train_models = FALSE),
    "needs save_models"
  )
})
