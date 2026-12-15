library(testthat)

# Argument order of the public functions before revision_offset and
# real_reference_dates_only were added (DelphiRF 7dff906). Callers may pass any
# of these by position, so they must keep their positions; new arguments go
# after them (before `...` in the wrappers). `log1p_scale` replaced
# `working_scale` in the same position, so a positional `working_scale` value
# fails validation instead of shifting the later arguments.
ARGUMENTS_BEFORE <- list(delphirf_nowcast = c("data", "as_of", "value_col", "refd_col",
"lag_col", "ref_lag", "geo_col", "suffixes", "lagged_term_list",
"value_type", "temporal_resol", "smoothed", "smoothed_target",
"model_save_dir", "training_days", "genuine_training", "genuine_testing",
"model_backend", "time_limit", "..."), delphirf_backtest = c("data",
"test_dates", "value_col", "refd_col", "lag_col", "ref_lag",
"geo_col", "suffixes", "lagged_term_list", "value_type", "temporal_resol",
"smoothed", "smoothed_target", "model_save_dir", "training_days",
"genuine_training", "genuine_testing", "model_backend", "time_limit",
"..."), data_preprocessing = c("df", "value_col", "refd_col",
"lag_col", "ref_lag", "suffixes", "lagged_term_list", "value_type",
"temporal_resol", "smoothed", "target_as_of_date", "revision_start_lag"
), fill_missing_updates = c("df", "value_col", "refd_col", "lag_col",
"temporal_resol", "max_report_override", "max_lag"), add_lagged_terms = c("df",
"value_col", "refd_col", "lag_col", "lagged_term_list", "temporal_resol",
"start_lag"), revision_forecast = c("train_data", "test_data",
"taus", "smoothed_target", "lagged_term_list", "params_list",
"temporal_resol", "lambda", "gamma", "lp_solver", "test_lag_group",
"geo", "value_type", "log1p_scale", "model_save_dir", "indicator",
"signal", "geo_level", "signal_suffix", "training_end_date",
"training_days", "train_models", "make_predictions", "model_backend",
"time_limit"), revision_forecast_multi = c("train_data", "test_data",
"specs", "taus", "smoothed_target", "lagged_term_list", "temporal_resol",
"lambda", "gamma", "lp_solver", "value_type", "log1p_scale",
"model_save_dir", "indicator", "signal", "geo_level", "signal_suffix",
"training_end_date", "training_days", "train_models", "make_predictions",
"model_backend", "time_limit", "save_models", "bundle_name",
"n_cores"), cv_revision_forecast = c("df", "test_lag", "taus",
"smoothed_target", "lagged_term_list", "params_list", "temporal_resol",
"lambda_candidates", "gamma_candidates", "lag_pad_candidates",
"lp_solver", "geo", "value_type", "log1p_scale", "model_save_dir",
"indicator", "signal", "geo_level", "signal_suffix", "training_end_date",
"training_days", "n_folds", "genuine_training", "genuine_testing",
"model_backend", "time_limit"), delphirf_nowcast_preprocessed = c("df",
"testing_start_date", "taus", "test_lag_groups", "smoothed_target",
"lagged_term_list", "params_list", "lambda", "gamma", "lag_pad",
"temporal_resol", "lp_solver", "geo", "value_type", "log1p_scale",
"model_save_dir", "indicator", "signal", "geo_level", "signal_suffix",
"training_end_date", "training_days", "train_models", "make_predictions",
"genuine_training", "genuine_testing", "model_backend", "time_limit"
), get_model = c("model_path", "train_data", "covariates", "response",
"taus", "lambda", "gamma", "lp_solver", "train_models", "model_backend",
"time_limit", "fit_contract"), fit_quantreg_lasso = c("x", "y", "taus",
"lambda", "case_weights", "standardize"))

test_that("earlier arguments keep their positions in every changed function", {
  for (f in names(ARGUMENTS_BEFORE)) {
    before <- ARGUMENTS_BEFORE[[f]]
    now <- names(formals(getFromNamespace(f, "DelphiRF")))
    fixed <- setdiff(before, "...")
    expect_identical(now[seq_along(fixed)], fixed, label = paste0(f, "() leading arguments"))
    if ("..." %in% before) {
      expect_identical(utils::tail(now, 1L), "...", label = paste0(f, "() keeps ... last"))
    }
    expect_true(all(before %in% now), label = paste0(f, "() keeps every argument"))
  }
})

test_that("fully positional wrapper calls bind as before", {
  # One value per argument before `...`, in the old order: each must land on the
  # argument of the same name.
  for (f in c("delphirf_nowcast", "delphirf_backtest")) {
    before <- setdiff(ARGUMENTS_BEFORE[[f]], "...")
    values <- lapply(seq_along(before), function(i) paste0("value_", i))
    call <- as.call(c(list(as.name(f)), values))
    matched <- as.list(match.call(getFromNamespace(f, "DelphiRF"), call))[-1L]
    expect_identical(names(matched), before, label = paste0(f, "() positional names"))
    expect_identical(unname(unlist(matched)), unlist(values), label = paste0(f, "() positional values"))
    expect_identical(matched$model_save_dir, paste0("value_", match("model_save_dir", before)))
  }
})

test_that("the forecasting entry points keep their documented defaults", {
  for (f in c("revision_forecast", "revision_forecast_multi", "cv_revision_forecast",
              "delphirf_nowcast_preprocessed")) {
    defaults <- formals(getFromNamespace(f, "DelphiRF"))
    expect_identical(defaults$revision_offset, TRUE, label = paste0(f, "() revision_offset"))
    expect_identical(defaults$extras_penalty, quote(c("fixed", "pivotal")),
                     label = paste0(f, "() extras_penalty"))
    expect_identical(defaults$extras_c, 1.1, label = paste0(f, "() extras_c"))
    expect_null(defaults$extras_clip, label = paste0(f, "() extras_clip"))
    expect_identical(defaults$model_backend, quote(c("quantreg", "quantgen")),
                     label = paste0(f, "() model_backend"))
  }
  for (f in c("cv_revision_forecast", "delphirf_nowcast_preprocessed")) {
    defaults <- formals(getFromNamespace(f, "DelphiRF"))
    expect_identical(defaults$genuine_training, TRUE, label = paste0(f, "() genuine_training"))
    expect_identical(defaults$genuine_testing, TRUE, label = paste0(f, "() genuine_testing"))
  }
})
