#' @param extras_penalty Penalty on the "extra" predictors: the revision
#'   features `log_delta_value_7dav_lag*` and the week-of-month indicators
#'   `W*_issue`. `"fixed"` (default, the previous behaviour) gives them the
#'   same `lambda` as every other predictor. `"pivotal"` gives each extra
#'   column its own penalty per quantile level, set by the noise level of the
#'   quantile score (Belloni and Chernozhukov 2011, \doi{10.1214/10-AOS827};
#'   see [fit_quantreg_lasso()]), so an extra feature stays in the model only
#'   when its effect exceeds what noise alone would produce. The other
#'   predictors keep `lambda`. Only for the `"quantreg"` backend.
#' @param extras_c Positive multiplier of the pivotal penalty (default 1.1);
#'   used only with `extras_penalty = "pivotal"`.
#' @param extras_clip `NULL` (default, the previous behaviour) leaves forecast
#'   rows unchanged. Two probabilities, such as `c(0.005, 0.995)`, clip each
#'   `log_delta_value_7dav_lag*` value of the forecast rows to that column's
#'   quantiles over the model's training rows. The bounds are stored with the
#'   model, so a cached model clips the same way when it is reused.
