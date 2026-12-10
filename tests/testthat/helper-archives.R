# Synthetic revision archives shared by the tests (testthat sources helper-*.R
# before the test files).

# A complete archive: every reference date reported at lags 0..max_lag (in
# weeks for weekly data), values converging to a seasonal level as lag grows.
make_archive <- function(weekly = FALSE, n_reference = 120, max_lag = 20, seed = 11) {
  set.seed(seed)
  step <- if (weekly) 7 else 1
  references <- as.Date("2023-01-07") + step * (0:(n_reference - 1))
  lags <- step * (0:max_lag)
  archive <- expand.grid(ref = references, lag = lags)
  level <- 200 + 50 * sin(seq_along(references) / 9)
  completeness <- 1 - 0.5 * exp(-archive$lag / (4 * step))
  archive$value <- round(level[match(archive$ref, references)] * completeness +
                           stats::rnorm(nrow(archive), sd = 3))
  archive[order(archive$ref, archive$lag), ]
}

prepare <- function(archive, ref_lag, weekly = FALSE) {
  data_preprocessing(archive, "value", "ref", "lag", ref_lag,
                     temporal_resol = if (weekly) "weekly" else "daily",
                     smoothed = weekly)
}
