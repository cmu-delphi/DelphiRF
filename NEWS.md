# DelphiRF (development version)

## Working scale

* Every value is modelled on the working scale `z = log1p(x / a)` and returned
  as `a * expm1(z)`. The new `log_shift` argument of `data_preprocessing()`,
  `delphirf_nowcast()`, `delphirf_backtest()` and the forecasting functions
  sets `a`. By default (`log_shift = NULL`) `a` is adaptive: for each location
  and forecast origin, the median positive value of the releases reported by
  the origin (`adaptive_log_shift()`, `log_shift_at_origin()`). Later releases
  never affect it, and rescaling the input (for example a proportion against a
  percentage) rescales the forecasts in the same way. Prepared data and
  forecasts record `a` in a `log_shift` column.
* The input structure, not `value_type`, decides how values are modelled:
  * One value column is used as given, whether it is a count, a proportion or a
    percentage. Nothing is detected, rescaled or clamped.
  * Two value columns are a numerator and a denominator (non-negative counts),
    combined as `x = num / max(denom, num, 1)` after each component's seven-day
    averages, lags and targets are built.
* Predictions on the reporting scale are never negative. For two value columns
  they are also at most 1. Prepared data records this in an `upper_bound`
  column (1 or `NA`). Revisions themselves may still be negative.
* `exponentiate_preds()` takes `log_shift` and `upper_bound`. A bound on
  one-column data can be set there or in the `upper_bound` column.

## Breaking changes

* With two value columns, `a = 1` does not reproduce the earlier
  `log(num + 1) - log(denom + 1)` features: the fraction is now built first and
  then transformed. The earlier transformation is not available. With one value
  column, `a = 1` reproduces the earlier `log(x + 1)` features. The only
  difference in the results is that negative predictions are now set to 0.
* Two value columns with `value_type = "count"` used to keep only the first
  column. They are now modelled as the numerator and the denominator of a
  ratio, with a warning that names both columns.
* `value_type` no longer changes the transformation, the model fit or the
  prediction bounds. It remains an argument and still names the model-cache
  folders.
* The `working_scale` argument is removed.
* `FEATURE_SCHEMA_VERSION` is now 3, so models cached by earlier versions are
  refit instead of loaded. A model's cache key includes a fingerprint of its
  transformed training data, so a change in `a` also gives a new key and a
  refit.
