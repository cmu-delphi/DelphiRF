# DelphiRF 0.0.0.9001

## Working scale

* Every value is modelled on the working scale `z = log1p(x / a)` and returned
  as `a * expm1(z)`. The new `log1p_scale` argument of `data_preprocessing()`,
  `delphirf_nowcast()`, `delphirf_backtest()` and the forecasting functions
  sets `a`. By default (`log1p_scale = NULL`) `a` is adaptive: for each location
  and forecast origin, the median positive value of the releases reported by
  the origin (`adaptive_log1p_scale()`, `log1p_scale_at_origin()`). Later releases
  never affect it, and rescaling the input (for example a proportion against a
  percentage) rescales the forecasts in the same way. Prepared data and
  forecasts record `a` in a `log1p_scale` column.
* `value_type` decides how values are modelled. `"count"` uses the first value
  column. `"fraction"` uses one supplied ratio/percentage column directly, or
  the first two columns as numerator and denominator, combined as
  `x = num / max(denom, num, 1)` after each component's seven-day averages,
  lags and targets are built. Extra columns are ignored with a warning.
* Negative raw values are changed to `NA` and follow the ordinary missing-value
  and genuine-event handling.
* Predictions on the reporting scale are never negative. For two value columns
  they are also at most 1. Prepared data records this in an `upper_bound`
  column (1 or `NA`). Revisions themselves may still be negative.
* `exponentiate_preds()` takes `log1p_scale` and `upper_bound`.
* `data_preprocessing()`, `delphirf_nowcast()` and `delphirf_backtest()` take
  `upper_bound`. The default `NULL` keeps the bound above (1 for two value
  columns, none for one). A positive number sets the bound of every row, for
  example `upper_bound = 100` for a percentage such as NSSP, and `NA` sets none.
  For one value column, reported values above the bound are capped before
  target and feature construction (with a warning giving how many). For two
  value columns, the bound applies after numerator and denominator are combined
  into fractions. The bound is recorded in saved-model contracts and checked
  for forecast-only data; every predicted quantile is capped after the inverse
  transformation.

## Breaking changes

* With two value columns, `a = 1` does not reproduce the earlier
  `log(num + 1) - log(denom + 1)` features: the fraction is now built first and
  then transformed. The earlier transformation is not available. With one value
  column, `a = 1` reproduces the earlier `log(x + 1)` features. The only
  difference in the results is that negative predictions are now set to 0.
* Two value columns with `value_type = "count"` continue to use only the first
  column, with a warning that the remaining columns are ignored.
* The `working_scale` argument is removed.
* `FEATURE_SCHEMA_VERSION` is now 3, so models cached by earlier versions are
  refit instead of loaded. A model's cache key includes a fingerprint of its
  transformed training data, so a change in `a` also gives a new key and a
  refit.
