#' @param log1p_scale Scale `a` of the working-scale transformation
#'   `z = log1p(x / a)` the data were transformed with; predictions are
#'   returned as `a * expm1(z)`, never negative and at most each test row's
#'   `upper_bound` where it is set (`1` for a two-column fraction). `NULL` (default) uses each test row's own
#'   `log1p_scale` column, which [data_preprocessing()] and
#'   [log1p_scale_at_origin()] write, so locations on different scales can be
#'   pooled in one fit; rows without it use `1`. A number that differs from
#'   that column is an error. The result's `log1p_scale` column gives each row's
#'   scale. The data, like their observation weights, should be transformed
#'   at the forecast origin: [delphirf_nowcast_preprocessed()] does this.
