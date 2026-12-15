#' @param log1p_scale Positive scale `a` of the working-scale transformation
#'   `z = log1p(x / a)` (default `1`, giving `log1p(x)`). `x` is the single
#'   value column as given (a count, proportion or percentage alike), or
#'   `numerator / max(denominator, numerator, 1)` for numerator and denominator
#'   columns. Predictions are returned as `a * expm1(z)`, never negative and,
#'   for a two-column fraction, at most 1.
