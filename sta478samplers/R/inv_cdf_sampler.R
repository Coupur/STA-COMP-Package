#' Inverse-CDF sampler
#'
#' Draws n samples by applying an inverse CDF to Uniform(0,1) variates.
#'
#' @param inv_cdf Function mapping p in (0,1) to the quantile F^{-1}(p).
#' @param n Integer number of samples.
#' @return Numeric vector of length n.
#' @examples
#' set.seed(1)
#' inv_exp <- function(p) qexp(p, rate = 2)
#' x <- inv_cdf_sampler(inv_exp, 1e4)
#' mean(x); var(x)
#' @export
inv_cdf_sampler <- function(inv_cdf, n) {
  u <- stats::runif(n)
  inv_cdf(u)
}
