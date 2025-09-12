#' Metropolis sampler (1D)
#'
#' Runs a simple random-walk Metropolis sampler in one dimension.
#'
#' @param target_pdf Target density f(x); can be unnormalized but must be nonnegative.
#' @param proposal Function q(x) that returns a single proposed point given current x.
#' @param start Numeric starting point.
#' @param n_steps Integer number of steps to run.
#' @return Numeric vector of length n_steps containing the Markov chain.
#' @examples
#' set.seed(1)
#' p <- 0.4; mu <- c(-1,2); s <- c(0.5, 2)
#' f <- function(x) p*dnorm(x, mu[1], s[1]) + (1-p)*dnorm(x, mu[2], s[2])
#' prop <- function(x) rnorm(1, x, 0.6)
#' x0 <- runif(1, min(mu), max(mu))
#' chain <- metropolis_1d(f, prop, x0, 2000)
#' mean(chain)
#' @export
metropolis_1d <- function(target_pdf, proposal, start, n_steps) {
  samples <- numeric(n_steps)
  samples[1] <- start
  for (i in 2:n_steps) {
    x_curr <- samples[i - 1L]
    x_prop <- proposal(x_curr)
    f_curr <- target_pdf(x_curr)
    f_prop <- target_pdf(x_prop)
    if (!is.finite(f_curr) || f_curr < 0) f_curr <- 0
    if (!is.finite(f_prop) || f_prop < 0) f_prop <- 0
    r <- if (f_curr == 0 && f_prop > 0) 1 else if (f_curr == 0) 0 else f_prop / f_curr
    alpha <- min(1, r)
    samples[i] <- if (stats::runif(1) < alpha) x_prop else x_curr
  }
  samples
}
