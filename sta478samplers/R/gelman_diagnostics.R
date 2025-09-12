#' Gelman diagnostics for multiple chains
#'
#' Computes within-chain variance W, between-chain variance B, pooled variance
#' estimate sigma2_hat, Gelman R-hat, and an effective sample size proxy.
#'
#' @param chains Either a matrix with each column a chain, or a list of equal-length numeric vectors.
#' @param burn_in Optional number of initial iterations to discard.
#' @return A one-row data.frame with W, B, sigma2_hat, R_hat, n_eff.
#' @examples
#' set.seed(1)
#' f <- function(x) dnorm(x)
#' prop <- function(x) rnorm(1, x, 0.8)
#' x0 <- 0
#' c1 <- metropolis_1d(f, prop, x0, 2000)
#' c2 <- metropolis_1d(f, prop, x0+1, 2000)
#' gelman_diagnostics(cbind(c1, c2))
#' @export
gelman_diagnostics <- function(chains, burn_in = 0) {
  if (is.list(chains)) {
    stopifnot(length(chains) >= 2)
    len <- unique(vapply(chains, length, integer(1)))
    stopifnot(length(len) == 1, len > 1)
    mat <- do.call(cbind, chains)
  } else {
    mat <- as.matrix(chains)
  }
  if (burn_in > 0) {
    stopifnot(burn_in < nrow(mat))
    mat <- mat[-seq_len(burn_in), , drop = FALSE]
  }
  n <- nrow(mat)
  m <- ncol(mat)
  stopifnot(m >= 2, n >= 2)
  W <- mean(apply(mat, 2, stats::var))
  chain_means <- colMeans(mat)
  grand_mean  <- mean(mat)
  B <- (n / (m - 1)) * sum((chain_means - grand_mean)^2)
  sigma2_hat <- ((n - 1) / n) * W + (1 / n) * B
  R_hat <- sqrt(sigma2_hat / W)
  n_eff <- (m * n * sigma2_hat) / B
  data.frame(W = W, B = B, sigma2_hat = sigma2_hat, R_hat = R_hat, n_eff = n_eff)
}
