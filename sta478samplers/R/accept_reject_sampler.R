#' Accept-Reject sampler on a closed domain
#'
#' Generates samples from a target PDF supported on [a, b] using a box envelope.
#'
#' @param pdf Target density function f(x) defined on [a,b]. Does not need to be normalized.
#' @param domain Numeric length-2 vector c(a, b) with a < b.
#' @param n Integer number of samples desired.
#' @param M Optional known bound such that f(x) <= M on [a,b]. If NULL, it is
#'   estimated by maximizing f over [a,b] and padded by `pad`.
#' @param pad Safety padding multiplier (default 0.05 adds +5%).
#' @param batch Integer batch size for proposals (speed tweak).
#' @return Numeric vector of length n.
#' @examples
#' set.seed(1)
#' f <- function(x) dbeta(x, 2, 5)
#' x <- accept_reject_sampler(f, c(0,1), 5000)
#' mean(x)
#' @export
accept_reject_sampler <- function(pdf, domain, n, M = NULL, pad = 0.05, batch = 1000) {
  stopifnot(length(domain) == 2L, is.finite(domain[1]), is.finite(domain[2]), domain[1] < domain[2])
  a <- domain[1]; b <- domain[2]
  if (is.null(M)) {
    M <- stats::optimize(pdf, interval = c(a, b), maximum = TRUE)$objective
    M <- (1 + pad) * M
  }
  out <- numeric(n)
  k <- 0L
  batch <- max(1000L, as.integer(batch))
  while (k < n) {
    x <- stats::runif(batch, a, b)
    y <- stats::runif(batch, 0, M)
    keep <- y <= pdf(x)
    kept <- x[keep]
    n_take <- min(length(kept), n - k)
    if (n_take > 0L) {
      out[(k + 1L):(k + n_take)] <- kept[seq_len(n_take)]
      k <- k + n_take
    }
  }
  out
}
