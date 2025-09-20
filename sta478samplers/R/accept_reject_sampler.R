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
accept_reject_sampler <- function(pdf, domain, n_samples) {
  
  #find the max height of the function
  M <- max(pdf(seq(domain[1], domain[2], length.out = 2001 ))) 
  M <- M *1.1
  
  out <- numeric(n_samples)
  
  i <- 0
  
  while(i < n_samples){
    
    x <- runif(1, domain[1], domain[2])
    y <- runif(1, 0, M)
    
    
    if( y <= pdf(x)){
      i <- i + 1
      out[i] <- x
    }
  }
  return(out)
}
