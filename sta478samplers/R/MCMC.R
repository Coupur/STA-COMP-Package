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
#' f <- function(x) p*dnorm(x, mu[2], s[2])
#' prop <- function(x) rnorm(1, x, 0.6)
#' x0 <- runif(1, min(mu), max(mu))
#' chain <- metropolis_1d(f, prop, x0, 2000)
#' mean(chain)
#' @export
MCMC <- function(PDF, propsal_function, start, n_steps){
  samples <- numeric(n_steps)
  samples[1]<- start
  step <- function(x, f, q) {
    xp <- q(x)
    alpha <- min(1, f(xp) / f(x))
    x <- ifelse(runif(1) < alpha, xp, x)
    return(x)
  }
  
  for (i in 2:n_steps){
    current <- samples[i - 1]
    samples[i] <-step( current, PDF, propsal_function)
  }
  
  return(samples)
}



