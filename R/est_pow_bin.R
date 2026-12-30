#' est_pow_bin
#'
#' @param   n     number of observations
#' @param   p     probability of success
#' @param   alpha default significance level (0.05)
#' @param   nsim  number of simulations (20)
#'
#' @return        a power estimate
#'
#' @importFrom stats prop.test rbinom
#'
#' @export
est_pow_bin <- function(n, p, alpha = 0.05, nsim = 20) {
  stopifnot("`n` must be an integer larger than 0" = nsim > 0)
  one_simulation <- function() {
    outcomes <- rbinom(n, size = 1, prob = p)
    event_counts <- table(factor(outcomes, levels = c(0, 1)))
    prop.test(event_counts)$p.value < alpha
  }
  null_rejected <- replicate(nsim, one_simulation())
  power <- mean(null_rejected)
  round(power, 4)
}
