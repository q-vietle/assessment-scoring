#' Average a logistic probability over a normal random intercept
#'
#' A logistic mixed model with a random intercept gives the probability for
#' one person, given that person's random effect. This function turns it
#' into the probability averaged over all persons: it integrates
#' `plogis(eta + b)` over `b ~ Normal(0, sd^2)`.
#'
#' @details
#' The average is computed by numerical integration of
#' `plogis(eta + sd * z) * dnorm(z)` over `z` from -10 to 10 with
#' [stats::integrate()]. With `sd = 0` the result is `plogis(eta)`.
#'
#' The averaged probability is closer to 0.5 than `plogis(eta)` whenever
#' `sd > 0` and `eta` is not zero. This is why a coefficient from a
#' random-intercept logistic model is larger in size than the matching
#' coefficient from a population-averaged model such as a GEE: the two
#' describe different quantities, one for a given person and one for the
#' average over persons.
#'
#' @param eta Linear predictor on the logit scale, for a person whose random
#'   intercept is zero. May be a vector.
#' @param sd Standard deviation of the random intercept on the logit scale.
#'   A single value, or a vector as long as `eta`.
#'
#' @return A numeric vector of probabilities, as long as `eta`.
#' @export
#' @examples
#' # A person at the centre of the distribution has probability 0.88,
#' # the average over persons is lower.
#' plogis(2)
#' marginal_prob(2, sd = 2)
#'
#' # No random-effect variance: nothing to average over
#' marginal_prob(c(-1, 0, 1), sd = 0)
marginal_prob <- function(eta, sd) {
  if (!is.numeric(eta) || !is.numeric(sd)) {
    stop_input("`eta` and `sd` must be numeric.")
  }
  if (length(sd) != 1L && length(sd) != length(eta)) {
    stop_input("`sd` must have length 1 or the length of `eta`.")
  }
  if (anyNA(sd) || any(sd < 0)) {
    stop_input("`sd` must be non-negative and not missing.")
  }
  sd <- rep_len(sd, length(eta))
  one <- function(e, s) {
    if (is.na(e)) {
      return(NA_real_)
    }
    if (s == 0) {
      return(stats::plogis(e))
    }
    stats::integrate(
      function(z) stats::plogis(e + s * z) * stats::dnorm(z),
      lower = -10, upper = 10, rel.tol = 1e-10, subdivisions = 500L
    )$value
  }
  out <- mapply(one, eta, sd)
  if (length(out) == 0L) numeric(0) else unname(out)
}
