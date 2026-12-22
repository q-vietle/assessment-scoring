#' Compare pass rates by round under the two blank rules
#'
#' Scores the same validated responses under the `"zero"` and `"prorate"`
#' rules and puts the pass rates side by side for each round. The
#' specification must have a pass mark.
#'
#' @details
#' Pass rates use scored records as the denominator. Records below the
#' `min_valid` threshold are counted in `n_not_scored` and are in neither
#' pass rate. The set of scored records is the same under both rules.
#'
#' A record that passes under `"zero"` also passes under `"prorate"`, so
#' `n_changed` counts records that fail under `"zero"` and pass under
#' `"prorate"`.
#'
#' @param x A data frame of responses, or the result of
#'   [validate_responses()].
#' @param spec A specification from [scoring_spec()]. Not needed when `x` is
#'   already validated.
#' @param ... Column names passed on to [validate_responses()] when `x` is a
#'   data frame.
#'
#' @return A data frame with one row per round and columns `round`,
#'   `n_records`, `n_scored`, `n_not_scored`, `n_pass_zero`,
#'   `n_pass_prorate`, `pass_pct_zero`, `pass_pct_prorate` (percentages of
#'   scored records), `diff_pct_points` (prorate minus zero) and `n_changed`.
#' @seealso [score_responses()]
#' @export
#' @examples
#' compare_blank_rules(example_responses(), example_spec())
compare_blank_rules <- function(x, spec = NULL, ...) {
  v <- as_validated(x, spec, ...)
  if (is.null(v$spec$pass_mark)) {
    stop_input("The specification has no `pass_mark`, so there is no pass rate to compare.")
  }
  zero <- score_responses(v, blank_rule = "zero")
  prorate <- score_responses(v, blank_rule = "prorate")
  rounds <- sort_unique(zero$round)
  group <- match(zero$round, rounds)
  count <- function(flag) tabulate(group[flag], nbins = length(rounds))

  n_records <- tabulate(group, nbins = length(rounds))
  n_scored <- count(zero$scored)
  n_pass_zero <- count(zero$pass %in% TRUE)
  n_pass_prorate <- count(prorate$pass %in% TRUE)
  pct <- function(k) ifelse(n_scored > 0L, 100 * k / n_scored, NA_real_)

  data.frame(
    round = rounds,
    n_records = n_records,
    n_scored = n_scored,
    n_not_scored = n_records - n_scored,
    n_pass_zero = n_pass_zero,
    n_pass_prorate = n_pass_prorate,
    pass_pct_zero = pct(n_pass_zero),
    pass_pct_prorate = pct(n_pass_prorate),
    diff_pct_points = pct(n_pass_prorate) - pct(n_pass_zero),
    n_changed = count((zero$pass %in% TRUE) != (prorate$pass %in% TRUE)),
    stringsAsFactors = FALSE
  )
}
