#' Score responses under a stated rule for blank items
#'
#' Produces one row per person and round with the counts of valid, blank,
#' skipped and unusable items, the points, the score as a percentage and,
#' when the specification has a pass mark, the pass or fail result. A record
#' is scored only when its number of valid items reaches `min_valid` in the
#' specification.
#'
#' @details
#' The two rules differ only in how a blank item enters the denominator:
#'
#' * `"zero"`: a blank item earns zero points and stays in the denominator.
#'   For a keyed test this is the same as counting the blank as wrong.
#' * `"prorate"`: a blank item is left out of the denominator. The score is
#'   the share of points among the valid items only.
#'
#' Under both rules, items skipped by design and items that could not be used
#' (out-of-domain code, conflicting duplicates, misplaced skip code, no
#' record) are left out of the numerator and the denominator. They are never
#' counted as wrong.
#'
#' The score is `100 * points / max_points`. The pass decision compares
#' `100 * points` with `pass_mark * max_points`, so a score that sits exactly
#' on the pass mark passes without any rounding.
#'
#' Whether a record is scored depends only on its number of valid items, so
#' it is the same under both rules. With no blank item the two rules give
#' the same score. The prorated score is never below the zero-rule score.
#'
#' @param x A data frame of responses, or the result of
#'   [validate_responses()].
#' @param spec A specification from [scoring_spec()]. Not needed when `x` is
#'   already validated.
#' @param blank_rule `"zero"` or `"prorate"`.
#' @param ... Column names passed on to [validate_responses()] when `x` is a
#'   data frame.
#'
#' @return A data frame with one row per person and round, sorted by person
#'   and round, with columns `person_id`, `round`, `n_items`, `n_valid`,
#'   `n_blank`, `n_skipped`, `n_invalid`, `n_no_record`, `points`,
#'   `max_points` (the denominator under the chosen rule), `score`,
#'   `scored`, `pass`, `reason` (`"scored"` or `"below_min_valid"`) and
#'   `blank_rule`. `score` and `pass` are `NA` when the record is not scored.
#' @seealso [compare_blank_rules()], [error_report()]
#' @export
#' @examples
#' spec <- example_spec()
#' score_responses(example_responses(), spec, blank_rule = "zero")
#' score_responses(example_responses(), spec, blank_rule = "prorate")
score_responses <- function(x, spec = NULL, blank_rule = c("zero", "prorate"), ...) {
  blank_rule <- match.arg(blank_rule)
  v <- as_validated(x, spec, ...)
  spec <- v$spec
  n_items <- length(spec$items)
  cells <- v$cells
  n_pr <- nrow(cells) / n_items

  by_record <- function(values) colSums(matrix(values, nrow = n_items))
  is_valid <- cells$status == "valid"
  is_blank <- cells$status == "blank"
  n_valid <- by_record(is_valid)
  n_blank <- by_record(is_blank)
  points <- by_record(ifelse(is_valid, cells$points, 0))
  max_valid <- by_record(ifelse(is_valid, cells$max_points, 0))
  max_blank <- by_record(ifelse(is_blank, cells$max_points, 0))
  max_points <- if (blank_rule == "zero") max_valid + max_blank else max_valid

  scored <- n_valid >= spec$min_valid
  score <- rep(NA_real_, n_pr)
  score[scored] <- 100 * points[scored] / max_points[scored]
  pass <- rep(NA, n_pr)
  if (!is.null(spec$pass_mark)) {
    pass[scored] <- 100 * points[scored] >= spec$pass_mark * max_points[scored]
  }

  first <- seq.int(1L, by = n_items, length.out = n_pr)
  data.frame(
    person_id = cells$person_id[first],
    round = cells$round[first],
    n_items = rep(n_items, n_pr),
    n_valid = as.integer(n_valid),
    n_blank = as.integer(n_blank),
    n_skipped = as.integer(by_record(cells$status == "skipped")),
    n_invalid = as.integer(by_record(cells$status == "invalid")),
    n_no_record = as.integer(by_record(cells$status == "no_record")),
    points = points,
    max_points = max_points,
    score = score,
    scored = scored,
    pass = pass,
    reason = ifelse(scored, "scored", "below_min_valid"),
    blank_rule = rep(blank_rule, n_pr),
    stringsAsFactors = FALSE
  )
}

# Accept raw responses or an already validated object.
as_validated <- function(x, spec = NULL, ...) {
  if (inherits(x, "validated_responses")) {
    if (!is.null(spec) && !identical(spec, x$spec)) {
      stop_input("`x` was validated with a different specification. Run validate_responses() again with the new one.")
    }
    return(x)
  }
  if (is.null(spec)) {
    stop_input("`spec` is required when `x` is not the result of validate_responses().")
  }
  validate_responses(x, spec, ...)
}
