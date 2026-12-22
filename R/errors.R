#' Report the data errors found in a set of responses
#'
#' Returns the error table: one row for every problem found in single rows of
#' the input. See [validate_responses()] for the list of error types and for
#' what is done with each.
#'
#' @details
#' The table does not carry input row numbers, because they would change
#' when the rows are reordered. The person, round, item and code identify
#' each problem.
#'
#' @param x A data frame of responses, or the result of
#'   [validate_responses()].
#' @param spec A specification from [scoring_spec()]. Not needed when `x` is
#'   already validated.
#' @param summary If `TRUE`, return the number of error rows and input rows
#'   for each error type, including types that did not occur.
#' @param ... Column names passed on to [validate_responses()] when `x` is a
#'   data frame.
#'
#' @return With `summary = FALSE`, a data frame sorted by person, round and
#'   item with columns `error_type`, `person_id`, `round`, `item_id`,
#'   `response` (the offending code or codes), `n_rows` (input rows involved)
#'   and `action` (what was done). With `summary = TRUE`, a data frame with
#'   columns `error_type`, `n_errors`, `n_rows` and `action`.
#' @seealso [validate_responses()], [score_responses()]
#' @export
#' @examples
#' spec <- example_spec()
#' error_report(example_responses(), spec)
#' error_report(example_responses(), spec, summary = TRUE)
error_report <- function(x, spec = NULL, summary = FALSE, ...) {
  v <- as_validated(x, spec, ...)
  errors <- v$errors
  if (!isTRUE(summary)) {
    return(errors)
  }
  types <- error_types()
  type <- factor(as.character(errors$error_type), levels = types)
  data.frame(
    error_type = types,
    n_errors = as.integer(table(type)),
    n_rows = as.integer(vapply(types, function(t) sum(errors$n_rows[type == t]), numeric(1))),
    action = unname(error_actions()[types]),
    stringsAsFactors = FALSE
  )
}
