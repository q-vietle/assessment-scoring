#' Small hand-made example of item-level responses
#'
#' A made-up data set for the illustrative assessment in [example_spec()].
#' It has five persons and nine person-rounds, written by hand so that every
#' score can be checked with pencil and paper. It contains one out-of-domain
#' code, one identical duplicate, one conflicting duplicate, a record that
#' sits exactly on the valid-item threshold, a record just below it, a short
#' form with two items skipped by design, and a record with every item
#' blank. No real person is described.
#'
#' @details
#' The answer key is `B D A C A B D C B A D C` for `q01` to `q12`.
#'
#' | Person | Round | Content | Valid | Zero rule | Prorate rule |
#' |---|---|---|---|---|---|
#' | P01 | 1 | 8 right, 4 wrong | 12 | 8/12 = 66.7%, pass | same |
#' | P01 | 2 | 10 right, 2 wrong | 12 | 10/12 = 83.3%, pass | same |
#' | P02 | 1 | 6 right, 2 wrong, 4 blank | 8 | 6/12 = 50.0%, fail | 6/8 = 75.0%, pass |
#' | P02 | 2 | 5 right, 2 wrong, 5 blank | 7 | not scored | not scored |
#' | P03 | 1 | 6 right, 4 wrong, 2 skipped by design | 10 | 6/10 = 60.0%, pass | same |
#' | P03 | 2 | 7 right, 1 wrong, 2 blank, 2 skipped | 8 | 7/10 = 70.0%, pass | 7/8 = 87.5%, pass |
#' | P04 | 1 | 7 right, 4 wrong, code `E` on `q05` | 11 | 7/11 = 63.6%, pass | same |
#' | P04 | 2 | 8 right, 3 wrong, `q03` twice with `A`, `q08` with `B` and `C` | 11 | 8/11 = 72.7%, pass | same |
#' | P05 | 1 | 12 blank | 0 | not scored | not scored |
#'
#' @return A data frame with 110 rows and the columns `person_id`, `round`,
#'   `item_id` and `response`.
#' @seealso [example_spec()]
#' @export
#' @examples
#' head(example_responses())
#' score_responses(example_responses(), example_spec())
example_responses <- function() {
  items <- sprintf("q%02d", 1:12)
  record <- function(person, round, answers) {
    data.frame(
      person_id = person, round = round, item_id = items, response = answers,
      stringsAsFactors = FALSE
    )
  }
  blank <- NA_character_
  out <- rbind(
    record("P01", 1L, c("B", "D", "A", "C", "A", "B", "D", "C", "A", "B", "A", "A")),
    record("P01", 2L, c("B", "D", "A", "C", "A", "B", "D", "C", "B", "A", "A", "A")),
    record("P02", 1L, c("B", "D", "A", "C", "A", "B", "A", "A", blank, blank, blank, blank)),
    record("P02", 2L, c("B", "D", "A", "C", "A", "A", "A", blank, blank, blank, blank, blank)),
    record("P03", 1L, c("B", "D", "A", "C", "A", "B", "A", "A", "A", "B", "NP", "NP")),
    record("P03", 2L, c("B", "D", "A", "C", "A", "B", "D", "A", blank, blank, "NP", "NP")),
    record("P04", 1L, c("B", "D", "A", "C", "E", "B", "D", "C", "A", "B", "A", "A")),
    record("P04", 2L, c("B", "D", "A", "C", "A", "B", "D", "C", "B", "B", "A", "A")),
    # P04 round 2: q03 recorded twice with the same code, q08 with two codes
    data.frame(person_id = "P04", round = 2L, item_id = c("q03", "q08"),
               response = c("A", "B"), stringsAsFactors = FALSE),
    record("P05", 1L, rep(blank, 12))
  )
  rownames(out) <- NULL
  out
}
