#' Validate item-level responses against a scoring specification
#'
#' Checks a long table with one row per person, round and item, and puts
#' every response into one class: valid, blank, skipped by design, invalid,
#' or no record. Problems with single rows are collected in an error table.
#' Nothing is repaired silently and no invalid code is turned into a wrong
#' answer.
#'
#' @details
#' Problems with the structure of the input (not a data frame, a missing
#' column) stop with an error of class `roundscore_input_error`. Problems
#' with single rows do not stop. They are listed in the error table with one
#' of these types:
#'
#' * `missing_id`: the person, round or item identifier is missing. The row
#'   is dropped.
#' * `unknown_item`: the item is not in the specification. The row is
#'   dropped.
#' * `out_of_domain`: the code is not a valid, blank or skip code, or is worth
#'   more points than the item allows. The item
#'   is not scored for that record.
#' * `skip_not_allowed`: the skip code sits on an item that cannot be
#'   skipped by design. The item is not scored for that record.
#' * `duplicate_identical`: several rows for the same person, round and item
#'   carry the same code. They are collapsed to one.
#' * `duplicate_conflict`: several rows for the same person, round and item
#'   carry different codes. No row is preferred, and the item is not scored
#'   for that record.
#' * `missing_record`: a person and round appear in the data but an item of
#'   the specification has no row. The item is not scored for that record.
#'
#' "Not scored" means the item is left out of both the numerator and the
#' denominator and does not count toward the number of valid items. It is
#' never counted as a wrong answer.
#'
#' The result does not depend on the order of the input rows. Output is
#' sorted by person, round and item, with character identifiers sorted in
#' the C locale.
#'
#' A person and round with no rows at all is a missed round. It cannot be
#' seen from the data and does not appear in the output.
#'
#' @param data A data frame with one row per person, round and item.
#' @param spec A specification from [scoring_spec()].
#' @param person,round,item,response Names of the columns in `data` that
#'   hold the person identifier, the round, the item identifier and the
#'   response code.
#'
#' @return An object of class `validated_responses`, a list with
#'   * `cells`: a data frame with one row for every item of every person and
#'     round present in the data. Columns: `person_id`, `round`, `item_id`,
#'     `response` (the cleaned code), `status` (`valid`, `blank`, `skipped`,
#'     `invalid` or `no_record`), `detail`, `points` (`NA` unless valid) and
#'     `max_points`.
#'   * `errors`: the error table, see [error_report()].
#'   * `spec`: the specification.
#'   * `n_input_rows`: the number of rows in `data`.
#' @seealso [score_responses()], [error_report()]
#' @export
#' @examples
#' spec <- example_spec()
#' checked <- validate_responses(example_responses(), spec)
#' checked
#' table(checked$cells$status)
validate_responses <- function(data, spec, person = "person_id", round = "round",
                               item = "item_id", response = "response") {
  check_spec(spec)
  if (!is.data.frame(data)) stop_input("`data` must be a data frame.")
  cols <- list(person = person, round = round, item = item, response = response)
  if (!all(vapply(cols, is_string, logical(1)))) {
    stop_input("`person`, `round`, `item` and `response` must each be one column name.")
  }
  cols <- unlist(cols)
  if (anyDuplicated(cols)) {
    stop_input("`person`, `round`, `item` and `response` must name four different columns.")
  }
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols) > 0L) {
    stop_input("`data` has no column(s): ", paste(missing_cols, collapse = ", "), ".")
  }

  pid <- plain_id(data[[person]], person)
  rid <- plain_id(data[[round]], round)
  iid <- normalise_code(data[[item]])
  resp <- normalise_code(data[[response]])
  n_items <- length(spec$items)

  has_pr <- !is.na(pid) & !is.na(rid)
  bad_id <- !has_pr | is.na(iid)
  item_idx <- match(iid, spec$items)
  unknown <- !bad_id & is.na(item_idx)
  use <- !bad_id & !unknown

  # Index the persons and rounds that occur, in sorted order.
  persons <- sort_unique(pid[has_pr])
  rounds <- sort_unique(rid[has_pr])
  n_rounds <- length(rounds)
  pr_code <- (match(pid, persons) - 1) * n_rounds + match(rid, rounds)
  pr_present <- sort(unique(pr_code[has_pr]))
  n_pr <- length(pr_present)
  pr_idx <- match(pr_code, pr_present)
  pr_person <- (pr_present - 1) %/% n_rounds + 1
  pr_round <- (pr_present - 1) %% n_rounds + 1
  n_cells <- n_pr * n_items

  # Collapse the usable rows to distinct (cell, code) pairs. A cell is one
  # item of one person in one round.
  cell <- (pr_idx[use] - 1) * n_items + item_idx[use]
  code <- resp[use]
  pair_key <- paste0(cell, "\r", ifelse(is.na(code), "0", paste0("1", code)))
  first <- !duplicated(pair_key)
  pair_cell <- cell[first]
  pair_code <- code[first]
  pair_rows <- tabulate(match(pair_key, pair_key[first]), nbins = sum(first))
  ord <- order(pair_cell, pair_code, method = "radix", na.last = FALSE)
  pair_cell <- pair_cell[ord]
  pair_code <- pair_code[ord]
  pair_rows <- pair_rows[ord]
  pair_item <- (pair_cell - 1) %% n_items + 1

  # Classify each distinct code.
  pair_status <- rep("invalid", length(pair_code))
  pair_detail <- rep("out_of_domain", length(pair_code))
  is_empty <- is.na(pair_code)
  is_valid <- !is_empty & pair_code %in% spec$valid_codes
  if (spec$score_type == "sum") {
    value <- suppressWarnings(as.numeric(pair_code))
    is_valid <- is_valid & value <= spec$max_points[pair_item]
  }
  is_blank_code <- !is_empty & pair_code %in% spec$blank_codes
  is_skip <- !is_empty & !is.null(spec$skip_code) & pair_code %in% spec$skip_code
  skip_ok <- is_skip & spec$items[pair_item] %in% spec$skippable_items
  pair_status[is_empty | is_blank_code] <- "blank"
  pair_detail[is_empty] <- "empty"
  pair_detail[is_blank_code] <-
    names(spec$blank_codes)[match(pair_code[is_blank_code], spec$blank_codes)]
  pair_status[is_valid] <- "valid"
  pair_detail[is_valid] <- NA_character_
  pair_status[skip_ok] <- "skipped"
  pair_detail[skip_ok] <- "by_design"
  pair_detail[is_skip & !skip_ok] <- "skip_not_allowed"

  # Bring the pairs to cell level.
  cell_n_codes <- tabulate(pair_cell, nbins = n_cells)
  cell_n_rows <- tabulate(cell, nbins = n_cells)

  status <- rep("no_record", n_cells)
  detail <- rep(NA_character_, n_cells)
  code_out <- rep(NA_character_, n_cells)
  single <- cell_n_codes[pair_cell] == 1L
  status[pair_cell[single]] <- pair_status[single]
  detail[pair_cell[single]] <- pair_detail[single]
  code_out[pair_cell[single]] <- pair_code[single]
  conflict_cells <- which(cell_n_codes > 1L)
  status[conflict_cells] <- "invalid"
  detail[conflict_cells] <- "duplicate_conflict"

  cell_item <- rep(seq_len(n_items), times = n_pr)
  cell_pr <- rep(seq_len(n_pr), each = n_items)
  max_points <- unname(spec$max_points[cell_item])
  points <- rep(NA_real_, n_cells)
  ok <- status == "valid"
  if (spec$score_type == "key") {
    points[ok] <- as.numeric(code_out[ok] == spec$key[cell_item[ok]])
  } else {
    points[ok] <- as.numeric(code_out[ok])
  }

  cells <- data.frame(
    person_id = persons[pr_person[cell_pr]],
    round = rounds[pr_round[cell_pr]],
    item_id = spec$items[cell_item],
    response = code_out,
    status = status,
    detail = detail,
    points = points,
    max_points = max_points,
    stringsAsFactors = FALSE
  )

  # ---- error table -------------------------------------------------------
  cell_person <- function(i) persons[pr_person[(i - 1) %/% n_items + 1]]
  cell_round <- function(i) rounds[pr_round[(i - 1) %/% n_items + 1]]
  err <- function(type, person_id, round, item_id, response, n_rows) {
    data.frame(
      error_type = rep(type, length(item_id)),
      person_id = person_id, round = round, item_id = item_id,
      response = response, n_rows = as.integer(n_rows),
      stringsAsFactors = FALSE
    )
  }
  bad_pair <- pair_status == "invalid" & pair_detail == "out_of_domain"
  skip_pair <- pair_detail %in% "skip_not_allowed"
  ident_cells <- which(cell_n_codes == 1L & cell_n_rows > 1L)
  # Conflicting codes are shown together, sorted, with "<empty>" for a blank.
  in_conflict <- cell_n_codes[pair_cell] > 1L
  conflict_codes <- as.character(tapply(
    ifelse(is.na(pair_code[in_conflict]), "<empty>", pair_code[in_conflict]),
    pair_cell[in_conflict], paste, collapse = " | "
  ))
  none_cells <- which(cell_n_codes == 0L)

  errors <- rbind(
    err("missing_id", pid[bad_id], rid[bad_id], iid[bad_id], resp[bad_id],
        rep(1L, sum(bad_id))),
    err("unknown_item", pid[unknown], rid[unknown], iid[unknown], resp[unknown],
        rep(1L, sum(unknown))),
    err("out_of_domain", cell_person(pair_cell[bad_pair]), cell_round(pair_cell[bad_pair]),
        spec$items[pair_item[bad_pair]], pair_code[bad_pair], pair_rows[bad_pair]),
    err("skip_not_allowed", cell_person(pair_cell[skip_pair]), cell_round(pair_cell[skip_pair]),
        spec$items[pair_item[skip_pair]], pair_code[skip_pair], pair_rows[skip_pair]),
    err("duplicate_identical", cell_person(ident_cells), cell_round(ident_cells),
        spec$items[cell_item[ident_cells]], code_out[ident_cells],
        cell_n_rows[ident_cells]),
    err("duplicate_conflict", cell_person(conflict_cells), cell_round(conflict_cells),
        spec$items[cell_item[conflict_cells]], conflict_codes,
        cell_n_rows[conflict_cells]),
    err("missing_record", cell_person(none_cells), cell_round(none_cells),
        spec$items[cell_item[none_cells]], rep(NA_character_, length(none_cells)),
        rep(0L, length(none_cells)))
  )
  errors$error_type <- factor(errors$error_type, levels = error_types())
  errors$action <- unname(error_actions()[as.character(errors$error_type)])
  ord <- order(
    match(errors$person_id, persons), as.character(errors$person_id),
    match(errors$round, rounds), as.character(errors$round),
    match(errors$item_id, spec$items), errors$item_id,
    as.integer(errors$error_type), errors$response, errors$n_rows,
    method = "radix", na.last = TRUE
  )
  errors <- errors[ord, , drop = FALSE]
  rownames(errors) <- NULL

  structure(
    list(cells = cells, errors = errors, spec = spec, n_input_rows = nrow(data)),
    class = "validated_responses"
  )
}

#' @export
print.validated_responses <- function(x, ...) {
  n_items <- length(x$spec$items)
  cat("<validated_responses> ", x$spec$name, "\n", sep = "")
  cat("  Input rows: ", x$n_input_rows, "\n", sep = "")
  cat("  Person-rounds: ", nrow(x$cells) / n_items, " x ", n_items, " items = ",
      nrow(x$cells), " cells\n", sep = "")
  status <- table(factor(x$cells$status,
                         levels = c("valid", "blank", "skipped", "invalid", "no_record")))
  cat("  Cell status: ",
      paste0(names(status), " ", as.integer(status), collapse = ", "), "\n", sep = "")
  cat("  Error table rows: ", nrow(x$errors), "\n", sep = "")
  if (nrow(x$errors) > 0L) {
    counts <- table(droplevels(x$errors$error_type))
    cat("    ", paste0(names(counts), " ", as.integer(counts), collapse = ", "),
        "\n", sep = "")
  }
  invisible(x)
}
