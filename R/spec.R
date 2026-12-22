#' Create a scoring specification
#'
#' A scoring specification is the written rule set that every other function
#' in the package follows. It lists the items, the codes that count as an
#' answer, the codes that mean "presented but not answered", the code that
#' means "not presented by design", the number of valid items a record needs
#' before it is scored, and the pass mark.
#'
#' @details
#' Every response falls into exactly one class:
#'
#' * **valid**: the code is in `valid_codes`.
#' * **blank**: the item was presented and nothing usable was recorded. `NA`
#'   and the empty string are always blank. Codes listed in `blank_codes`
#'   (for example "refused" or "don't know") are blank too.
#' * **skipped by design**: the code equals `skip_code` and the item is in
#'   `skippable_items`.
#' * **invalid**: any other code. Invalid codes are listed in the error table
#'   and are never scored as a wrong answer.
#'
#' Two kinds of scoring are supported. With a `key`, an item earns 1 point
#' when the response equals the key and 0 points otherwise. Without a `key`,
#' the codes must be numbers and an item earns its code value. The maximum
#' for an item is the largest valid code, unless `max_points` says otherwise.
#' A code above the maximum of its item is reported as out of domain.
#'
#' @param items Character vector of item identifiers, in reporting order.
#' @param valid_codes Vector of codes that count as an answer. The same set
#'   applies to every item. Codes are compared as trimmed text, so `1` and
#'   `"1"` are the same code.
#' @param key Optional vector with the correct code for each item, either
#'   named by item or in the order of `items`. Leave `NULL` for scales scored
#'   by adding the code values.
#' @param max_points Optional maximum for each item of a scale without a `key`,
#'   either named by item or in the order of `items`. Use it when some items
#'   are worth more points than others.
#' @param blank_codes Optional named vector of codes that mean the item was
#'   presented but not answered, for example
#'   `c(refused = 7, dont_know = 9)`. Names are used as labels in the output.
#' @param skip_code Optional single code that means the item was not
#'   presented by design.
#' @param skippable_items Items that may carry `skip_code`. A skip code on any
#'   other item is reported as an error.
#' @param min_valid Number of valid items a record needs before it is scored.
#' @param pass_mark Optional pass mark as a percentage of the maximum points
#'   in the denominator. A record passes when its score is at least this
#'   value. Leave `NULL` when no pass or fail decision is needed.
#' @param name Name of the assessment, used when printing.
#' @param illustrative Set to `TRUE` when the scale is an illustration and
#'   not a validated instrument. Printing the specification states this.
#'
#' @return An object of class `scoring_spec`.
#' @seealso [example_spec()], [validate_responses()], [score_responses()]
#' @export
#' @examples
#' spec <- scoring_spec(
#'   items = c("q1", "q2", "q3", "q4"),
#'   valid_codes = c("A", "B", "C", "D"),
#'   key = c(q1 = "A", q2 = "C", q3 = "B", q4 = "D"),
#'   skip_code = "NP",
#'   skippable_items = "q4",
#'   min_valid = 3,
#'   pass_mark = 50,
#'   name = "Four-item illustration"
#' )
#' spec
#'
#' # A scale scored by adding numeric codes, with declared non-answer codes
#' scoring_spec(
#'   items = paste0("item", 1:3),
#'   valid_codes = 0:3,
#'   blank_codes = c(refused = 7, dont_know = 9),
#'   min_valid = 3
#' )
scoring_spec <- function(items, valid_codes, key = NULL, max_points = NULL,
                         blank_codes = NULL, skip_code = NULL, skippable_items = character(0),
                         min_valid, pass_mark = NULL,
                         name = "Unnamed assessment", illustrative = TRUE) {
  items <- normalise_code(items)
  if (length(items) == 0L || anyNA(items)) {
    stop_input("`items` must contain at least one non-empty item identifier.")
  }
  if (anyDuplicated(items)) {
    stop_input("`items` must be unique. Repeated: ",
               paste(unique(items[duplicated(items)]), collapse = ", "), ".")
  }

  valid_codes <- normalise_code(valid_codes)
  if (length(valid_codes) == 0L || anyNA(valid_codes)) {
    stop_input("`valid_codes` must contain at least one non-empty code.")
  }
  if (anyDuplicated(valid_codes)) {
    stop_input("`valid_codes` must be unique.")
  }

  blank_labels <- names(blank_codes)
  blank_codes <- if (is.null(blank_codes)) character(0) else normalise_code(blank_codes)
  if (anyNA(blank_codes) || anyDuplicated(blank_codes)) {
    stop_input("`blank_codes` must be unique, non-empty codes. ",
               "NA and the empty string are always blank and need no entry.")
  }
  if (length(blank_codes) > 0L) {
    if (is.null(blank_labels) || any(is.na(blank_labels)) || any(blank_labels == "")) {
      stop_input("`blank_codes` must be a named vector, for example c(refused = 7).")
    }
    names(blank_codes) <- blank_labels
  }

  if (!is.null(skip_code)) {
    skip_code <- normalise_code(skip_code)
    if (length(skip_code) != 1L || is.na(skip_code)) {
      stop_input("`skip_code` must be a single non-empty code.")
    }
  }
  skippable_items <- normalise_code(skippable_items)
  if (anyNA(skippable_items) || !all(skippable_items %in% items)) {
    stop_input("`skippable_items` must be a subset of `items`.")
  }
  if (length(skippable_items) > 0L && is.null(skip_code)) {
    stop_input("`skippable_items` needs a `skip_code`.")
  }

  special <- c(unname(blank_codes), skip_code)
  if (any(special %in% valid_codes) || anyDuplicated(special)) {
    stop_input("`valid_codes`, `blank_codes` and `skip_code` must not overlap.")
  }

  if (is.null(key)) {
    code_values <- suppressWarnings(as.numeric(valid_codes))
    if (anyNA(code_values) || any(code_values < 0) || max(code_values) <= 0) {
      stop_input("Without a `key`, `valid_codes` must be non-negative numbers ",
                 "with a maximum above zero.")
    }
    score_type <- "sum"
    if (is.null(max_points)) {
      max_points <- rep(max(code_values), length(items))
    } else {
      if (!is.numeric(max_points) || length(max_points) != length(items) || !all(max_points %in% code_values) ||
          any(max_points <= 0)) {
        stop_input("`max_points` must give one valid code above zero for each item.")
      }
      if (!is.null(names(max_points))) {
        if (!setequal(names(max_points), items)) stop_input("Names of `max_points` must match `items` exactly.")
        max_points <- max_points[items]
      }
    }
  } else {
    if (!is.null(max_points)) stop_input("`max_points` cannot be combined with a `key`: keyed items are worth 1 point.")
    key_names <- names(key)
    key <- normalise_code(key)
    if (length(key) != length(items) || anyNA(key)) {
      stop_input("`key` must give one non-empty code for each item.")
    }
    if (!is.null(key_names)) {
      if (!setequal(key_names, items) || anyDuplicated(key_names)) {
        stop_input("Names of `key` must match `items` exactly.")
      }
      key <- key[match(items, key_names)]
    }
    if (!all(key %in% valid_codes)) {
      stop_input("Every `key` value must be one of `valid_codes`.")
    }
    score_type <- "key"
    max_points <- rep(1, length(items))
  }
  if (!is.null(key)) names(key) <- items
  names(max_points) <- items

  if (!is_count(min_valid) || min_valid > length(items)) {
    stop_input("`min_valid` must be a whole number between 1 and the number of items.")
  }
  if (!is.null(pass_mark)) {
    if (!is.numeric(pass_mark) || length(pass_mark) != 1L || is.na(pass_mark) ||
        pass_mark < 0 || pass_mark > 100) {
      stop_input("`pass_mark` must be a single number between 0 and 100.")
    }
  }
  if (!is_string(name)) stop_input("`name` must be a single string.")
  if (!is.logical(illustrative) || length(illustrative) != 1L || is.na(illustrative)) {
    stop_input("`illustrative` must be TRUE or FALSE.")
  }

  structure(
    list(
      name = name,
      illustrative = illustrative,
      items = items,
      valid_codes = valid_codes,
      key = key,
      score_type = score_type,
      max_points = max_points,
      blank_codes = blank_codes,
      skip_code = skip_code,
      skippable_items = skippable_items,
      min_valid = as.integer(min_valid),
      pass_mark = pass_mark
    ),
    class = "scoring_spec"
  )
}

check_spec <- function(spec) {
  if (!inherits(spec, "scoring_spec")) {
    stop_input("`spec` must be created with scoring_spec().")
  }
  invisible(spec)
}

#' @export
print.scoring_spec <- function(x, ...) {
  cat("<scoring_spec> ", x$name, "\n", sep = "")
  if (isTRUE(x$illustrative)) {
    cat("  Illustrative scale: not a validated instrument.\n")
  }
  cat("  Items (", length(x$items), "): ",
      paste(x$items, collapse = ", "), "\n", sep = "")
  cat("  Valid answer codes: ", paste(x$valid_codes, collapse = ", "), "\n", sep = "")
  if (x$score_type == "key") {
    cat("  Scoring: 1 point when the response equals the key, else 0\n")
  } else {
    cat("  Scoring: points equal the code value; item maximum ",
        paste(sort(unique(x$max_points)), collapse = " or "), "\n", sep = "")
  }
  blank_txt <- "NA or empty"
  if (length(x$blank_codes) > 0L) {
    blank_txt <- paste0(
      blank_txt, "; ",
      paste0(x$blank_codes, " (", names(x$blank_codes), ")", collapse = ", ")
    )
  }
  cat("  Blank (presented, not answered): ", blank_txt, "\n", sep = "")
  if (is.null(x$skip_code)) {
    cat("  Skipped by design: no skip code declared\n")
  } else {
    cat("  Skipped by design: code ", x$skip_code, " on ",
        if (length(x$skippable_items)) paste(x$skippable_items, collapse = ", ") else "no item",
        "\n", sep = "")
  }
  cat("  Any other code: invalid, listed in the error table, never scored as wrong\n")
  cat("  Scored only with at least ", x$min_valid, " valid item(s)\n", sep = "")
  if (is.null(x$pass_mark)) {
    cat("  Pass mark: none\n")
  } else {
    cat("  Pass mark: score of at least ", x$pass_mark, "%\n", sep = "")
  }
  invisible(x)
}

#' Specification of the illustrative 12-item assessment
#'
#' Returns the scoring specification used in the examples, tests and
#' vignette. The assessment is an illustration made up for this
#' package. It is not a validated instrument and its pass mark has no meaning
#' outside the examples.
#'
#' @details
#' The assessment has 12 multiple-choice items, `q01` to `q12`, each with
#' answer codes `A`, `B`, `C` and `D` and one correct answer. An empty
#' response is blank. The code `NP` ("not presented") marks an item skipped
#' by design and is allowed on `q11` and `q12` only, which a short form of
#' the assessment leaves out. A record is scored when at least 8 items are
#' valid, and it passes at a score of 60% or more.
#'
#' @return An object of class `scoring_spec`.
#' @seealso [scoring_spec()], [example_responses()]
#' @export
#' @examples
#' example_spec()
example_spec <- function() {
  items <- sprintf("q%02d", 1:12)
  scoring_spec(
    items = items,
    valid_codes = c("A", "B", "C", "D"),
    key = stats::setNames(
      c("B", "D", "A", "C", "A", "B", "D", "C", "B", "A", "D", "C"),
      items
    ),
    skip_code = "NP",
    skippable_items = c("q11", "q12"),
    min_valid = 8,
    pass_mark = 60,
    name = "Illustrative 12-item skills check",
    illustrative = TRUE
  )
}
