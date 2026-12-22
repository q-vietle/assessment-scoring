# Internal helpers. None of these are exported.

# Signal a classed error for problems with the structure of the input.
# Row-level problems never stop: they go to the error table instead.
stop_input <- function(...) {
  stop(structure(
    class = c("roundscore_input_error", "error", "condition"),
    list(message = paste0(...), call = NULL)
  ))
}

# Turn a column of codes into trimmed character codes.
# NA and the empty string both become NA, which means "nothing recorded".
# Numbers are written without scientific notation, so 1 and "1" are one code.
normalise_code <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.list(x)) stop_input("Code columns must be atomic vectors, not lists.")
  if (is.numeric(x)) {
    u <- unique(x)
    lab <- vapply(u, function(v) {
      if (is.na(v)) {
        NA_character_
      } else {
        format(v, scientific = FALSE, trim = TRUE, digits = 15)
      }
    }, character(1))
    return(lab[match(x, u)])
  }
  out <- trimws(as.character(x))
  out[!is.na(out) & out == ""] <- NA_character_
  out
}

# Person and round identifiers keep their type. Factors become character and
# blank strings become NA.
plain_id <- function(x, what) {
  if (is.factor(x)) x <- as.character(x)
  if (is.null(x) || !is.atomic(x)) {
    stop_input("Column `", what, "` must be an atomic vector.")
  }
  if (is.character(x)) {
    x <- trimws(x)
    x[!is.na(x) & x == ""] <- NA_character_
  }
  x
}

# Sorted unique values. The radix method sorts character values in the C
# locale, so the order does not depend on the user's locale.
sort_unique <- function(x) {
  u <- unique(x[!is.na(x)])
  u[order(u, method = "radix")]
}

is_count <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x) && x >= 1
}

is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

error_types <- function() {
  c("missing_id", "unknown_item", "out_of_domain", "skip_not_allowed",
    "duplicate_identical", "duplicate_conflict", "missing_record")
}

error_actions <- function() {
  c(
    missing_id = "row dropped: no person, round or item to assign it to",
    unknown_item = "row dropped: item is not in the specification",
    out_of_domain = "item not scored: left out of the score, not counted as wrong",
    skip_not_allowed = "item not scored: left out of the score, not counted as wrong",
    duplicate_identical = "identical records collapsed to one",
    duplicate_conflict = "item not scored: left out of the score, not counted as wrong",
    missing_record = "item not scored: left out of the score, not counted as wrong"
  )
}
