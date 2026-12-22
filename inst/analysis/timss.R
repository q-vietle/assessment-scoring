# TIMSS 2011 grade 8 mathematics, 11 items, Australia and Chinese Taipei.
# Source: data.timssAusTwn in the R package TAM (IEA TIMSS 2011).

# Codes in the raw file. 9 or 99: omitted, the student saw the item and left it
# empty. 6 or 96: not reached, the student ran out of time before it.
timss_items <- list(
  choice = c(M032166 = 2, M032721 = 2, M032626 = 4, M032595 = 3, M032673 = 3),  # correct option
  one_point = c("M032760B", "M032760C"),
  two_points = c("M032757", "M032760A", "M032761", "M032692"))

timss_spec <- function() {
  items <- c(names(timss_items$choice), timss_items$one_point, timss_items$two_points)
  roundscore::scoring_spec(items, valid_codes = 0:2, max_points = rep(1:2, c(7, 4)),
                           blank_codes = c(omitted = 9, not_reached = 6), min_valid = 6, pass_mark = 50,
                           name = "TIMSS 2011 mathematics, 11 released items", illustrative = FALSE)
}

timss_data <- function() {
  env <- new.env()
  utils::data("data.timssAusTwn", package = "TAM", envir = env)
  raw <- env$data.timssAusTwn
  items <- timss_spec()$items
  raw <- raw[stats::complete.cases(raw[, items]), ]     # four students have no responses at all
  points <- function(item) {
    x <- raw[[item]]
    if (item %in% names(timss_items$choice)) {
      return(ifelse(x %in% c(6, 9), x, as.integer(x == timss_items$choice[[item]])))
    }
    # Written answers: 1x earns one point, 2x two points, 7x is wrong.
    ifelse(x == 99, 9, ifelse(x == 96, 6, ifelse(x >= 70, 0, x %/% 10)))
  }
  students <- data.frame(person_id = seq_len(nrow(raw)),
                         country = ifelse(raw$IDCNTRY == 36, "Australia", "Chinese Taipei"))
  long <- data.frame(person_id = rep(students$person_id, length(items)), round = 1L,
                     item_id = rep(items, each = nrow(raw)), response = unlist(lapply(items, points)))
  list(long = long, students = students, items = items)
}
