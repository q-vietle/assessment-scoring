# Reordering the input rows must not change any result.

spec <- example_spec()

all_results <- function(data) {
  v <- validate_responses(data, spec)
  list(
    cells = v$cells,
    errors = v$errors,
    zero = score_responses(v, blank_rule = "zero"),
    prorate = score_responses(v, blank_rule = "prorate"),
    compare = compare_blank_rules(v),
    summary = error_report(v, summary = TRUE)
  )
}

test_that("shuffled rows give identical results for the hand-made example", {
  data <- example_responses()
  ref <- all_results(data)
  for (seed in 1:10) {
    expect_identical(all_results(shuffle(data, seed)), ref)
  }
  expect_identical(all_results(data[rev(seq_len(nrow(data))), ]), ref)
})

test_that("shuffled rows give identical results with every error type present", {
  data <- rbind(
    example_responses(),
    data.frame(
      person_id = c(NA, "P02", "P09", "P01", "P03", "P03", "P06"),
      round = c(1L, NA, 1L, 1L, 1L, 1L, 2L),
      item_id = c("q01", "q02", "zz9", "q03", "q04", "q04", "q07"),
      response = c("B", "A", "A", "NP", "x", "y", "D")
    )
  )
  ref <- all_results(data)
  expect_setequal(as.character(ref$errors$error_type), roundscore:::error_types())
  for (seed in 11:20) {
    expect_identical(all_results(shuffle(data, seed)), ref)
  }
})

test_that("shuffled rows give identical results for every possible count pattern", {
  data <- all_patterns()$data
  expect_identical(all_results(shuffle(data, 99)), all_results(data))
})

test_that("output is sorted by person, round and item whatever the input order", {
  v <- validate_responses(shuffle(example_responses(), 3), spec)
  key <- paste(v$cells$person_id, v$cells$round, v$cells$item_id)
  expect_identical(key, sort(key, method = "radix"))
  # numeric identifiers sort as numbers, not as text
  rec <- rbind(make_record(8, 4, person = 10), make_record(8, 4, person = 9),
               make_record(8, 4, person = 100))
  expect_equal(score_responses(rec, spec)$person_id, c(9, 10, 100))
})
