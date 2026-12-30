# Structural problems stop with a classed error; specifications are checked.

spec <- example_spec()

test_that("structural problems with the data stop with a classed error", {
  rec <- make_record(8, 4)
  expect_error(validate_responses(as.list(rec), spec), class = "roundscore_input_error")
  expect_error(validate_responses(rec[, -4], spec), "response", class = "roundscore_input_error")
  expect_error(validate_responses(rec, list()), class = "roundscore_input_error")
  expect_error(score_responses(rec), class = "roundscore_input_error")
  expect_error(score_responses(rec, spec, blank_rule = "mean"))
})

test_that("column names can be chosen", {
  rec <- make_record(8, 4)
  renamed <- setNames(rec, c("id", "wave", "question", "answer"))
  a <- score_responses(rec, spec)
  b <- score_responses(renamed, spec, person = "id", round = "wave",
                       item = "question", response = "answer")
  expect_equal(a, b)
})

test_that("the illustrative specification says what it is", {
  expect_s3_class(spec, "scoring_spec")
  expect_true(spec$illustrative)
  expect_output(print(spec), "not a validated instrument")
  expect_equal(spec$min_valid, 8L)
  expect_equal(spec$pass_mark, 60)
  expect_equal(unname(spec$key), key12)
})

test_that("inconsistent specifications are rejected", {
  ok <- list(items = c("a", "b"), valid_codes = c("A", "B"), key = c("A", "B"),
             min_valid = 1)
  build <- function(...) do.call(scoring_spec, utils::modifyList(ok, list(...)))
  expect_s3_class(build(), "scoring_spec")
  expect_error(build(items = c("a", "a")), class = "roundscore_input_error")
  expect_error(build(key = c("A", "C")), class = "roundscore_input_error")
  expect_error(build(key = "A"), class = "roundscore_input_error")
  expect_error(build(min_valid = 3), class = "roundscore_input_error")
  expect_error(build(min_valid = 0), class = "roundscore_input_error")
  expect_error(build(pass_mark = 120), class = "roundscore_input_error")
  expect_error(build(blank_codes = c(none = "A")), class = "roundscore_input_error")
  expect_error(build(blank_codes = "N"), class = "roundscore_input_error")
  expect_error(build(skip_code = "B"), class = "roundscore_input_error")
  expect_error(build(skippable_items = "a"), class = "roundscore_input_error")
  expect_error(build(skip_code = "S", skippable_items = "z"), class = "roundscore_input_error")
  expect_error(scoring_spec(items = "a", valid_codes = c("A", "B"), min_valid = 1),
               class = "roundscore_input_error")
})

test_that("a key given by name is matched to the items", {
  s <- scoring_spec(items = c("a", "b"), valid_codes = c("A", "B"),
                    key = c(b = "B", a = "A"), min_valid = 1)
  expect_equal(s$key, c(a = "A", b = "B"))
})

test_that("a second, different specification is not ignored", {
  v <- validate_responses(example_responses(), example_spec())
  other <- example_spec()
  other$pass_mark <- 90
  expect_error(score_responses(v, other), class = "roundscore_input_error")
  expect_identical(score_responses(v, example_spec()), score_responses(v))
})
