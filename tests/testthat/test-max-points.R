spec2 <- scoring_spec(c("a", "b", "c"), valid_codes = 0:2, max_points = c(a = 1, b = 2, c = 2),
                      blank_codes = c(omitted = 9), min_valid = 2, pass_mark = 50)
one <- function(...) data.frame(person_id = 1, round = 1, item_id = c("a", "b", "c"), response = c(...))

test_that("items can be worth different points", {
  z <- score_responses(one(1, 1, 9), spec2, "zero")
  p <- score_responses(one(1, 1, 9), spec2, "prorate")
  expect_equal(c(z$points, z$max_points), c(2, 5))
  expect_equal(c(p$points, p$max_points), c(2, 3))
  expect_false(z$pass)
  expect_true(p$pass)
})

test_that("a code above the item maximum is an error, not extra credit", {
  expect_equal(as.character(error_report(one(2, 1, 0), spec2)$error_type), "out_of_domain")
  expect_equal(score_responses(one(2, 1, 0), spec2)$n_invalid, 1L)
})

test_that("bad maxima are refused", {
  make <- function(...) scoring_spec(c("a", "b"), valid_codes = 0:2, min_valid = 1, ...)
  expect_error(make(max_points = c(1, 3)), class = "roundscore_input_error")
  expect_error(make(max_points = 1), class = "roundscore_input_error")
  expect_error(make(max_points = c(a = 1, z = 2)), class = "roundscore_input_error")
})
