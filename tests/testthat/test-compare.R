# compare_blank_rules() against the hand-made example (see ?example_responses).

test_that("pass rates by round match the hand calculation", {
  out <- compare_blank_rules(example_responses(), example_spec())
  expect_equal(out$round, 1:2)
  # round 1: P01 pass, P02 fail/pass, P03 pass, P04 pass, P05 not scored
  # round 2: P01 pass, P02 not scored, P03 pass, P04 pass
  expect_equal(out$n_records, c(5L, 4L))
  expect_equal(out$n_scored, c(4L, 3L))
  expect_equal(out$n_not_scored, c(1L, 1L))
  expect_equal(out$n_pass_zero, c(3L, 3L))
  expect_equal(out$n_pass_prorate, c(4L, 3L))
  expect_equal(out$pass_pct_zero, c(75, 100))
  expect_equal(out$pass_pct_prorate, c(100, 100))
  expect_equal(out$diff_pct_points, c(25, 0))
  expect_equal(out$n_changed, c(1L, 0L))
})

test_that("the documented scores of the hand-made example hold", {
  zero <- score_responses(example_responses(), example_spec(), blank_rule = "zero")
  prorate <- score_responses(example_responses(), example_spec(), blank_rule = "prorate")
  expect_equal(paste(zero$person_id, zero$round),
               c("P01 1", "P01 2", "P02 1", "P02 2", "P03 1", "P03 2", "P04 1", "P04 2", "P05 1"))
  expect_equal(zero$n_valid, c(12L, 12L, 8L, 7L, 10L, 8L, 11L, 11L, 0L))
  expect_equal(zero$score, 100 * c(8 / 12, 10 / 12, 6 / 12, NA, 6 / 10, 7 / 10, 7 / 11, 8 / 11, NA))
  expect_equal(prorate$score, 100 * c(8 / 12, 10 / 12, 6 / 8, NA, 6 / 10, 7 / 8, 7 / 11, 8 / 11, NA))
  expect_equal(zero$pass, c(TRUE, TRUE, FALSE, NA, TRUE, TRUE, TRUE, TRUE, NA))
  expect_equal(prorate$pass, c(TRUE, TRUE, TRUE, NA, TRUE, TRUE, TRUE, TRUE, NA))
})

test_that("a specification without a pass mark cannot be compared", {
  spec <- scoring_spec(items = c("s1", "s2"), valid_codes = 0:3, min_valid = 1)
  rec <- data.frame(person_id = 1, round = 1, item_id = c("s1", "s2"), response = c(1, 2))
  expect_error(compare_blank_rules(rec, spec), class = "roundscore_input_error")
})
