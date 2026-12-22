# Hand-calculated cases around the valid-item threshold (min_valid = 8) and
# the pass mark (60%) of the illustrative specification.

spec <- example_spec()

test_that("a record exactly at the threshold is scored under both rules", {
  # 6 right, 2 wrong, 4 blank: 8 valid items = min_valid
  rec <- make_record(n_right = 6, n_wrong = 2)
  zero <- score_responses(rec, spec, blank_rule = "zero")
  prorate <- score_responses(rec, spec, blank_rule = "prorate")

  expect_equal(zero$n_valid, 8L)
  expect_equal(zero$n_blank, 4L)
  expect_true(zero$scored)
  expect_equal(zero$reason, "scored")
  # zero rule: 6 / (8 valid + 4 blank) = 50%, below the 60% pass mark
  expect_equal(zero$points, 6)
  expect_equal(zero$max_points, 12)
  expect_equal(zero$score, 50)
  expect_false(zero$pass)
  # prorate rule: 6 / 8 = 75%, a pass
  expect_true(prorate$scored)
  expect_equal(prorate$max_points, 8)
  expect_equal(prorate$score, 75)
  expect_true(prorate$pass)
})

test_that("a record one valid item below the threshold is not scored", {
  # 6 right, 1 wrong, 5 blank: 7 valid items
  rec <- make_record(n_right = 6, n_wrong = 1)
  for (rule in c("zero", "prorate")) {
    out <- score_responses(rec, spec, blank_rule = rule)
    expect_equal(out$n_valid, 7L)
    expect_equal(out$n_blank, 5L)
    expect_false(out$scored)
    expect_true(is.na(out$score))
    expect_true(is.na(out$pass))
    expect_equal(out$reason, "below_min_valid")
  }
  # 6 of 7 would be 85.7% if it were scored: the threshold, not the score,
  # keeps this record out
  expect_equal(score_responses(rec, spec, blank_rule = "prorate")$points, 6)
})

test_that("the threshold counts valid items only", {
  # 7 valid answers plus an out-of-domain code: still 7 valid, not scored
  rec <- make_record(n_right = 6, n_wrong = 1, rest = c("E", NA, NA, NA, NA))
  out <- score_responses(rec, spec)
  expect_equal(out$n_valid, 7L)
  expect_equal(out$n_invalid, 1L)
  expect_false(out$scored)

  # Short form: 8 valid, 2 blank, 2 skipped by design is scored
  rec <- make_record(n_right = 7, n_wrong = 1, rest = c(NA, NA, "NP", "NP"))
  out <- score_responses(rec, spec, blank_rule = "zero")
  expect_equal(c(out$n_valid, out$n_blank, out$n_skipped), c(8L, 2L, 2L))
  expect_true(out$scored)
  expect_equal(out$score, 70)          # 7 / (8 + 2)
  expect_equal(score_responses(rec, spec, blank_rule = "prorate")$score, 87.5)
})

test_that("a score exactly on the pass mark passes", {
  # Short form, 6 right of 10 presented = 60%
  rec <- make_record(n_right = 6, n_wrong = 4, rest = "NP")
  out <- score_responses(rec, spec)
  expect_equal(out$score, 60)
  expect_true(out$pass)
  # 7 of 12 = 58.3% fails, 8 of 12 = 66.7% passes
  expect_false(score_responses(make_record(7, 5), spec)$pass)
  expect_true(score_responses(make_record(8, 4), spec)$pass)
  expect_equal(score_responses(make_record(7, 5), spec)$score, 100 * 7 / 12)
})

test_that("the pass decision does not depend on floating-point rounding", {
  # 100 * 0.57 is 56.99999999999999 in floating point; the decision is made
  # on 100 * points >= pass_mark * max_points instead of on a rounded score.
  spec57 <- scoring_spec(items = sprintf("i%03d", 1:100), valid_codes = c("A", "B"),
                         key = rep("A", 100), min_valid = 1, pass_mark = 57)
  rec <- data.frame(person_id = 1, round = 1, item_id = sprintf("i%03d", 1:100),
                    response = rep(c("A", "B"), c(57, 43)))
  expect_true(score_responses(rec, spec57)$pass)
  rec$response <- rep(c("A", "B"), c(56, 44))
  expect_false(score_responses(rec, spec57)$pass)
})
