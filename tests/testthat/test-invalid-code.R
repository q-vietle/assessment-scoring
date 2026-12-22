# An out-of-domain code goes to the error table and is never scored as a
# wrong answer.

spec <- example_spec()

test_that("an invalid code is in the error table and is not scored as wrong", {
  # 7 right, 4 wrong, and the code E (not one of A-D) on q12
  with_invalid <- make_record(n_right = 7, n_wrong = 4, rest = "E")
  # the same record with a real wrong answer on q12
  with_wrong <- make_record(n_right = 7, n_wrong = 5)

  err <- error_report(with_invalid, spec)
  expect_equal(nrow(err), 1L)
  expect_equal(as.character(err$error_type), "out_of_domain")
  expect_equal(err$person_id, "P1")
  expect_equal(err$round, 1L)
  expect_equal(err$item_id, "q12")
  expect_equal(err$response, "E")
  expect_match(err$action, "not counted as wrong")

  for (rule in c("zero", "prorate")) {
    a <- score_responses(with_invalid, spec, blank_rule = rule)
    b <- score_responses(with_wrong, spec, blank_rule = rule)
    expect_equal(a$n_invalid, 1L)
    expect_equal(a$n_valid, 11L)
    expect_equal(a$max_points, 11)            # q12 is out of the denominator
    expect_equal(a$score, 100 * 7 / 11)       # 63.6%: pass
    expect_true(a$pass)
    expect_equal(b$max_points, 12)
    expect_equal(b$score, 100 * 7 / 12)       # 58.3%: fail
    expect_false(b$pass)
  }
  expect_equal(nrow(error_report(with_wrong, spec)), 0L)
})

test_that("an invalid code is not treated as blank either", {
  rec <- make_record(n_right = 7, n_wrong = 4, rest = "E")
  out <- score_responses(rec, spec, blank_rule = "zero")
  expect_equal(out$n_blank, 0L)
  # a true blank stays in the zero-rule denominator, the invalid code does not
  blank <- score_responses(make_record(7, 4), spec, blank_rule = "zero")
  expect_equal(blank$max_points, 12)
  expect_equal(out$max_points, 11)
})

test_that("codes are not repaired silently", {
  rec <- make_record(n_right = 8, n_wrong = 4)
  rec$response[1:3] <- c("b", "4", "AB")     # lower case, a number, two letters
  v <- validate_responses(rec, spec)
  expect_equal(v$cells$status[1:3], rep("invalid", 3))
  expect_equal(v$errors$response, c("b", "4", "AB"))
  # surrounding spaces are the one thing that is trimmed
  rec$response[1:3] <- c(" B", "D ", " A ")
  expect_equal(nrow(error_report(rec, spec)), 0L)
  expect_equal(score_responses(rec, spec)$points, 8)
})

test_that("skipped by design is separate from blank and from invalid", {
  # NP on q11 and q12 is allowed; NP on q10 is not
  rec <- make_record(n_right = 6, n_wrong = 3, rest = "NP")
  v <- validate_responses(rec, spec)
  expect_equal(v$cells$status[10:12], c("invalid", "skipped", "skipped"))
  expect_equal(as.character(v$errors$error_type), "skip_not_allowed")
  expect_equal(v$errors$item_id, "q10")
  out <- score_responses(v, blank_rule = "zero")
  expect_equal(c(out$n_valid, out$n_blank, out$n_skipped, out$n_invalid), c(9L, 0L, 2L, 1L))
  expect_equal(out$max_points, 9)
  expect_equal(out$score, 100 * 6 / 9)
})

test_that("declared non-answer codes are blank, other codes are invalid", {
  # A scale scored by adding codes 0-3, with 7 = refused and 9 = don't know
  spec_sum <- scoring_spec(items = paste0("s", 1:9), valid_codes = 0:3,
                           blank_codes = c(refused = 7, dont_know = 9),
                           min_valid = 6, illustrative = TRUE)
  rec <- data.frame(person_id = 101, round = 1, item_id = paste0("s", 1:9),
                    response = c(1, 2, 0, 3, 7, 9, NA, 1, 5))
  v <- validate_responses(rec, spec_sum)
  expect_equal(v$cells$status,
               c("valid", "valid", "valid", "valid", "blank", "blank", "blank",
                 "valid", "invalid"))
  expect_equal(v$cells$detail[5:7], c("refused", "dont_know", "empty"))
  expect_equal(v$errors$response, "5")

  # 5 valid items: below min_valid = 6
  expect_false(score_responses(v)$scored)

  # with the 5 replaced by a valid 1: points 1+2+0+3+1+1 = 8 over 6 valid items
  rec$response[9] <- 1
  zero <- score_responses(rec, spec_sum, blank_rule = "zero")
  prorate <- score_responses(rec, spec_sum, blank_rule = "prorate")
  expect_equal(zero$points, 8)
  expect_equal(zero$max_points, 27)      # (6 valid + 3 blank) * 3
  expect_equal(prorate$max_points, 18)   # 6 valid * 3
  expect_equal(zero$score, 100 * 8 / 27)
  expect_equal(prorate$score, 100 * 8 / 18)
  expect_true(is.na(zero$pass))          # no pass mark in this specification
})

test_that("numeric and text codes are the same code", {
  spec_sum <- scoring_spec(items = c("s1", "s2"), valid_codes = 0:3, min_valid = 1)
  num <- data.frame(person_id = 1, round = 1, item_id = c("s1", "s2"), response = c(3, 2))
  chr <- transform(num, response = c("3", "2"))
  fac <- transform(num, response = factor(c("3", "2")))
  expect_equal(score_responses(num, spec_sum), score_responses(chr, spec_sum))
  expect_equal(score_responses(num, spec_sum), score_responses(fac, spec_sum))
  expect_equal(score_responses(num, spec_sum)$points, 5)
})
