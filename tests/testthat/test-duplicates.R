# Hand-calculated cases with duplicate records.

spec <- example_spec()

test_that("identical duplicates are collapsed and reported", {
  clean <- make_record(n_right = 8, n_wrong = 4)            # 8/12 = 66.7%
  dup <- rbind(clean, clean[c(3, 3, 10), ])                 # q03 three times, q10 twice
  expect_equal(score_responses(dup, spec), score_responses(clean, spec))
  expect_equal(validate_responses(dup, spec)$cells, validate_responses(clean, spec)$cells)

  err <- error_report(dup, spec)
  expect_equal(as.character(err$error_type), rep("duplicate_identical", 2))
  expect_equal(err$item_id, c("q03", "q10"))
  expect_equal(err$n_rows, c(3L, 2L))
  expect_equal(err$response, c("A", "B"))
})

test_that("a whole record entered twice scores once", {
  clean <- make_record(n_right = 9, n_wrong = 3)
  twice <- rbind(clean, clean)
  expect_equal(score_responses(twice, spec), score_responses(clean, spec))
  expect_equal(nrow(score_responses(twice, spec)), 1L)
  expect_equal(nrow(error_report(twice, spec)), 12L)
})

test_that("conflicting duplicates are not scored and not counted as wrong", {
  # 8 right, 4 wrong. q01 (answered correctly with B) appears again with A.
  clean <- make_record(n_right = 8, n_wrong = 4)
  extra <- data.frame(person_id = "P1", round = 1L, item_id = "q01", response = "A")
  out <- score_responses(rbind(clean, extra), spec)
  expect_equal(out$n_valid, 11L)
  expect_equal(out$n_invalid, 1L)
  expect_equal(out$points, 7)            # the correct B is not used either
  expect_equal(out$max_points, 11)       # q01 leaves the denominator
  expect_equal(out$score, 100 * 7 / 11)  # not 7/12 and not 8/12

  err <- error_report(rbind(clean, extra), spec)
  expect_equal(nrow(err), 1L)
  expect_equal(as.character(err$error_type), "duplicate_conflict")
  expect_equal(err$response, "A | B")
  expect_equal(err$n_rows, 2L)
})

test_that("an answer that conflicts with a blank is also a conflict", {
  clean <- make_record(n_right = 8, n_wrong = 4)
  extra <- data.frame(person_id = "P1", round = 1L, item_id = "q12",
                      response = NA_character_)
  v <- validate_responses(rbind(clean, extra), spec)
  expect_equal(v$cells$status[12], "invalid")
  expect_equal(v$errors$response, "<empty> | A")
  out <- score_responses(v)
  expect_equal(c(out$points, out$max_points), c(8, 11))
})
