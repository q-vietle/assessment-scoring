# Records with every item missing, and items with no record at all.

spec <- example_spec()

test_that("a record with every item blank is not scored and gives no NaN", {
  for (blank in list(NA_character_, "", "   ")) {
    rec <- make_record(n_right = 0, n_wrong = 0, rest = blank[[1]])
    for (rule in c("zero", "prorate")) {
      out <- score_responses(rec, spec, blank_rule = rule)
      expect_equal(nrow(out), 1L)
      expect_equal(out$n_valid, 0L)
      expect_equal(out$n_blank, 12L)
      expect_equal(out$points, 0)
      expect_false(out$scored)
      expect_identical(out$score, NA_real_)
      expect_false(is.nan(out$score))
      expect_true(is.na(out$pass))
      expect_equal(out$reason, "below_min_valid")
    }
    expect_equal(nrow(error_report(rec, spec)), 0L)
  }
})

test_that("an all-NA logical response column is read as blank", {
  rec <- make_record(n_right = 0, n_wrong = 0)
  rec$response <- NA
  expect_equal(score_responses(rec, spec)$n_blank, 12L)
})

test_that("a record with every item unusable is not scored", {
  rec <- make_record(n_right = 0, n_wrong = 0, rest = "X")
  out <- score_responses(rec, spec)
  expect_equal(out$n_invalid, 12L)
  expect_false(out$scored)
  expect_equal(nrow(error_report(rec, spec)), 12L)
})

test_that("an item with no row is reported and left out of the score", {
  # 9 right, 3 wrong, then the three wrong rows are lost: 9 of 9
  rec <- make_record(n_right = 9, n_wrong = 3)[1:9, ]
  out <- score_responses(rec, spec, blank_rule = "zero")
  expect_equal(out$n_valid, 9L)
  expect_equal(out$n_no_record, 3L)
  expect_equal(out$n_blank, 0L)
  expect_equal(out$max_points, 9)   # a lost row is not a blank answer
  expect_equal(out$score, 100)

  err <- error_report(rec, spec)
  expect_equal(as.character(err$error_type), rep("missing_record", 3))
  expect_equal(err$item_id, c("q10", "q11", "q12"))
  expect_equal(err$n_rows, c(0L, 0L, 0L))
})

test_that("input with no rows gives empty results", {
  empty <- make_record(8, 4)[0, ]
  v <- validate_responses(empty, spec)
  expect_equal(nrow(v$cells), 0L)
  expect_equal(nrow(v$errors), 0L)
  expect_equal(nrow(score_responses(v)), 0L)
  expect_equal(nrow(compare_blank_rules(v)), 0L)
})

test_that("rows without identifiers or with unknown items are dropped and listed", {
  rec <- make_record(n_right = 8, n_wrong = 4)
  bad <- data.frame(
    person_id = c(NA, "P1", "P1"), round = c(1L, NA, 1L),
    item_id = c("q01", "q02", "q99"), response = c("B", "D", "A")
  )
  out <- score_responses(rbind(rec, bad), spec)
  expect_equal(out, score_responses(rec, spec))
  err <- error_report(rbind(rec, bad), spec)
  expect_equal(sort(as.character(err$error_type)),
               c("missing_id", "missing_id", "unknown_item"))
  expect_equal(err$item_id[err$error_type == "unknown_item"], "q99")
})
