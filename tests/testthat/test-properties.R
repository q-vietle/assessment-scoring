# Properties that must hold for any data, checked on every possible split of the
# 12 items into right, wrong and blank, and a test with injected errors.

spec <- example_spec()

test_that("the two rules are ordered and agree when nothing is blank", {
  v <- validate_responses(all_patterns()$data, spec)
  zero <- score_responses(v, blank_rule = "zero")
  prorate <- score_responses(v, blank_rule = "prorate")
  expect_identical(zero$scored, prorate$scored)
  s <- zero$scored
  expect_true(all(prorate$score[s] >= zero$score[s]))
  expect_true(all(prorate$pass[s] | !zero$pass[s]))    # pass(zero) implies pass(prorate)
  none_blank <- s & zero$n_blank == 0L
  expect_gt(sum(none_blank), 0)
  expect_identical(zero$score[none_blank], prorate$score[none_blank])
})

test_that("scores match direct arithmetic for every split of 12 items", {
  p <- all_patterns()
  zero <- score_responses(p$data, spec, blank_rule = "zero")
  prorate <- score_responses(p$data, spec, blank_rule = "prorate")
  n_valid <- p$counts$right + p$counts$wrong
  expect_equal(nrow(zero), 91L)                        # choose(14, 2) splits
  expect_equal(zero$n_valid, n_valid)
  expect_identical(zero$scored, n_valid >= 8)
  s <- zero$scored
  expect_equal(zero$score[s], 100 * p$counts$right[s] / 12)
  expect_equal(prorate$score[s], 100 * p$counts$right[s] / n_valid[s])
  expect_identical(zero$pass[s], p$counts$right[s] * 5 >= 12 * 3)
  expect_identical(prorate$pass[s], p$counts$right[s] * 5 >= n_valid[s] * 3)
  expect_equal(nrow(error_report(p$data, spec)), 0L)
})

test_that("injected errors are found exactly, and nothing else changes", {
  set.seed(42)
  base <- all_patterns()$data
  clean_scores <- score_responses(base, spec)
  answered <- which(base$response %in% spec$valid_codes)
  hit <- sample(answered, 45)
  bad_code <- hit[1:20]        # replaced by an out-of-domain code
  dup_same <- hit[21:35]       # row repeated unchanged
  dup_diff <- hit[36:45]       # row repeated with a different valid code

  dirty <- base
  dirty$response[bad_code] <- sample(c("E", "X", "9", "a"), 20, replace = TRUE)
  other <- ifelse(base$response[dup_diff] == "A", "B", "A")
  dirty <- rbind(dirty, base[dup_same, ],
                 transform(base[dup_diff, ], response = other))
  dirty <- dirty[sample(nrow(dirty)), ]

  err <- error_report(dirty, spec)
  id <- function(d) paste(d$person_id, d$round, d$item_id)
  found <- split(id(err), as.character(err$error_type))
  expect_setequal(names(found),
                  c("out_of_domain", "duplicate_identical", "duplicate_conflict"))
  expect_setequal(found$out_of_domain, id(base[bad_code, ]))
  expect_setequal(found$duplicate_identical, id(base[dup_same, ]))
  expect_setequal(found$duplicate_conflict, id(base[dup_diff, ]))
  expect_equal(nrow(err), 45L)

  dirty_scores <- score_responses(dirty, spec)
  # same persons and person-rounds as before
  expect_identical(dirty_scores[c("person_id", "round")], clean_scores[c("person_id", "round")])
  # each unusable item lowers the valid count by one and is never a blank
  rec_id <- paste(clean_scores$person_id, clean_scores$round)
  n_lost <- as.integer(table(factor(
    paste(base$person_id[c(bad_code, dup_diff)], base$round[c(bad_code, dup_diff)]),
    levels = rec_id
  )))
  expect_equal(dirty_scores$n_invalid, n_lost)
  expect_equal(dirty_scores$n_valid, clean_scores$n_valid - n_lost)
  expect_equal(dirty_scores$n_blank, clean_scores$n_blank)
  # records that were not touched keep their score
  untouched <- n_lost == 0L
  expect_identical(dirty_scores[untouched, ], clean_scores[untouched, ])
})
