# Helpers that build hand-checkable records for the illustrative assessment.
# Answer key of example_spec(): B D A C A B D C B A D C

items12 <- sprintf("q%02d", 1:12)
key12 <- c("B", "D", "A", "C", "A", "B", "D", "C", "B", "A", "D", "C")

# A code that is valid but never the key of the item.
wrong_for <- function(key) ifelse(key == "A", "B", "A")

# One person-round in which the first `n_right` items are answered
# correctly, the next `n_wrong` items wrongly, and the remaining items carry
# `rest` (blank by default).
make_record <- function(n_right, n_wrong, rest = NA_character_,
                        person = "P1", round = 1L) {
  n_rest <- 12L - n_right - n_wrong
  stopifnot(n_rest >= 0L)
  response <- c(
    key12[seq_len(n_right)],
    wrong_for(key12[n_right + seq_len(n_wrong)]),
    rep(rest, length.out = n_rest)
  )
  data.frame(person_id = person, round = round, item_id = items12,
             response = response, stringsAsFactors = FALSE)
}

shuffle <- function(data, seed) {
  set.seed(seed)
  data[sample(nrow(data)), , drop = FALSE]
}

# One record for each way to split 12 items into right, wrong and blank.
all_patterns <- function() {
  counts <- expand.grid(right = 0:12, wrong = 0:12)
  counts <- counts[counts$right + counts$wrong <= 12, ]
  data <- do.call(rbind, lapply(seq_len(nrow(counts)), function(i) {
    make_record(counts$right[i], counts$wrong[i], person = i)
  }))
  list(counts = counts, data = data)
}
