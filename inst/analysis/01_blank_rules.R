# Does the rule for unanswered items change a comparison of real test results?
library(roundscore)
source(system.file("analysis", "timss.R", package = "roundscore", mustWork = TRUE))
out <- file.path(Sys.getenv("ROUNDSCORE_OUT", "outputs"), "tables")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE)

t <- timss_data()
checked <- validate_responses(t$long, timss_spec())
stopifnot(nrow(checked$errors) == 0)
zero <- score_responses(checked, blank_rule = "zero")
pro <- score_responses(checked, blank_rule = "prorate")
country <- t$students$country[match(zero$person_id, t$students$person_id)]

cells <- checked$cells
cells$country <- t$students$country[match(cells$person_id, t$students$person_id)]
cells$written <- !cells$item_id %in% names(timss_items$choice)
blank <- aggregate(cells$status == "blank", list(country = cells$country, item_type = ifelse(cells$written, "written answer", "multiple choice")), mean)
names(blank)[3] <- "share_blank"
save_table(blank, "blank_by_item_type")

# Who leaves written items blank? Students are grouped by multiple-choice items right (0 to 5).
choice_right <- tapply(ifelse(!cells$written & cells$status == "valid", cells$points, 0), cells$person_id, sum)
cells$choice_right <- as.integer(choice_right[as.character(cells$person_id)])
written <- cells[cells$written, ]
who <- aggregate(cbind(blank = written$status == "blank", not_reached = written$response == "6"),
                 written[c("country", "choice_right")], mean)
who$students <- aggregate(person_id ~ country + choice_right, written, function(p) length(unique(p)))$person_id
save_table(who[order(who$country, who$choice_right), ], "blank_by_choice_score")

# What might a blank written item have earned? The estimate is the mean share of points of students from the
# same country, with the same number of multiple-choice items right, who did answer that item. It assumes that
# the two groups would do equally well, and it leaves blank multiple-choice items at zero.
answered <- written[written$status == "valid", ]
answered$share <- answered$points / answered$max_points
by_cell <- aggregate(share ~ country + choice_right + item_id, answered, mean)
blanks <- merge(written[written$status == "blank", ], by_cell, all.x = TRUE)
stopifnot(!anyNA(blanks$share))
expected <- zero
extra <- tapply(blanks$share * blanks$max_points, blanks$person_id, sum)
add <- as.numeric(extra[as.character(zero$person_id)])
expected$points <- zero$points + ifelse(is.na(add), 0, add)
expected$score <- ifelse(zero$scored, 100 * expected$points / zero$max_points, NA)
expected$pass <- expected$score >= 50
worth <- data.frame(country = sort(unique(answered$country)))
worth$blank_items <- as.integer(table(blanks$country))
worth$expected_share_of_points <- as.numeric(tapply(blanks$share, blanks$country, mean))
worth$share_when_answered <- as.numeric(tapply(answered$share, answered$country, mean))
save_table(worth, "blank_expected_points")

s <- zero$scored
one <- function(rule, z) {
  g <- split(z$score[s], country[s])
  tt <- t.test(g[["Chinese Taipei"]], g[["Australia"]])
  data.frame(rule, students_scored = sum(s), australia = mean(g$Australia), chinese_taipei = mean(g[["Chinese Taipei"]]),
             gap = diff(rev(unname(tt$estimate))), low = tt$conf.int[1], high = tt$conf.int[2],
             australia_at_50 = 100 * mean(z$pass[s & country == "Australia"]),
             chinese_taipei_at_50 = 100 * mean(z$pass[s & country == "Chinese Taipei"]))
}
rules <- rbind(one("zero", zero), one("expected points", expected), one("prorate", pro))
save_table(rules, "timss_rules")

# How much smaller is the gap under each alternative? Bootstrap of students within country. The expected points are
# estimated again in every sample, so the interval includes their uncertainty. The second set keeps the students with
# fewer than six valid answers, who leave the most items blank.
items <- length(t$items)
as_items <- function(v) matrix(v, nrow = items)      # one column per student, in the order of `zero`
status <- as_items(cells$status); most <- as_items(cells$max_points)
points <- as_items(ifelse(cells$status == "valid", cells$points, 0))
is_written <- as_items(cells$written)[, 1]
right <- colSums(points[!is_written, ])
reductions <- function(i, keep) {
  p <- points[, i]; ok <- status[, i] == "valid"; country_i <- country[i]; cell <- paste(country_i, right[i])
  filled <- p
  for (k in which(is_written)) {
    b <- status[k, i] == "blank"; value <- ifelse(ok[k, ], p[k, ], NA)
    by_group <- tapply(value, cell, mean, na.rm = TRUE)[cell[b]]
    # A bootstrap sample can lack answers from a small group. The mean of the country stands in there.
    by_country <- tapply(value, country_i, mean, na.rm = TRUE)[country_i[b]]
    filled[k, b] <- ifelse(is.na(by_group), by_country, by_group)
  }
  gap <- function(score) {
    score <- score[keep[i]]; from <- country_i[keep[i]]
    mean(score[from == "Chinese Taipei"], na.rm = TRUE) - mean(score[from == "Australia"], na.rm = TRUE)
  }
  zero_gap <- gap(colSums(p) / colSums(most[, i]))
  c(prorate = 1 - gap(colSums(p) / colSums(most[, i] * ok)) / zero_gap, expected = 1 - gap(colSums(filled) / colSums(most[, i])) / zero_gap)
}
everyone <- seq_along(country); all_kept <- rep(TRUE, length(country))
point <- reductions(everyone, s)
stopifnot(all.equal(unname(point), 1 - c(rules$gap[3], rules$gap[2]) / rules$gap[1]))
set.seed(20261221)
boot <- replicate(2000, {
  i <- unlist(lapply(split(everyone, country), function(k) sample(k, replace = TRUE)))
  c(reductions(i, s), reductions(i, all_kept))
})
shrink <- data.frame(students = rep(c("at least six valid answers", "all students"), each = 2), n = rep(c(sum(s), length(s)), each = 2),
                     rule = c("prorate", "expected points"), gap_shrinks_by = c(point, reductions(everyone, all_kept)),
                     low = apply(boot, 1, quantile, .025), high = apply(boot, 1, quantile, .975))
save_table(shrink, "timss_gap_reduction")
summary <- data.frame(students = nrow(zero), scored = sum(s), too_few_answers_australia = sum(!s & country == "Australia"),
                      too_few_answers_chinese_taipei = sum(!s & country == "Chinese Taipei"),
                      not_reached_share_of_blanks = mean(cells$response[cells$status == "blank"] == "6"),
                      rule = c("prorate", "expected points"),
                      students_whose_score_changes = c(sum(pro$score[s] > zero$score[s]), sum(expected$score[s] > zero$score[s])),
                      crossing_50 = c(sum(pro$pass[s] & !zero$pass[s]), sum(expected$pass[s] & !zero$pass[s])))
save_table(summary, "timss_summary")
print(blank); print(who, digits = 3); print(worth, digits = 3); print(rules, digits = 4); print(shrink, digits = 3); print(summary, digits = 3)
