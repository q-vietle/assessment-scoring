# Does the rule for unanswered items change a comparison of real test results?
library(roundscore)
source(system.file("analysis", "timss.R", package = "roundscore", mustWork = TRUE))
out <- file.path(Sys.getenv("ROUNDSCORE_OUT", "outputs"), "tables")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
t <- timss_data()
checked <- validate_responses(t$long, timss_spec())
stopifnot(nrow(checked$errors) == 0)
zero <- score_responses(checked, blank_rule = "zero")
pro <- score_responses(checked, blank_rule = "prorate")
country <- t$students$country[match(zero$person_id, t$students$person_id)]

cells <- checked$cells
cells$country <- t$students$country[match(cells$person_id, t$students$person_id)]
written <- !cells$item_id %in% names(timss_items$choice)
blank <- aggregate(cells$status == "blank", list(country = cells$country, item_type = ifelse(written, "written answer", "multiple choice")), mean)
names(blank)[3] <- "share_blank"
write.csv(blank, file.path(out, "blank_by_item_type.csv"), row.names = FALSE)

s <- zero$scored
one <- function(rule, z) {
  g <- split(z$score[s], country[s])
  tt <- t.test(g[["Chinese Taipei"]], g[["Australia"]])
  data.frame(rule, students_scored = sum(s), australia = mean(g$Australia), chinese_taipei = mean(g[["Chinese Taipei"]]),
             gap = diff(rev(unname(tt$estimate))), low = tt$conf.int[1], high = tt$conf.int[2],
             australia_at_50 = 100 * mean(z$pass[s & country == "Australia"]),
             chinese_taipei_at_50 = 100 * mean(z$pass[s & country == "Chinese Taipei"]))
}
rules <- rbind(one("zero", zero), one("prorate", pro))
write.csv(rules, file.path(out, "timss_rules.csv"), row.names = FALSE)

change <- pro$score[s] - zero$score[s]
shrink <- 1 - rules$gap[2] / rules$gap[1]
set.seed(20261221)
boot <- replicate(2000, {
  i <- unlist(lapply(split(which(s), country[s]), function(k) sample(k, replace = TRUE)))
  gap <- function(z) mean(z$score[i][country[i] == "Chinese Taipei"]) - mean(z$score[i][country[i] == "Australia"])
  1 - gap(pro) / gap(zero)
})
summary <- data.frame(students = nrow(zero), scored = sum(s), too_few_answers_australia = sum(!s & country == "Australia"),
                      too_few_answers_chinese_taipei = sum(!s & country == "Chinese Taipei"),
                      students_whose_score_changes = sum(change > 0), crossing_50 = sum(pro$pass[s] & !zero$pass[s]),
                      gap_shrinks_by = shrink, low = quantile(boot, .025), high = quantile(boot, .975))
write.csv(summary, file.path(out, "timss_summary.csv"), row.names = FALSE)
print(blank); print(rules, digits = 4); print(summary, digits = 3)
