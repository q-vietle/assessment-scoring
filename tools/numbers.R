# Writes the numbers quoted in README.md to outputs/readme_numbers.csv and its console example to outputs/readme_example.txt.
# Reads the tables written by inst/analysis/01_blank_rules.R.
# From the package root, after tools/rebuild.R has installed the package: Rscript tools/numbers.R
stopifnot(file.exists("DESCRIPTION"))
library(roundscore)
read <- function(name) read.csv(file.path("outputs", "tables", paste0(name, ".csv")))
rows <- list()
note <- function(name, value, low = NA, high = NA, source) rows[[length(rows) + 1L]] <<- data.frame(name, value, low, high, source)
total <- read("timss_summary"); type <- read("blank_by_item_type"); who <- read("blank_by_choice_score")
worth <- read("blank_expected_points"); rules <- read("timss_rules"); shrink <- read("timss_gap_reduction")
note("students", total$students[1], source = "timss_summary")
note("students with at least six valid answers", total$scored[1], source = "timss_summary")
note("Australian students with fewer", total$too_few_answers_australia[1], source = "timss_summary")
note("students from Chinese Taipei with fewer", total$too_few_answers_chinese_taipei[1], source = "timss_summary")
note("blanks coded as not reached, %", 100 * total$not_reached_share_of_blanks[1], source = "timss_summary")
for (i in 1:2) note(paste0("students who move above 50%, ", total$rule[i]), total$crossing_50[i], source = "timss_summary")
for (i in which(type$item_type == "written answer")) note(paste0("written items left blank, %, ", type$country[i]), 100 * type$share_blank[i], source = "blank_by_item_type")
for (i in which(who$choice_right %in% c(0, 5))) note(sprintf("written items left blank, %%, %s, %d multiple-choice items right", who$country[i], who$choice_right[i]),
                                                      100 * who$blank[i], source = "blank_by_choice_score")
note("expected share of points on blank items, %, Australia", 100 * worth$expected_share_of_points[worth$country == "Australia"], source = "blank_expected_points")
note("share of points on answered written items, %, Australia", 100 * worth$share_when_answered[worth$country == "Australia"], source = "blank_expected_points")
for (i in seq_len(nrow(rules))) note(paste0("gap in points, ", rules$rule[i]), rules$gap[i], rules$low[i], rules$high[i], "timss_rules")
for (i in seq_len(nrow(shrink))) note(sprintf("reduction in the gap, %%, %s, %s", shrink$rule[i], shrink$students[i]),
                                      100 * shrink$gap_shrinks_by[i], 100 * shrink$low[i], 100 * shrink$high[i], "timss_gap_reduction")
numbers <- do.call(rbind, rows)
numbers[2:4] <- lapply(numbers[2:4], signif, 5)
write.csv(numbers, "outputs/readme_numbers.csv", row.names = FALSE)

# The console example in README.md
x <- example_responses()
spec <- example_spec()
writeLines(capture.output({
  print(error_report(x, spec))
  cat("\n")
  print(score_responses(x, spec, "zero")[c("person_id", "round", "n_valid", "n_blank", "points", "max_points", "score", "pass")], digits = 3)
  cat("\n")
  print(compare_blank_rules(x, spec)[c("round", "n_scored", "pass_pct_zero", "pass_pct_prorate", "n_changed")], digits = 3)
}), "outputs/readme_example.txt")
