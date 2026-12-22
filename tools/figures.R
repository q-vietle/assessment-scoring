# Draws every figure of README.md and inst/analysis/toenail_trial.md, and writes their numbers to
# outputs/readme_numbers.csv. Reads the tables written by inst/analysis/01_blank_rules.R and 02_repeated_visits.R.
# From the package root, after tools/rebuild.R has installed the package: Rscript tools/figures.R
stopifnot(file.exists("DESCRIPTION"))
library(ggplot2)
library(roundscore)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
read <- function(name) read.csv(file.path("outputs", "tables", paste0(name, ".csv")))
blue <- "#257de0"; orange <- "#f47230"; pale <- "#b9cfe8"; grey <- "#9a9a9a"; ink <- "#1a1a1a"
theme_set(theme_minimal(base_size = 12) + theme(
  panel.grid = element_blank(), plot.title = element_text(face = "bold", colour = ink, size = 14),
  plot.title.position = "plot", axis.line.x = element_line(colour = "#c4c4c4"), axis.title = element_text(colour = "#666666"),
  axis.text = element_text(colour = "#666666"), legend.position = "top", legend.justification = "left",
  legend.title = element_blank(), strip.text = element_text(hjust = 0, colour = ink), plot.margin = margin(8, 14, 6, 8)))
save <- function(plot, name, height) {
  ggsave(file.path("outputs", "figures", paste0(name, ".png")), plot, width = 8, height = height, dpi = 180, bg = "white")
}
countries <- scale_colour_manual(values = c(Australia = orange, "Chinese Taipei" = blue))
arms <- c("0" = "Itraconazole", "1" = "Terbinafine")
arm_colours <- c(Itraconazole = orange, Terbinafine = blue)
months <- c(0, 1, 2, 3, 6, 9, 12)   # planned month of visits 1 to 7

# README: who leaves written items blank
who <- read("blank_by_choice_score")
save(ggplot(who, aes(choice_right, 100 * blank, colour = country)) + geom_line(linewidth = 1) + geom_point(size = 3) + countries +
       scale_y_continuous(limits = c(0, 40), expand = c(0, 0)) +
       labs(title = "Blank written items by multiple-choice score", x = "Multiple-choice items right, out of 5",
            y = "Written items left blank (%)"), "who-blank-1", 3.7)

# README: average score under three rules
rules <- read("timss_rules")
rules$label <- factor(rules$rule, c("prorate", "expected points", "zero"), c("Left out", "Expected points", "Counted as wrong"))
ends <- rbind(data.frame(rules["label"], country = "Australia", score = rules$australia),
              data.frame(rules["label"], country = "Chinese Taipei", score = rules$chinese_taipei))
save(ggplot(rules, aes(y = label)) +
       geom_segment(aes(x = australia, xend = chinese_taipei, yend = label), linewidth = 2, colour = "#d6d6d6") +
       geom_point(data = ends, aes(x = score, colour = country), size = 4.5) +
       geom_text(data = ends, aes(x = score, label = sprintf("%.1f", score)), vjust = -1.2, colour = ink) +
       geom_text(aes(x = (australia + chinese_taipei) / 2, label = sprintf("gap %.1f", gap)), vjust = -0.8, colour = ink) +
       countries + scale_x_continuous(limits = c(30, 85), expand = c(0, 0)) +
       labs(title = "Average score by country under three rules for blank items", x = "Average score (%)", y = NULL), "rules-plot-1", 3)

# Trial page: every patient at every visit
utils::data("toenail", package = "HSAUR3")
d <- data.frame(id = as.integer(as.character(toenail$patientID)), visit = toenail$visit,
                bad = toenail$outcome != "none or mild", arm = ifelse(toenail$treatment == "terbinafine", arms[["1"]], arms[["0"]]))
wide <- tapply(d$bad, list(d$id, factor(d$visit, 1:7)), any)
rank <- do.call(order, c(lapply(1:7, function(v) -ifelse(is.na(wide[, v]), 0, wide[, v])), list(as.integer(rownames(wide)))))
d$row <- match(d$id, as.integer(rownames(wide))[rank])
d$row <- ave(d$row, d$arm, d$visit * 0, FUN = function(r) match(r, sort(unique(r))))
save(ggplot(d, aes(factor(visit), row, fill = ifelse(bad, "Moderate or severe", "None or mild"))) + geom_tile(width = 0.94, height = 1) +
       facet_wrap(~arm) + scale_y_reverse(expand = c(0, 0)) + scale_fill_manual(values = c("Moderate or severe" = orange, "None or mild" = "#dbe7f6")) +
       labs(title = "Infection at each visit, one row per patient", x = "Visit (white: no visit)", y = "Patients") +
       theme(axis.text.y = element_blank(), axis.line.x = element_blank()), "patients-1", 4.6)

# Trial page: observed shares and the GEE fit
arm <- read("repeated_by_arm"); arm$month <- months[arm$visit]; arm$arm <- arms[as.character(arm$new)]
fit <- read("repeated_predictions"); fit$arm <- arms[as.character(fit$new)]
save(ggplot(arm, aes(month, 100 * share, colour = arm)) + geom_line(data = fit, aes(time, 100 * gee), linetype = "dashed", linewidth = 0.8) +
       geom_line(linewidth = 1) + geom_point(size = 3) + scale_colour_manual(values = arm_colours) + scale_x_continuous(breaks = months) +
       scale_y_continuous(limits = c(0, 42), expand = c(0, 0)) +
       labs(title = "Observed share (solid) and GEE fit (dashed)", x = "Month", y = "Moderate or severe (%)"), "months-1", 3.6)

# Trial page: patients with a moderate or severe infection at the first visit
save(ggplot(arm, aes(month, 100 * share_if_moderate_or_severe_at_start, colour = arm)) + geom_line(linewidth = 1) + geom_point(size = 3) +
       scale_colour_manual(values = arm_colours) + scale_x_continuous(breaks = months) + scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
       labs(title = "Patients with a moderate or severe infection at the start", x = "Month", y = "Still moderate or severe (%)"), "started-1", 3.6)

# Numbers: every column of the tables behind the two pages, one per row, with the table it comes from.
tables <- c("blank_by_item_type", "blank_by_choice_score", "blank_expected_points", "timss_rules", "timss_summary",
            "repeated_models", "repeated_predictions", "repeated_by_arm", "repeated_dropout", "month12")
numbers <- do.call(rbind, lapply(tables, function(name) {
  x <- read(name)
  is_key <- !vapply(x, is.numeric, logical(1)) | names(x) %in% c("choice_right", "time", "new", "visit")
  key <- if (any(is_key)) do.call(paste, c(lapply(names(x)[is_key], function(k) paste0(k, "=", x[[k]])), sep = ", ")) else rep("", nrow(x))
  do.call(rbind, lapply(names(x)[!is_key], function(k) data.frame(table = name, row = key, number = k, value = x[[k]])))
}))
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
