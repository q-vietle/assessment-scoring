# Draws every figure of README.md, and writes their numbers to
# outputs/readme_numbers.csv. Reads the tables written by inst/analysis/01_blank_rules.R.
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

# Numbers: every column of the tables behind the page, one per row, with the table it comes from.
tables <- c("blank_by_item_type", "blank_by_choice_score", "blank_expected_points", "timss_rules", "timss_summary")
numbers <- do.call(rbind, lapply(tables, function(name) {
  x <- read(name)
  is_key <- !vapply(x, is.numeric, logical(1)) | names(x) %in% "choice_right"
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
