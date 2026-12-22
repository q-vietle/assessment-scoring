# From the package root: Rscript tools/rebuild.R
# Installs the package and what it needs into a project library, runs the tests and rebuilds every table and figure.
stopifnot(file.exists("DESCRIPTION"))
lib <- file.path(normalizePath("_tmp", mustWork = FALSE), "analysis-library")
dir.create(lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(lib, .libPaths()))
deps <- c("geepack", "lme4", "TAM", "HSAUR3", "markdown", "knitr", "testthat", "ggplot2")
missing <- setdiff(deps, rownames(installed.packages()))
if (length(missing)) install.packages(missing, lib = lib, repos = "https://cloud.r-project.org")
exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
stopifnot(system2(exe, c("CMD", "INSTALL", "-l", shQuote(lib), ".")) == 0)
library(roundscore, lib.loc = lib)
testthat::test_dir("tests/testthat", package = "roundscore", reporter = "summary", stop_on_failure = TRUE)
for (f in c("01_blank_rules.R", "02_repeated_visits.R")) {
  sys.source(system.file("analysis", f, package = "roundscore", mustWork = TRUE), envir = new.env(parent = globalenv()))
}
source("tools/figures.R")
