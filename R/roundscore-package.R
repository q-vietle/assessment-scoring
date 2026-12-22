#' roundscore: score repeated assessments with explicit missing-response rules
#'
#' The package follows a written scoring specification. Start with
#' [scoring_spec()] or the illustrative [example_spec()], check the data with
#' [validate_responses()], list problems with [error_report()], score with
#' [score_responses()] and compare the two blank rules with
#' [compare_blank_rules()]. [marginal_prob()] averages a logistic
#' probability over a normal random intercept.
#'
#' The bundled assessment is an illustration and not a validated instrument.
#' `vignette("scoring", package = "roundscore")` applies it to real test results.
#'
#' @keywords internal
"_PACKAGE"
