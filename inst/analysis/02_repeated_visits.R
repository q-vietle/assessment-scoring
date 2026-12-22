# Two models of the same repeated yes/no outcome, with real dropout.
# Trial of two tablets for toenail infection (De Backer et al., 1998): 294 patients, up to 7 visits.
library(roundscore)
library(geepack)
library(lme4)
out <- file.path(Sys.getenv("ROUNDSCORE_OUT", "outputs"), "tables")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
utils::data("toenail", package = "HSAUR3")
d <- toenail
d$y <- as.integer(d$outcome != "none or mild")
d$id <- as.integer(as.character(d$patientID))
d <- d[order(d$id, d$visit), ]
d$new <- as.integer(d$treatment == "terbinafine")
stopifnot(!anyDuplicated(d[c("id", "visit")]), length(unique(d$id)) == 294)

g <- geeglm(y ~ time * new, id = id, data = d, family = binomial, corstr = "exchangeable")
m <- glmer(y ~ time * new + (1 | id), data = d, family = binomial, nAGQ = 25,
           control = glmerControl(optimizer = "bobyqa"))
stopifnot(g$geese$error == 0, !isSingular(m), is.null(m@optinfo$conv$lme4$messages))
sd_id <- sqrt(VarCorr(m)$id[1, 1])
est <- function(b, se, model) data.frame(model, term = names(b), estimate = b, se, odds_ratio = exp(b),
                                         low = exp(b - 1.96 * se), high = exp(b + 1.96 * se))
beta <- rbind(est(coef(g), sqrt(diag(vcov(g))), "GEE, population average"),
              est(fixef(m), sqrt(diag(as.matrix(vcov(m)))), "GLMM, one patient"))
beta$ratio_to_gee <- beta$estimate / rep(coef(g), 2)
write.csv(beta, file.path(out, "repeated_models.csv"), row.names = FALSE)

grid <- expand.grid(time = c(0, 3, 6, 12), new = 0:1)
x <- model.matrix(~ time * new, grid)
at_mean <- function(b) drop(x %*% b)
pred <- cbind(grid, gee = plogis(at_mean(coef(g))), glmm_typical_patient = plogis(at_mean(fixef(m))),
              glmm_averaged = marginal_prob(at_mean(fixef(m)), sd_id))
write.csv(pred, file.path(out, "repeated_predictions.csv"), row.names = FALSE)

# Who stops coming? A visit is "last" when the patient has no later record.
last <- ave(d$visit, d$id, FUN = max)
at_risk <- d[d$visit < 7, ]
at_risk$stops <- as.integer(at_risk$visit == last[d$visit < 7])
drop <- glm(stops ~ y + new + factor(visit), binomial, at_risk)
w <- summary(drop)$coefficients["y", ]
visits <- data.frame(visit = 1:7, patients = as.integer(table(factor(d$visit, 1:7))),
                     moderate_or_severe = as.numeric(tapply(d$y, factor(d$visit, 1:7), mean)))
write.csv(visits, file.path(out, "repeated_attendance.csv"), row.names = FALSE)
info <- data.frame(patients = 294, visits = nrow(d), attended_visit_7 = sum(d$visit == 7), random_intercept_sd = sd_id,
                   dropout_odds_ratio_if_infected = exp(w[1]), low = exp(w[1] - 1.96 * w[2]), high = exp(w[1] + 1.96 * w[2]))
write.csv(info, file.path(out, "repeated_dropout.csv"), row.names = FALSE)
print(beta, digits = 3); print(pred, digits = 3); print(visits, digits = 3); print(info, digits = 3)
