suppressPackageStartupMessages(library(lme4))
model <- readRDS("outputs/growth_model.rds")
trajectory <- read.csv("outputs/adjusted_trajectories.csv")
organization <- read.csv("outputs/organization_effects.csv")
variance <- read.csv("outputs/variance_components.csv")
comparison <- read.csv("outputs/model_comparison.csv")
stopifnot(
  identical(names(comparison), c("model", "parameters", "AIC", "BIC",
    "log_likelihood", "deviance", "change", "delta_AIC", "chi_square", "df", "p_value")),
  identical(comparison$model, c("conditional_model", "slope_model", "growth_model")),
  all(comparison$parameters == c(9, 11, 12)),
  all(abs(comparison$deviance + 2 * comparison$log_likelihood) < 1e-7),
  all(abs(comparison$AIC - comparison$deviance - 2 * comparison$parameters) < 1e-7),
  all(abs(comparison$delta_AIC[-1] - diff(comparison$AIC)) < 1e-7),
  abs(comparison$deviance[3] + 2 * as.numeric(logLik(model))) < 1e-7,
  all(is.na(comparison[1:2, c("df", "chi_square", "p_value")])),
  comparison$df[3] == 1,
  abs(comparison$chi_square[3] - (comparison$deviance[2] - comparison$deviance[3])) < 1e-7,
  comparison$p_value[3] > 0,
  abs(log(comparison$p_value[3]) -
        pchisq(comparison$chi_square[3], 1, lower.tail = FALSE, log.p = TRUE)) < 1e-7
)
stopifnot(!isSingular(model), is.null(model@optinfo$conv$lme4$messages),
  abs(fixef(model)["time:program"] - 1.55) < .5,
  nrow(trajectory) == 6, all(is.finite(trajectory$standard_error)),
  all(trajectory$standard_error > 0),
  all(trajectory$lower_95 < trajectory$mean_outcome),
  all(trajectory$upper_95 > trajectory$mean_outcome),
  nrow(organization) == 80, all(organization$conditional_se > 0),
  all(organization$lower_95 < organization$random_intercept),
  abs(sum(variance$share_of_total) - 1) < .005)
cat("Multilevel convergence, uncertainty, and synthetic recovery checks passed.\n")
