# Fit a prespecified sequence of multilevel models.

suppressPackageStartupMessages({
  library(broom.mixed)
  library(dplyr)
  library(lme4)
  library(readr)
  library(tibble)
})

input_path <- "data/synthetic_longitudinal_outcomes.csv"
if (!file.exists(input_path)) {
  stop("Run R/01_generate_nested_data.R before fitting models.")
}

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
outcomes <- read_csv(input_path, show_col_types = FALSE) |>
  mutate(
    organization_id = factor(organization_id),
    person_id = factor(person_id),
    baseline_centered = baseline_score - mean(baseline_score)
  )

null_model <- lmer(
  outcome ~ 1 +
    (1 | organization_id) +
    (1 | person_id),
  data = outcomes,
  REML = FALSE
)

conditional_model <- lmer(
  outcome ~ time + program + baseline_centered + ses_z +
    multilingual +
    (1 | organization_id) +
    (1 | person_id),
  data = outcomes,
  REML = FALSE
)

growth_model <- lmer(
  outcome ~ time * program + baseline_centered + ses_z +
    multilingual +
    (1 + time | organization_id) +
    (1 | person_id),
  data = outcomes,
  REML = FALSE,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 200000)
  )
)

# A bridge model isolates the fixed interaction: the random effects and
# likelihood method are identical to the final model.
slope_model <- update(growth_model, . ~ . - time:program)

fixed_effects <- tidy(
  growth_model,
  effects = "fixed",
  conf.int = TRUE,
  conf.level = 0.95
) |>
  select(term, estimate, std.error, statistic, conf.low, conf.high) |>
  mutate(
    across(
      c(estimate, std.error, statistic, conf.low, conf.high),
      ~ round(.x, 3)
    )
  )

variance_raw <- as.data.frame(VarCorr(null_model))
total_variance <- sum(variance_raw$vcov)
variance_components <- variance_raw |>
  transmute(
    level = case_when(
      grp == "organization_id" ~ "Organization",
      grp == "person_id" ~ "Person",
      TRUE ~ "Observation"
    ),
    variance = vcov,
    share_of_total = vcov / total_variance
  ) |>
  mutate(across(c(variance, share_of_total), ~ round(.x, 3)))

# Keep full precision in the CSV. Derive deviance directly: the printed
# column name in anova.merMod has varied across lme4 versions.
models <- list(conditional_model = conditional_model,
               slope_model = slope_model, growth_model = growth_model)
stopifnot(all(vapply(models, function(fit) {
  !isREML(fit) && nobs(fit) == nrow(outcomes) &&
    is.null(fit@optinfo$conv$lme4$messages) && !isSingular(fit)
}, logical(1))))
model_comparison <- bind_rows(lapply(names(models), function(name) {
  fit <- models[[name]]
  ll <- logLik(fit)
  tibble(model = name, parameters = attr(ll, "df"), AIC = AIC(fit),
         BIC = BIC(fit), log_likelihood = as.numeric(ll),
         deviance = -2 * as.numeric(ll))
}))

# Slope variance is on the boundary under the null, and its correlation
# is then unidentified. Report changes in fit, not a naive chi-square test.
interaction_test <- anova(slope_model, growth_model, refit = FALSE)
model_comparison <- model_comparison |>
  mutate(
    change = c("Reference", "Random time slope and covariance", "Time by program"),
    delta_AIC = AIC - lag(AIC),
    chi_square = c(NA, NA, interaction_test$Chisq[2]),
    df = c(NA, NA, interaction_test$Df[2]),
    p_value = c(NA, NA, interaction_test[["Pr(>Chisq)"]][2])
  )

write_csv(fixed_effects, "outputs/fixed_effects.csv")
write_csv(variance_components, "outputs/variance_components.csv")
write_csv(model_comparison, "outputs/model_comparison.csv")
saveRDS(growth_model, "outputs/growth_model.rds")

print(fixed_effects)
print(variance_components)
