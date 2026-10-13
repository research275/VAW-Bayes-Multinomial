# ==============================================================================
# PRIOR SENSITIVITY
# ==============================================================================
#
# Purpose:
#   Refit the model of 03_modeling.R with wider normal(0, 10) priors on the
#   regression coefficients and compare the odds ratios with those obtained
#   under the normal(0, 2.5) priors of the main analysis.
#
# Input:
#   results/model/brms_mcmc.rds        (from 03_modeling.R)
#   results/tables/odds_ratios.csv     (from 03_modeling.R)
#
# Output:
#   results/model/brms_mcmc_prior_sd10.rds
#   results/diagnostics/prior_sensitivity/
#
# ==============================================================================


## Load libraries required

library(dplyr)
library(tibble)
library(brms)
library(posterior)

source("scripts/utils.R")


## Settings

seed <- 2025
sensitivity_prior <- "normal(0, 10)"

dir.create("results/diagnostics/prior_sensitivity", showWarnings = FALSE, recursive = TRUE)

fit_main <- readRDS("results/model/brms_mcmc.rds")
or_main <- read.csv("results/tables/odds_ratios.csv", stringsAsFactors = FALSE)


## Refit with wider priors on the coefficients

outcome_dpars <- paste0("mu", colnames(fit_main$data$y)[-1])
priors_wide <- do.call(c, lapply(outcome_dpars, function(dp) {
  c(set_prior(sensitivity_prior, class = "b", dpar = dp),
    set_prior("student_t(3, 0, 2.5)", class = "Intercept", dpar = dp))
}))

fit_wide <- brm(
  fit_main$formula,
  data = fit_main$data,
  family = multinomial(),
  prior = priors_wide,
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  seed = seed,
  backend = "cmdstanr",
  metric = "dense_e",
  file = "results/model/brms_mcmc_prior_sd10",
  file_refit = "on_change"
)


## Convergence of the sensitivity fit

s <- summarise_draws(subset_draws(as_draws_df(fit_wide), variable = "^b_", regex = TRUE),
                     rhat = posterior::rhat, ess_bulk = posterior::ess_bulk,
                     ess_tail = posterior::ess_tail)
np <- nuts_params(fit_wide)
convergence_wide <- tibble(
  max_rhat = max(s$rhat),
  min_ess_bulk = min(s$ess_bulk),
  min_ess_tail = min(s$ess_tail),
  divergent_transitions = sum(np$Value[np$Parameter == "divergent__"]),
  max_treedepth_hits = sum(np$Value[np$Parameter == "treedepth__"] >= 10)
)
print(convergence_wide)


## Comparison of the odds ratios

fe_wide <- fixef(fit_wide, probs = c(0.025, 0.975))
comparison <- or_main %>%
  select(parameter, outcome, label, prior_driven, log_odds, or, or_lower, or_upper) %>%
  mutate(
    log_odds_wide = fe_wide[parameter, "Estimate"],
    or_wide = exp(log_odds_wide),
    or_lower_wide = exp(fe_wide[parameter, "Q2.5"]),
    or_upper_wide = exp(fe_wide[parameter, "Q97.5"]),
    abs_diff_log_odds = abs(log_odds_wide - log_odds),
    relative_or_change = or_wide / or - 1
  )
write.csv(comparison, "results/diagnostics/prior_sensitivity/or_comparison.csv",
          row.names = FALSE)

sensitivity_summary <- comparison %>%
  group_by(prior_driven) %>%
  summarise(parameters = n(),
            max_abs_diff_log_odds = max(abs_diff_log_odds),
            max_abs_relative_or_change = max(abs(relative_or_change))) %>%
  bind_cols(convergence_wide[rep(1, length(unique(comparison$prior_driven))), ])
print(sensitivity_summary)
write.csv(sensitivity_summary, "results/diagnostics/prior_sensitivity/summary.csv",
          row.names = FALSE)

# Coefficients determined mainly by the prior, under both priors
print(comparison %>%
        filter(prior_driven) %>%
        select(parameter, or, or_wide))
