# ==============================================================================
# DIAGNOSTICS OF THE FIRST-SUBMISSION ADVI FIT
# ==============================================================================
#
# Purpose:
#   Document why the full-rank ADVI approximation used in the first submission
#   was replaced by MCMC (03_modeling.R):
#     1. Pareto k-hat diagnostic of the ADVI approximation (Yao et al., 2018)
#     2. Stability of the ADVI estimates across random seeds
#     3. Comparison of the ADVI coefficients with the MCMC posterior
#     4. Posterior predictive check by type of perpetrator
#     5. MCMC under the original flat priors
#
# Input:
#   results/model/brms_total_fullrank.rds     ADVI fit of the first submission
#   results/model/brms_mcmc.rds               MCMC fit (03_modeling.R)
#   results/model/brms_mcmc_flat_priors.rds   MCMC fit with flat priors
#                                             (fitted here if absent and
#                                             fit_flat_priors = TRUE; ~1.5 h)
#   results/model/advi_refit_seed2025_fixef.rds
#                                             Coefficients of the ADVI fit
#                                             refitted with another seed
#                                             (refitted here if absent)
#
# Output:
#   results/diagnostics/advi/
#
# ==============================================================================


## Load libraries required

library(dplyr)
library(tidyr)
library(tibble)
library(brms)
library(posterior)
library(loo)

source("scripts/utils.R")


## Settings

seed <- 2025
fit_flat_priors <- FALSE

dir.create("results/diagnostics/advi", showWarnings = FALSE, recursive = TRUE)

fit_advi <- readRDS("results/model/brms_total_fullrank.rds")
fit_mcmc <- readRDS("results/model/brms_mcmc.rds")

if (levels(fit_mcmc$data$type_of_perpetrator)[1] != "ActorInConflict") {
  stop("The comparison requires the MCMC model with 'ActorInConflict' as the ",
       "reference perpetrator category, as in the ADVI fit.")
}

# Correspondence between the ADVI coding (Spanish variable names, numeric
# outcome categories) and the MCMC coding
advi_outcomes <- c("2" = "Domestic", "3" = "Sexual", "4" = "Sociopolitical")
advi_variables <- c(
  ciclo_vital                       = "life_cycle_stage",
  agresor_group                     = "type_of_perpetrator",
  dia_del_hecho                     = "day_of_event",
  escolaridad                       = "education_level",
  rango_de_hora_del_hecho_x_3_horas = "time_of_the_event",
  escenario_del_hecho               = "setting_of_event",
  zona_del_hecho                    = "geographical_area"
)
advi_levels <- c(
  Jovenes = "Youth", "Niñasyadolescentes" = "GirlsAdolescents",
  Conocido = "KnownIndividual", ExMpareja = "ExPartner",
  Familiar = "FamilyMember", Pareja = "Partner",
  semana = "Weekday",
  "Educacióninicialyeducaciónpreescolar" = "Preschool",
  "Educaciónsuperior" = "Higher", Sinescolaridad = "NoEducation",
  Madrugada = "EarlyMorning", Noche = "Night",
  vivienda = "Household",
  "Centropobladocorregimientoinspeccióndepolicíaycaserío" = "SmallTown",
  Parteruralveredaycampo = "Rural"
)
# "Sin información" appears in three predictors
advi_missing_levels <- c(escolaridad = "EducationNA",
                         rango_de_hora_del_hecho_x_3_horas = "TimeNA",
                         zona_del_hecho = "AreaNA")

advi_to_mcmc <- function(advi_name) {
  outcome <- advi_outcomes[sub("^mu(\\d)_.*$", "\\1", advi_name)]
  term <- sub("^mu\\d_", "", advi_name)
  if (term == "Intercept") return(paste0("mu", outcome, "_Intercept"))
  v <- names(advi_variables)[startsWith(term, names(advi_variables))][1]
  lev <- substring(term, nchar(v) + 1)
  code <- if (lev == "Sininformación") advi_missing_levels[[v]] else advi_levels[[lev]]
  paste0("mu", outcome, "_", advi_variables[[v]], code)
}


## Training data of the ADVI fit, as covariate-pattern counts

advi_predictors <- setdiff(names(fit_advi$data), "def_naturaleza")
advi_counts <- fit_advi$data %>%
  mutate(across(everything(), as.character)) %>%
  count(across(all_of(advi_predictors)), def_naturaleza) %>%
  pivot_wider(names_from = def_naturaleza, values_from = n,
              values_fill = 0, names_prefix = "y") %>%
  as.data.frame()
Y <- as.matrix(advi_counts[paste0("y", 1:4)])
advi_patterns <- advi_counts[advi_predictors]

# Predicted probabilities for each pattern (draws x patterns x categories)
advi_epred <- posterior_epred(fit_advi, newdata = advi_patterns)


## 1. Pareto k-hat of the ADVI approximation

# Log posterior (up to a constant) of each ADVI draw: multinomial
# log-likelihood of the pattern counts plus the log prior (flat priors
# contribute zero), against the log density of the approximation
advi_draws <- as_draws_df(fit_advi)
log_lik <- sapply(seq_len(dim(advi_epred)[1]),
                  function(s) sum(Y * log(advi_epred[s, , ])))
log_ratio <- log_lik + advi_draws$lprior - advi_draws$lp_approx__
khat <- suppressWarnings(pareto_k_values(psis(log_ratio, r_eff = NA)))
message("Pareto k-hat of the ADVI approximation: ", khat)


## 2. Stability across random seeds

seed_file <- "results/model/advi_refit_seed2025_fixef.rds"
if (!file.exists(seed_file)) {
  fit_advi_seed <- brm(fit_advi$formula, data = fit_advi$data,
                       family = categorical(), prior = fit_advi$prior,
                       algorithm = "fullrank", backend = "cmdstanr",
                       seed = seed, refresh = 0)
  fe_seed <- as.data.frame(fixef(fit_advi_seed)) %>%
    rownames_to_column("parameter")
  saveRDS(fe_seed, seed_file)
}
fe_seed <- readRDS(seed_file)


## 3. Comparison with the MCMC posterior

summarise_fixef <- function(fe, prefix) {
  as.data.frame(fe) %>%
    rownames_to_column("parameter") %>%
    select(parameter, Estimate, Est.Error, Q2.5, Q97.5) %>%
    rename_with(~ paste0(prefix, "_", .x), -parameter)
}

advi_fe <- summarise_fixef(fixef(fit_advi), "advi") %>%
  left_join(rename(fe_seed, advi_seed_Estimate = Estimate) %>%
              select(parameter, advi_seed_Estimate), by = "parameter") %>%
  mutate(parameter = vapply(parameter, advi_to_mcmc, character(1)))

or_mcmc <- read.csv("results/tables/odds_ratios.csv", stringsAsFactors = FALSE) %>%
  select(parameter, prior_driven)

comparison <- summarise_fixef(fixef(fit_mcmc, probs = c(0.025, 0.975)), "mcmc") %>%
  inner_join(advi_fe, by = "parameter") %>%
  left_join(or_mcmc, by = "parameter") %>%
  mutate(
    or_advi = exp(advi_Estimate),
    or_advi_other_seed = exp(advi_seed_Estimate),
    or_mcmc = exp(mcmc_Estimate),
    # Difference in posterior means, in MCMC posterior standard deviations
    std_mean_diff = (advi_Estimate - mcmc_Estimate) / mcmc_Est.Error,
    # Ratio of posterior standard deviations (> 1: ADVI wider than MCMC)
    sd_ratio = advi_Est.Error / mcmc_Est.Error,
    conclusion_advi = case_when(advi_Q2.5 > 0 ~ "OR > 1", advi_Q97.5 < 0 ~ "OR < 1",
                                TRUE ~ "includes 1"),
    conclusion_mcmc = case_when(mcmc_Q2.5 > 0 ~ "OR > 1", mcmc_Q97.5 < 0 ~ "OR < 1",
                                TRUE ~ "includes 1")
  )
stopifnot(nrow(comparison) == nrow(fixef(fit_mcmc)))
write.csv(comparison, "results/diagnostics/advi/advi_vs_mcmc_coefficients.csv",
          row.names = FALSE)

# Coefficients identified by the data (slopes not involving a zero cell)
identified <- comparison %>%
  filter(!prior_driven, !grepl("Intercept", parameter))


## 4. Posterior predictive check by type of perpetrator (ADVI)

perpetrator <- advi_patterns$agresor_group
obs <- rowsum(Y, perpetrator)
expected <- vapply(seq_len(dim(advi_epred)[1]), function(s) {
  e <- rowsum(advi_epred[s, , ] * rowSums(Y), perpetrator)
  e / rowSums(e)
}, matrix(0, nrow(obs), 4))

ppc_advi <- tibble(
  perpetrator = rep(rownames(obs), times = 4),
  type_of_violence = rep(c("Interpersonal", "Domestic", "Sexual", "Sociopolitical"),
                         each = nrow(obs)),
  observed = as.vector(obs / rowSums(obs)),
  predicted = as.vector(apply(expected, c(1, 2), mean)),
  lower = as.vector(apply(expected, c(1, 2), quantile, 0.025)),
  upper = as.vector(apply(expected, c(1, 2), quantile, 0.975))
) %>%
  mutate(inside = observed >= lower & observed <= upper)
write.csv(ppc_advi, "results/diagnostics/advi/ppc_perpetrator_advi.csv", row.names = FALSE)


## 5. MCMC under the original flat priors

flat_file <- "results/model/brms_mcmc_flat_priors.rds"
if (!file.exists(flat_file) && fit_flat_priors) {
  brm(fit_mcmc$formula, data = fit_mcmc$data, family = multinomial(),
      chains = 4, cores = 4, iter = 2000, seed = seed, backend = "cmdstanr",
      file = sub("\\.rds$", "", flat_file))
}

flat_summary <- tibble(max_rhat = NA_real_, min_ess_bulk = NA_real_,
                       max_treedepth_hits = NA_real_)
if (file.exists(flat_file)) {
  fit_flat <- readRDS(flat_file)
  s <- summarise_draws(subset_draws(as_draws_df(fit_flat), variable = "^b_", regex = TRUE),
                       rhat = posterior::rhat, ess_bulk = posterior::ess_bulk)
  np <- nuts_params(fit_flat)
  flat_summary <- tibble(
    max_rhat = max(s$rhat),
    min_ess_bulk = min(s$ess_bulk),
    max_treedepth_hits = sum(np$Value[np$Parameter == "treedepth__"] >= 10),
    transitions = sum(np$Parameter == "treedepth__")
  )
}


## Summary

summary_table <- tibble(
  pareto_khat_advi = khat,
  advi_seed_max_abs_diff_logodds = max(abs(comparison$advi_Estimate -
                                             comparison$advi_seed_Estimate)),
  identified_coefficients = nrow(identified),
  max_abs_std_mean_diff = max(abs(identified$std_mean_diff)),
  median_abs_std_mean_diff = median(abs(identified$std_mean_diff)),
  min_sd_ratio = min(identified$sd_ratio),
  median_sd_ratio = median(identified$sd_ratio),
  max_sd_ratio = max(identified$sd_ratio),
  same_conclusion = sum(identified$conclusion_advi == identified$conclusion_mcmc),
  ppc_advi_cells_inside = sum(ppc_advi$inside),
  ppc_advi_cells = nrow(ppc_advi),
  flat_mcmc_max_rhat = flat_summary$max_rhat,
  flat_mcmc_min_ess_bulk = flat_summary$min_ess_bulk,
  flat_mcmc_treedepth_hits = flat_summary$max_treedepth_hits
)
print(t(summary_table))
write.csv(summary_table, "results/diagnostics/advi/advi_diagnostics_summary.csv",
          row.names = FALSE)
