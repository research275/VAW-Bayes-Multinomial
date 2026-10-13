# ==============================================================================
# BAYESIAN MULTINOMIAL LOGISTIC REGRESSION MODEL (MCMC)
# ==============================================================================
#
# Purpose:
#   Fit the Bayesian multinomial logistic regression model by MCMC, check its
#   convergence and fit, and evaluate its predictive performance.
#
# Input:
#   data/processed/non_fatal_data_model.csv  (from 01_data_procesing.R)
#   data/processed/train_split.rds           (70/30 training/testing partition)
#
# Output:
#   results/model/brms_mcmc.rds                fitted model
#   results/diagnostics/mcmc/                  separation check, convergence
#                                              diagnostics, trace plots and
#                                              posterior predictive checks
#   results/tables/                            odds ratios (Table 2 and
#                                              supplementary table) and
#                                              predictive evaluation (Table 3)
#   results/figures/                           ROC curves and confusion matrix
#
# Model:
#   - Multinomial logit with interpersonal violence as the reference category.
#   - All predictors are categorical, so the training records are summarized by
#     the number of cases of each type of violence within each covariate
#     pattern. These counts are sufficient statistics: the multinomial model
#     fitted to them has the same likelihood as the categorical model fitted to
#     the 473,086 individual records, which makes MCMC feasible.
#   - Weakly informative priors: normal(0, 2.5) on the regression coefficients
#     and student-t(3, 0, 2.5) on the intercepts. Flat priors are not used
#     because one perpetrator category has no records of domestic violence (see
#     the separation check), which makes the posterior improper under flat
#     priors.
#
# ==============================================================================


## Load libraries required

library(dplyr)
library(tidyr)
library(tibble)
library(caret)
library(brms)
library(posterior)
library(pROC)
library(ggplot2)

source("scripts/utils.R")


## Settings

seed <- 2025

# Reference level of the type of perpetrator. "ActorInConflict" reproduces the
# parameterization of the first submission. It has no records of domestic
# violence, so the domestic violence contrasts against it are determined mainly
# by the prior; they are flagged in the output tables.
perpetrator_reference <- "ActorInConflict"

for (d in c("results/model", "results/tables", "results/figures",
            "results/diagnostics/mcmc")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}


## 1. Data and training/testing partition

model_data <- read.csv("data/processed/non_fatal_data_model.csv",
                       stringsAsFactors = FALSE) %>%
  recode_model_data(perpetrator_reference)

# The stratified 70/30 partition is stored so that every script and run uses
# exactly the same training and testing sets. The stored partition is the one
# used in the first submission (drawn with caret::createDataPartition).
split_file <- "data/processed/train_split.rds"
if (file.exists(split_file)) {
  is_train <- readRDS(split_file)
  stopifnot(length(is_train) == nrow(model_data))
} else {
  set.seed(seed)
  train_index <- createDataPartition(model_data$type_of_violence, p = 0.7, list = FALSE)
  is_train <- seq_len(nrow(model_data)) %in% train_index
  saveRDS(is_train, split_file, compress = "xz")
}

train_data <- model_data[is_train, ]
test_data <- model_data[!is_train, ]

partition_sizes <- tibble(
  type_of_violence = levels(model_data$type_of_violence),
  training = as.vector(table(train_data$type_of_violence)),
  testing = as.vector(table(test_data$type_of_violence))
)
print(partition_sizes)
write.csv(partition_sizes, "results/tables/partition_sizes.csv", row.names = FALSE)


## 2. Separation check

# A predictor level without records of one type of violence makes the
# corresponding coefficients diverge under flat priors (separation). Under the
# weakly informative priors the posterior is proper, but those coefficients are
# determined mainly by the prior.
zero_cell_table <- zero_cells(train_data)
print(zero_cell_table)
write.csv(zero_cell_table, "results/diagnostics/mcmc/zero_cells.csv", row.names = FALSE)


## 3. Sufficient statistics of the training data

train_counts <- count_patterns(train_data)
message("Training records: ", sum(train_counts$size),
        "; covariate patterns: ", nrow(train_counts))


## 4. Model fitting

model_formula <- as.formula(
  paste("y | trials(size) ~", paste(predictors, collapse = " + "))
)

outcome_dpars <- paste0("mu", levels(model_data$type_of_violence)[-1])

priors <- do.call(c, lapply(outcome_dpars, function(dp) {
  c(set_prior("normal(0, 2.5)", class = "b", dpar = dp),
    set_prior("student_t(3, 0, 2.5)", class = "Intercept", dpar = dp))
}))

fit <- brm(
  model_formula,
  data = train_counts,
  family = multinomial(),
  prior = priors,
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  seed = seed,
  backend = "cmdstanr",
  metric = "dense_e",  # dense mass matrix, for correlated coefficients
  file = "results/model/brms_mcmc",
  file_refit = "on_change"
)


## 5. Convergence diagnostics

coef_summary <- summarise_draws(
  subset_draws(as_draws_df(fit), variable = "^b_", regex = TRUE),
  mean = mean, sd = sd, ~quantile2(.x, probs = c(0.025, 0.975)),
  rhat = posterior::rhat, ess_bulk = posterior::ess_bulk,
  ess_tail = posterior::ess_tail
)
write.csv(coef_summary, "results/diagnostics/mcmc/parameter_summary.csv",
          row.names = FALSE)

np <- nuts_params(fit)
max_treedepth <- 10  # Stan default

ebfmi <- np %>%
  filter(Parameter == "energy__") %>%
  arrange(Chain, Iteration) %>%
  group_by(Chain) %>%
  summarise(ebfmi = sum(diff(Value)^2) / sum((Value - mean(Value))^2))

convergence <- tibble(
  parameters = nrow(coef_summary),
  chains = length(unique(np$Chain)),
  post_warmup_draws = ndraws(fit),
  max_rhat = max(coef_summary$rhat),
  min_ess_bulk = min(coef_summary$ess_bulk),
  min_ess_tail = min(coef_summary$ess_tail),
  divergent_transitions = sum(np$Value[np$Parameter == "divergent__"]),
  max_treedepth_hits = sum(np$Value[np$Parameter == "treedepth__"] >= max_treedepth),
  min_ebfmi = min(ebfmi$ebfmi)
)
print(convergence)
write.csv(convergence, "results/diagnostics/mcmc/convergence_summary.csv",
          row.names = FALSE)

# Usual thresholds: R-hat < 1.01, bulk and tail ESS > 400, no divergent
# transitions, no transitions at the maximum tree depth, E-BFMI > 0.3
convergence_ok <- with(convergence,
                       max_rhat < 1.01 & min_ess_bulk > 400 & min_ess_tail > 400 &
                         divergent_transitions == 0 & max_treedepth_hits == 0 &
                         min_ebfmi > 0.3)
message("All convergence criteria met: ", convergence_ok)

# Trace plots of the coefficients reported in Table 2
table2_rows <- tribble(
  ~outcome,         ~level,
  "Domestic",       "Partner",
  "Domestic",       "FamilyMember",
  "Domestic",       "ExPartner",
  "Sexual",         "GirlsAdolescents",
  "Sexual",         "Household",
  "Sociopolitical", "Partner",
  "Sociopolitical", "ExPartner"
)
level_variable <- setNames(rep(predictors, lengths(predictor_codes)),
                           unlist(lapply(predictor_codes, unname)))
table2_parameters <- paste0("b_mu", table2_rows$outcome, "_",
                            level_variable[table2_rows$level], table2_rows$level)

trace_plot <- mcmc_plot(fit, type = "trace", variable = table2_parameters)
ggsave("results/diagnostics/mcmc/trace_plots.pdf", trace_plot, width = 10, height = 8)


## 6. Posterior predictive checks

# Replicated training counts for 1,000 posterior draws
# (draws x covariate patterns x categories)
set.seed(seed)
y_rep <- posterior_predict(fit, ndraws = 1000)
y_obs <- train_counts$y
categories <- colnames(y_obs)

# Observed proportion of each type of violence within the groups defined by
# group_vars, against its 95% posterior predictive interval
ppc_by_group <- function(group_vars) {
  groups <- if (length(group_vars) == 0) {
    factor(rep("All records", nrow(train_counts)))
  } else {
    interaction(train_counts[group_vars], sep = " | ", drop = TRUE)
  }
  obs <- rowsum(y_obs, groups)
  obs_prop <- obs / rowSums(obs)

  rep_prop <- vapply(seq_len(dim(y_rep)[1]), function(s) {
    r <- rowsum(y_rep[s, , ], groups)
    r / rowSums(r)
  }, matrix(0, nrow(obs), length(categories)))

  # Matrices are flattened column-wise: groups vary fastest
  tibble(
    grouping = if (length(group_vars) == 0) "Overall" else paste(group_vars, collapse = " x "),
    group = rep(rownames(obs), times = length(categories)),
    type_of_violence = rep(categories, each = nrow(obs)),
    n_group = rep(rowSums(obs), times = length(categories)),
    observed = as.vector(obs_prop),
    predicted = as.vector(apply(rep_prop, c(1, 2), mean)),
    lower = as.vector(apply(rep_prop, c(1, 2), quantile, 0.025)),
    upper = as.vector(apply(rep_prop, c(1, 2), quantile, 0.975))
  ) %>%
    mutate(inside = observed >= lower & observed <= upper)
}

ppc <- bind_rows(
  ppc_by_group(character(0)),
  lapply(predictors, ppc_by_group),
  ppc_by_group(c("type_of_perpetrator", "life_cycle_stage"))
)

ppc_coverage <- ppc %>%
  group_by(grouping) %>%
  summarise(cells = n(),
            inside_95_interval = mean(inside),
            max_abs_difference = max(abs(observed - predicted)))
print(ppc_coverage)

write.csv(ppc, "results/diagnostics/mcmc/ppc_proportions.csv", row.names = FALSE)
write.csv(ppc_coverage, "results/diagnostics/mcmc/ppc_coverage.csv", row.names = FALSE)

ppc_plot <- function(data, title) {
  ggplot(data, aes(x = group, y = observed)) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.4,
                  color = "#9e9ac8", linewidth = 1) +
    geom_point(color = "#3f007d", size = 1.8) +
    facet_wrap(~ type_of_violence, scales = "free_x", nrow = 1) +
    coord_flip() +
    labs(x = NULL, y = "Proportion of records",
         title = title,
         subtitle = "Observed proportions (points) and 95% posterior predictive intervals") +
    theme_minimal(base_size = 10)
}

ggsave("results/diagnostics/mcmc/ppc_perpetrator.pdf",
       ppc_plot(filter(ppc, grouping == "type_of_perpetrator"),
                "Posterior predictive check by type of perpetrator"),
       width = 12, height = 4)
ggsave("results/diagnostics/mcmc/ppc_perpetrator_lifecycle.pdf",
       ppc_plot(filter(ppc, grouping == "type_of_perpetrator x life_cycle_stage"),
                "Posterior predictive check by type of perpetrator and life cycle stage"),
       width = 12, height = 6)


## 7. Odds ratios (Table 2 and supplementary table)

or_table <- odds_ratio_table(fit, zero_cell_table)
write.csv(or_table, "results/tables/odds_ratios.csv", row.names = FALSE)
write_or_supplementary_tex(or_table, "results/tables/table_s1_odds_ratios.tex")
write_table2_tex(or_table, table2_rows, "results/tables/table2_odds_ratios.tex")

# Convergence diagnostics of every coefficient, in the order of the odds ratio table
convergence_by_parameter <- or_table %>%
  select(parameter, outcome, label) %>%
  left_join(coef_summary %>%
              mutate(parameter = sub("^b_", "", variable)) %>%
              select(parameter, rhat, ess_bulk, ess_tail),
            by = "parameter")
stopifnot(!anyNA(convergence_by_parameter$rhat))
write.csv(convergence_by_parameter, "results/diagnostics/mcmc/convergence_by_parameter.csv",
          row.names = FALSE)
write_convergence_tex(convergence_by_parameter, "results/tables/table_s2_convergence.tex")

# Perpetrator contrasts against known individuals: unlike actors in conflict,
# this category has cases of every type of violence, so all its contrasts are
# identified by the data
perpetrator_contrasts <- contrast_table(fit, "type_of_perpetrator",
                                        versus = "KnownIndividual", zc = zero_cell_table)
print(perpetrator_contrasts)
write.csv(perpetrator_contrasts, "results/tables/perpetrator_contrasts_vs_known.csv",
          row.names = FALSE)


## 8. Predictive evaluation on the testing set (Table 3 and figures)
#
# Protocol: a single stratified 70/30 training/testing partition. The model is
# fitted on the training set only, and all performance measures are computed on
# the complete testing set. No validation set is used, since no
# hyperparameters are tuned.

test_counts <- count_patterns(test_data)

# Posterior mean of the predicted class probabilities for each covariate
# pattern (expected counts divided by the number of records)
epred <- posterior_epred(fit, newdata = test_counts)
pattern_probs <- apply(epred, c(2, 3), mean) / test_counts$size
colnames(pattern_probs) <- categories

# One row per test record
y_test <- test_counts$y
record_pattern <- rep(rep(seq_len(nrow(y_test)), times = ncol(y_test)),
                      times = as.vector(y_test))
record_class <- rep(rep(categories, each = nrow(y_test)),
                    times = as.vector(y_test))

pred_probs <- pattern_probs[record_pattern, ]
y_true <- factor(record_class, levels = categories)
y_pred <- factor(categories[max.col(pred_probs, ties.method = "first")],
                 levels = categories)

# ROC curves (one-vs-rest) and AUC with DeLong 95% confidence intervals
roc_list <- lapply(categories, function(k) {
  roc(response = y_true == k, predictor = pred_probs[, k],
      levels = c(FALSE, TRUE), direction = "<", quiet = TRUE)
})
names(roc_list) <- categories

auc_table <- tibble(
  type_of_violence = categories,
  auc = sapply(roc_list, function(r) as.numeric(auc(r))),
  auc_lower = sapply(roc_list, function(r) ci.auc(r, method = "delong")[1]),
  auc_upper = sapply(roc_list, function(r) ci.auc(r, method = "delong")[3])
)

# Classification: each record is assigned to the category with the highest
# posterior mean predicted probability
cm <- confusionMatrix(data = y_pred, reference = y_true)
print(cm)

class_metrics <- as.data.frame(cm$byClass) %>%
  rownames_to_column("type_of_violence") %>%
  mutate(type_of_violence = sub("^Class: ", "", type_of_violence)) %>%
  select(type_of_violence, Sensitivity, Specificity, Precision, Recall, F1,
         Prevalence, `Balanced Accuracy`) %>%
  left_join(auc_table, by = "type_of_violence")

# Precision is undefined when no record is assigned to a class. When records
# are assigned to it but none correctly, precision and sensitivity are 0 and
# F1 is set to 0.
class_metrics$F1[!is.na(class_metrics$Precision) & is.nan(class_metrics$F1)] <- 0

overall_metrics <- tibble(
  n_test = length(y_true),
  accuracy = cm$overall[["Accuracy"]],
  accuracy_lower = cm$overall[["AccuracyLower"]],
  accuracy_upper = cm$overall[["AccuracyUpper"]],
  no_information_rate = cm$overall[["AccuracyNull"]],
  kappa = cm$overall[["Kappa"]]
)

print(class_metrics)
print(overall_metrics)
write.csv(class_metrics, "results/tables/evaluation_class_metrics.csv", row.names = FALSE)
write.csv(overall_metrics, "results/tables/evaluation_overall_metrics.csv", row.names = FALSE)

# Table 3 (LaTeX)
fmt_n <- function(x) formatC(x, format = "d", big.mark = ",")
pct <- function(x) sprintf("%.1f", 100 * x)
undefined <- is.na(class_metrics$Precision)

table3_rows <- sprintf(
  "%-14s & %s & %s (%s) & %.2f & %s & %s & %s & %s \\\\",
  class_metrics$type_of_violence,
  fmt_n(partition_sizes$training), fmt_n(partition_sizes$testing),
  pct(partition_sizes$testing / sum(partition_sizes$testing)),
  class_metrics$auc, pct(class_metrics$Sensitivity), pct(class_metrics$Specificity),
  ifelse(undefined, "---\\textsuperscript{a}", pct(class_metrics$Precision)),
  ifelse(undefined, "---\\textsuperscript{a}", sprintf("%.2f", class_metrics$F1))
)

table3 <- c(
  "% Auto-generated by 03_modeling.R",
  "\\begin{table}[h]",
  "\\color{red}",
  "\\small\\centering",
  "\\caption{Training/testing partition and performance of the Bayesian multinomial logistic model by type of violence. All performance measures are computed on the complete testing set.}",
  "\\label{tab:evaluation}",
  "\\footnotesize",
  "\\setlength{\\tabcolsep}{3.5pt}",
  "\\begin{tabular}{lrrccccc}",
  "\\toprule",
  " & \\multicolumn{2}{c}{\\textbf{Partition ($n$)}} & \\multicolumn{5}{c}{\\textbf{Performance on the testing set}} \\\\",
  "\\cmidrule(lr){2-3} \\cmidrule(lr){4-8}",
  "\\textbf{Type of violence} & \\textbf{Training} & \\textbf{Testing (\\%)} & \\textbf{AUC} & \\textbf{Sens. (\\%)} & \\textbf{Spec. (\\%)} & \\textbf{Prec. (\\%)} & \\textbf{F1} \\\\",
  "\\midrule",
  table3_rows,
  "\\midrule",
  sprintf("\\textbf{Total} & \\textbf{%s} & \\textbf{%s} & & & & & \\\\",
          fmt_n(sum(partition_sizes$training)), fmt_n(sum(partition_sizes$testing))),
  sprintf("\\multicolumn{8}{l}{Overall accuracy: %s\\%% (95\\%% CI: %s--%s); Cohen's $\\kappa = %.2f$} \\\\",
          pct(overall_metrics$accuracy), pct(overall_metrics$accuracy_lower),
          pct(overall_metrics$accuracy_upper), overall_metrics$kappa),
  "\\bottomrule",
  "\\multicolumn{8}{l}{\\footnotesize Sens.: sensitivity (recall); Spec.: specificity; Prec.: precision. AUC computed one-vs-rest.} \\\\",
  if (any(undefined)) {
    sprintf("\\multicolumn{8}{l}{\\footnotesize \\textsuperscript{a} Undefined: no case in the testing set is classified as %s.} \\\\",
            paste(tolower(violence_labels[class_metrics$type_of_violence[undefined]]),
                  collapse = " or "))
  },
  "\\end{tabular}",
  "\\end{table}"
)
writeLines(table3, "results/tables/table3_evaluation.tex", useBytes = TRUE)

# ROC curves
roc_colors <- c("blue", "red", "darkgreen", "purple")

png("results/figures/roc_curves.png", width = 7, height = 6, units = "in", res = 300)
for (k in seq_along(roc_list)) {
  plot(roc_list[[k]], col = roc_colors[k], lwd = 2, add = k > 1,
       main = if (k == 1) "ROC Curves by Category (One-vs-Rest)" else "",
       xlim = c(1, 0), xaxs = "i", yaxs = "i", asp = NA)
}
legend("bottom",
       legend = paste0(violence_labels[categories], " (AUC = ",
                       sprintf("%.2f", auc_table$auc), ")"),
       col = roc_colors, lwd = 2)
dev.off()

# Confusion matrix (columns: true class; cells shaded by % of the true class)
wrap_label <- function(x) gsub(" ", "\n", violence_labels[as.character(x)])

cm_df <- as.data.frame(cm$table) %>%
  group_by(Reference) %>%
  mutate(pct = 100 * Freq / sum(Freq)) %>%
  ungroup() %>%
  mutate(
    Reference = factor(wrap_label(Reference), levels = wrap_label(categories)),
    Prediction = factor(wrap_label(Prediction), levels = rev(wrap_label(categories))),
    label = sprintf("%s\n(%.1f%%)", format(Freq, big.mark = ","), pct)
  )

confusion_plot <- ggplot(cm_df, aes(x = Reference, y = Prediction, fill = pct)) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = label, color = pct > 60), fontface = "bold", size = 4,
            show.legend = FALSE) +
  scale_color_manual(values = c(`FALSE` = "#3f007d", `TRUE` = "white")) +
  scale_fill_gradient(low = "#fcfbfd", high = "#54278f", limits = c(0, 100),
                      name = "% of true class") +
  scale_x_discrete(position = "top") +
  labs(title = "Confusion matrix on the test set",
       x = "True class", y = "Predicted class") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold"))

ggsave("results/figures/confusion_matrix_plot.pdf", confusion_plot, width = 8, height = 6)
