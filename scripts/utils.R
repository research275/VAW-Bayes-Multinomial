# ==============================================================================
# SHARED DEFINITIONS FOR THE MODELLING SCRIPTS
# ==============================================================================
#
# Sourced by 03_modeling.R, 04_ANOVA.R, 05_advi_diagnostics.R and
# 06_prior_sensitivity.R.
#
# ==============================================================================


## Coding of the variables

# Outcome: values in the processed data (names) and codes used in the model
# (values). The first category is the reference category of the model.
violence_codes <- c(
  "Violencia interpersonal" = "Interpersonal",
  "Violencia intrafamiliar" = "Domestic",
  "Violencia sexual"        = "Sexual",
  "Violencia sociopolítica" = "Sociopolitical"
)

# Predictors, in the order used in the model formula and in the tables. The
# first level of each predictor is its reference level.
predictor_codes <- list(
  life_cycle_stage = c(
    "Adultez"              = "Adulthood",
    "Jovenes"              = "Youth",
    "Niñas y adolescentes" = "GirlsAdolescents"
  ),
  type_of_perpetrator = c(
    "Actores del conflicto" = "ActorInConflict",
    "Conocido"              = "KnownIndividual",
    "Ex-pareja"             = "ExPartner",
    "Familiar"              = "FamilyMember",
    "Pareja"                = "Partner"
  ),
  day_of_event = c(
    "Fin de semana" = "Weekend",
    "Semana"        = "Weekday"
  ),
  education_level = c(
    "Educación básica primaria y secundaria"   = "PrimarySecondary",
    "Educación inicial y educación preescolar" = "Preschool",
    "Educación superior"                       = "Higher",
    "Sin escolaridad"                          = "NoEducation",
    "Sin información"                          = "EducationNA"
  ),
  time_of_the_event = c(
    "Dia"             = "Day",
    "Madrugada"       = "EarlyMorning",
    "Noche"           = "Night",
    "Sin información" = "TimeNA"
  ),
  setting_of_event = c(
    "Espacios sociales" = "SocialSpace",
    "vivienda"          = "Household"
  ),
  geographical_area = c(
    "Cabecera municipal"                                              = "Urban",
    "Centro poblado (corregimiento, inspección de policía y caserío)" = "SmallTown",
    "Parte rural (vereda y campo)"                                    = "Rural",
    "Sin información"                                                 = "AreaNA"
  )
)

predictors <- names(predictor_codes)


## Labels used in the manuscript tables and figures

factor_labels <- c(
  life_cycle_stage    = "Life cycle stage",
  type_of_perpetrator = "Type of perpetrator",
  day_of_event        = "Day of event",
  education_level     = "Education level",
  time_of_the_event   = "Time of event",
  setting_of_event    = "Setting of event",
  geographical_area   = "Geographical area"
)

level_labels <- c(
  Adulthood        = "Adulthood",
  Youth            = "Young women",
  GirlsAdolescents = "Girls and adolescents",
  ActorInConflict  = "Actor in conflict as perpetrator",
  KnownIndividual  = "Known perpetrator",
  ExPartner        = "Ex-partner as perpetrator",
  FamilyMember     = "Family member as perpetrator",
  Partner          = "Partner as perpetrator",
  Weekend          = "Weekend",
  Weekday          = "Weekday",
  PrimarySecondary = "Primary and secondary education",
  Preschool        = "Preschool or early education",
  Higher           = "Higher education",
  NoEducation      = "No education",
  EducationNA      = "No information (education)",
  Day              = "Day",
  EarlyMorning     = "Early morning",
  Night            = "Night time",
  TimeNA           = "No information (time)",
  SocialSpace      = "Social space",
  Household        = "Household as setting",
  Urban            = "Urban area",
  SmallTown        = "Small town/rural settlement",
  Rural            = "Rural area",
  AreaNA           = "No information (area)"
)

violence_labels <- c(
  Interpersonal  = "Interpersonal violence",
  Domestic       = "Domestic violence",
  Sexual         = "Sexual violence",
  Sociopolitical = "Sociopolitical violence"
)


## Data preparation

# Recode the processed data into the factors used by the model
recode_model_data <- function(data, perpetrator_reference = "ActorInConflict") {
  out <- data.frame(
    type_of_violence = factor(unname(violence_codes[data$type_of_violence]),
                              levels = unname(violence_codes))
  )
  for (v in predictors) {
    codes <- predictor_codes[[v]]
    levs <- unname(codes)
    if (v == "type_of_perpetrator") {
      levs <- c(perpetrator_reference, setdiff(levs, perpetrator_reference))
    }
    out[[v]] <- factor(unname(codes[as.character(data[[v]])]), levels = levs)
  }
  if (anyNA(out)) stop("Some values could not be recoded: check the codes in utils.R")
  out
}

# One row per covariate pattern, with the number of cases of each type of
# violence (matrix column y) and the total number of cases (size)
count_patterns <- function(data) {
  categories <- levels(data$type_of_violence)
  counts <- data %>%
    count(across(all_of(predictors)), type_of_violence) %>%
    pivot_wider(names_from = type_of_violence, values_from = n, values_fill = 0) %>%
    as.data.frame()
  for (k in setdiff(categories, names(counts))) counts[[k]] <- 0L
  y <- as.matrix(counts[categories])
  counts <- counts[predictors]
  counts$y <- y
  counts$size <- rowSums(y)
  counts
}

# Predictor levels without any record of a type of violence (separation)
zero_cells <- function(data) {
  out <- lapply(predictors, function(v) {
    tab <- table(data[[v]], data$type_of_violence)
    z <- which(tab == 0, arr.ind = TRUE)
    if (nrow(z) == 0) return(NULL)
    data.frame(variable = v, level = rownames(tab)[z[, 1]],
               outcome = colnames(tab)[z[, 2]])
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(variable = character(0), level = character(0),
                      outcome = character(0))
  }
  out
}

# TRUE when a coefficient contrasts a cell without cases, so that its posterior
# is determined mainly by the prior
is_prior_driven <- function(outcome, variable, level, zc, reference_levels,
                            reference_outcome = "Interpersonal") {
  if (nrow(zc) == 0) return(FALSE)
  in_outcome <- zc$outcome %in% c(outcome, reference_outcome)
  if (variable == "Intercept") {
    return(any(in_outcome & zc$level == reference_levels[zc$variable]))
  }
  any(in_outcome & zc$variable == variable &
        zc$level %in% c(level, reference_levels[[variable]]))
}


## Posterior summaries

reference_levels <- function(fit) {
  sapply(predictors, function(v) levels(fit$data[[v]])[1])
}

# Draws of the effects of all levels of a predictor on the log-odds of an
# outcome category (relative to interpersonal violence). The reference level
# has effect 0.
level_effect_draws <- function(fit, outcome, variable) {
  draws <- as_draws_df(fit)
  levs <- levels(fit$data[[variable]])
  out <- sapply(levs, function(l) {
    name <- paste0("b_mu", outcome, "_", variable, l)
    if (name %in% names(draws)) draws[[name]] else rep(0, nrow(draws))
  })
  colnames(out) <- levs
  out
}

# Odds ratios (exponentiated posterior means and 95% credible intervals of the
# log-odds coefficients)
odds_ratio_table <- function(fit, zc) {
  fe <- fixef(fit, probs = c(0.025, 0.975))
  refs <- reference_levels(fit)
  tab <- tibble(
    parameter = rownames(fe),
    outcome   = sub("^mu([A-Za-z]+)_.*$", "\\1", rownames(fe)),
    term      = sub("^mu[A-Za-z]+_", "", rownames(fe)),
    log_odds  = fe[, "Estimate"],
    sd        = fe[, "Est.Error"],
    or        = exp(fe[, "Estimate"]),
    or_lower  = exp(fe[, "Q2.5"]),
    or_upper  = exp(fe[, "Q97.5"])
  )
  tab$variable <- vapply(tab$term, function(t) {
    if (t == "Intercept") return("Intercept")
    predictors[startsWith(t, predictors)][1]
  }, character(1))
  tab$level <- ifelse(tab$variable == "Intercept", "Intercept",
                      substring(tab$term, nchar(tab$variable) + 1))
  tab$label <- ifelse(tab$level == "Intercept", "Intercept",
                      unname(level_labels[tab$level]))
  tab$prior_driven <- mapply(is_prior_driven, tab$outcome, tab$variable, tab$level,
                             MoreArgs = list(zc = zc, reference_levels = refs))
  tab
}

# Odds ratios of every level of a predictor against a chosen level, computed
# from the posterior draws
contrast_table <- function(fit, variable, versus, zc) {
  outcomes <- colnames(fit$data$y)[-1]
  bind_rows(lapply(outcomes, function(k) {
    A <- level_effect_draws(fit, k, variable)
    others <- setdiff(colnames(A), versus)
    bind_rows(lapply(others, function(l) {
      d <- A[, l] - A[, versus]
      tibble(outcome = k, level = l, versus = versus,
             or = exp(mean(d)),
             or_lower = exp(unname(quantile(d, 0.025))),
             or_upper = exp(unname(quantile(d, 0.975))),
             prior_driven = is_prior_driven(k, variable, l, zc,
                                            setNames(versus, variable)))
    }))
  }))
}


## LaTeX tables

fmt_or <- function(x, digits = 2) {
  ifelse(x < 10^-digits, paste0("<", formatC(10^-digits, format = "f", digits = digits)),
         formatC(x, format = "f", digits = digits, big.mark = ","))
}

dagger <- function(flag) ifelse(flag, "\\textsuperscript{\\dag}", "")

prior_note <- paste0(
  "\\textsuperscript{\\dag} Contrast involving a category without cases of this ",
  "type of violence; the estimate is determined mainly by the prior."
)

# Supplementary table: all odds ratios
write_or_supplementary_tex <- function(tab, file) {
  rows <- sprintf("%s & %s%s & %s \\; (%s, %s) \\\\",
                  tab$outcome, tab$label, dagger(tab$prior_driven),
                  fmt_or(tab$or), fmt_or(tab$or_lower), fmt_or(tab$or_upper))
  header <- c(
    "\\toprule",
    "\\textbf{Type of violence} & \\textbf{Factor} & \\textbf{OR (95\\% CI)} \\\\",
    "\\midrule"
  )
  lines <- c(
    "% Auto-generated by 03_modeling.R",
    "{\\color{red}",
    "\\small\\setlength{\\tabcolsep}{4pt}",
    "\\begin{longtable}{lll}",
    "\\caption{Odds ratios (OR) for factors associated with VAW typologies}",
    "\\label{tab:oddsratios_full} \\\\",
    "", header, "\\endfirsthead", "", header, "\\endhead", "",
    "\\midrule", "\\endfoot", "", "\\bottomrule", "\\endlastfoot", "",
    rows,
    "\\end{longtable}",
    if (any(tab$prior_driven)) {
      sprintf("{\\footnotesize\\noindent %s\\par}", prior_note)
    },
    "}"
  )
  writeLines(lines, file, useBytes = TRUE)
}

# Note printed below a table, so that it does not widen the table
table_note <- function(text, width = "0.85\\linewidth") {
  c("\\par\\smallskip", sprintf("\\parbox{%s}{\\footnotesize %s}", width, text))
}

# Supplementary table: convergence diagnostics of every coefficient
write_convergence_tex <- function(tab, file) {
  rows <- sprintf("%s & %s & %.3f & %s & %s \\\\",
                  tab$outcome, tab$label, tab$rhat,
                  formatC(round(tab$ess_bulk), format = "d", big.mark = ","),
                  formatC(round(tab$ess_tail), format = "d", big.mark = ","))
  header <- c(
    "\\toprule",
    "\\textbf{Type of violence} & \\textbf{Coefficient} & $\\boldsymbol{\\hat{R}}$ & \\textbf{Bulk ESS} & \\textbf{Tail ESS} \\\\",
    "\\midrule"
  )
  lines <- c(
    "% Auto-generated by 03_modeling.R",
    "{\\color{red}",
    "\\small\\setlength{\\tabcolsep}{4pt}",
    "\\begin{longtable}{llrrr}",
    "\\caption{Convergence diagnostics for each coefficient of the MCMC fit.}",
    "\\label{tab:convergence_full} \\\\",
    "", header, "\\endfirsthead", "", header, "\\endhead", "",
    "\\midrule", "\\endfoot", "", "\\bottomrule", "\\endlastfoot", "",
    rows,
    "\\end{longtable}",
    sprintf("{\\footnotesize\\noindent %s\\par}",
            paste("$\\hat{R}$: rank-normalized split $\\hat{R}$; ESS: effective sample size",
                  "out of 4,000 post-warmup draws. Usual criteria: $\\hat{R} < 1.01$ and ESS $> 400$.")),
    "}"
  )
  writeLines(lines, file, useBytes = TRUE)
}

# Table 2: selected odds ratios
write_table2_tex <- function(tab, selection, file) {
  sel <- selection %>%
    left_join(tab, by = c("outcome", "level"))
  if (anyNA(sel$or)) stop("Some rows of Table 2 were not found in the odds ratio table")
  rows <- sprintf("%s & %s%s & %s \\; (%s, %s) \\\\",
                  sel$outcome, sel$label, dagger(sel$prior_driven),
                  fmt_or(sel$or), fmt_or(sel$or_lower), fmt_or(sel$or_upper))
  lines <- c(
    "% Auto-generated by 03_modeling.R",
    "\\begin{table}[h]",
    "\\color{red}",
    "\\small\\centering",
    "\\caption{Selected odds ratios (OR) for factors associated with VAW typologies}",
    "\\label{tab:oddsratios}",
    "\\setlength{\\tabcolsep}{4pt}",
    "\\begin{tabular}{lll}",
    "\\toprule",
    "\\textbf{Type of violence} & \\textbf{Factor} & \\textbf{OR (95\\% CI)} \\\\",
    "\\midrule",
    rows,
    "\\bottomrule",
    "\\end{tabular}",
    if (any(sel$prior_driven)) table_note(prior_note),
    "\\end{table}"
  )
  writeLines(lines, file, useBytes = TRUE)
}
