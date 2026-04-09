library(brms)
library(stringi)
library(dplyr)
library(ggplot2)
library(patchwork)
library(knitr)
library(tidyr)
library(posterior)

# ── Utilidades ────────────────────────────────────────────────────────────────
clean_names <- function(x) {
  x <- stri_trans_general(x, "Latin-ASCII")
  x <- gsub("[^A-Za-z0-9]", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  make.unique(x)
}

# ── Función bayes_anova_S ─────────────────────────────────────────────────────
bayes_anova_S <- function(fit, factor_prefixes) {
  d      <- as.data.frame(as_draws_df(fit))
  b_cols <- grep("^b_", names(d), value = TRUE)
  mu_tags <- unique(sub("^b_([^_]+)_.+$", "\\1", b_cols))
  mu_tags <- mu_tags[grepl("^mu", mu_tags)]
  if (length(mu_tags) == 0) stop("No se encontraron parámetros mu*.")

  out <- list()
  for (mu in mu_tags) {
    for (pref in factor_prefixes) {
      cols <- grep(paste0("^b_", mu, "_", pref), names(d), value = TRUE)
      k    <- length(cols)
      if (k < 2) next
      A      <- as.matrix(d[, cols, drop = FALSE])
      A_cent <- A - rowMeans(A)
      S      <- sqrt(rowSums(A_cent^2) / (k - 1))
      out[[length(out) + 1]] <- data.frame(
        response_cat = mu, factor = pref, k = k, S = S
      )
    }
  }
  if (length(out) == 0) stop("No se encontraron coeficientes.")
  res     <- do.call(rbind, out)
  res$key <- paste(res$response_cat, res$factor, res$k, sep = "||")
  spl     <- split(res$S, res$key)

  summ_list <- lapply(names(spl), function(nm) {
    parts <- strsplit(nm, "||", fixed = TRUE)[[1]]
    x     <- spl[[nm]]
    data.frame(
      response_cat = parts[1], factor = parts[2], k = as.integer(parts[3]),
      mean   = mean(x),   median = median(x),
      q025   = as.numeric(quantile(x, 0.025)),
      q975   = as.numeric(quantile(x, 0.975)),
      row.names = NULL
    )
  })
  list(draws = res, summary = do.call(rbind, summ_list))
}

# ── Preprocesamiento de datos ─────────────────────────────────────────────────
levels(train_data$type_of_violence) <-
  clean_names(levels(train_data$type_of_violence))

train_data[] <- lapply(train_data, function(col) {
  if (is.factor(col)) { levels(col) <- clean_names(levels(col)) }
  col
})

df <- train_data

df$type_of_violence <- as.factor(df$type_of_violence)

vars <- c(
  "life_cycle_stage", "education_level",
  "day_of_event", "time_of_the_event",
  "setting_of_event", "geographical_area",
  "type_of_perpetrator"
)

df[vars] <- lapply(df[vars], as.factor)
contr_list <- setNames(
  lapply(df[vars], function(x) contrasts(x, contrasts = FALSE)),
  vars
)
X <- model.matrix(
  ~ 0 + life_cycle_stage + education_level +
    day_of_event + time_of_the_event + setting_of_event +
    geographical_area + type_of_perpetrator,
  data = df, contrasts.arg = contr_list
)

brms_data <- data.frame(type_of_violence = df$type_of_violence, X)

# ── Ajuste del modelo ─────────────────────────────────────────────────────────
fit_full <- brm(
  type_of_violence ~ 0 + .,
  data      = brms_data,
  family    = categorical(),
  backend   = "cmdstanr",
  algorithm = "fullrank",
  iter      = 50000,
  output_samples = 10000,
  seed      = 123
)

saveRDS(fit_full, file = "fit_full_2.rds")

# ── Etiquetas legibles ────────────────────────────────────────────────────────
factor_prefixes <- c(
  "life_cycle_stage", "education_level", "day_of_event",
  "time_of_the_event", "setting_of_event", "geographical_area",
  "type_of_perpetrator"
)

factor_labels <- c(
  life_cycle_stage    = "Life cycle stage",
  education_level     = "Education level",
  day_of_event        = "Day of event",
  time_of_the_event   = "Time of event",
  setting_of_event    = "Setting of event",
  geographical_area   = "Geographical area",
  type_of_perpetrator = "Type of perpetrator"
)

mu_labels <- c(
  muViolenciaintrafamiliar = "Domestic violence",
  muViolenciasexual        = "Sexual violence",
  muViolenciasociopolitica = "Sociopolitical violence"
)

# ── ANOVA bayesiana ───────────────────────────────────────────────────────────
anova_res <- bayes_anova_S(fit_full, factor_prefixes)

# ── Tabla ANOVA pretty ────────────────────────────────────────────────────────
anova_tbl <- anova_res$summary
anova_tbl$Response <- mu_labels[anova_tbl$response_cat]
anova_tbl$Factor   <- factor_labels[anova_tbl$factor]
anova_tbl <- anova_tbl[order(anova_tbl$response_cat, -anova_tbl$mean), ]

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║          BAYESIAN ANOVA  —  S_alpha  [95 % credible interval]       ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

for (resp in unique(anova_tbl$Response)) {
  sub <- anova_tbl[anova_tbl$Response == resp, ]
  cat(sprintf("  ▸ %s\n", resp))
  print(kable(
    data.frame(
      Factor = sub$Factor, k = sub$k,
      Mean   = sprintf("%.4f", sub$mean),
      Median = sprintf("%.4f", sub$median),
      `2.5%` = sprintf("%.4f", sub$q025),
      `97.5%`= sprintf("%.4f", sub$q975),
      check.names = FALSE
    ),
    format = "simple", align = c("l","r","r","r","r","r")
  ))
  cat("\n")
}

rank_global <- aggregate(mean ~ factor, data = anova_res$summary, FUN = mean)
rank_global$Factor <- factor_labels[rank_global$factor]
rank_global <- rank_global[order(-rank_global$mean), ]

cat("  ── Ranking global de factores ──────────────────────────────────────\n")
print(kable(
  data.frame(
    Rank   = seq_len(nrow(rank_global)),
    Factor = rank_global$Factor,
    `Mean S_alpha` = sprintf("%.4f", rank_global$mean),
    check.names = FALSE
  ),
  format = "simple", align = c("r","l","r")
))

# ── Efectos fijos — betas + OR pretty ────────────────────────────────────────
parse_coef_name <- function(coef_raw, factor_prefixes, factor_labels) {
  prefs_sorted <- factor_prefixes[order(nchar(factor_prefixes), decreasing = TRUE)]
  for (pref in prefs_sorted) {
    if (startsWith(coef_raw, pref)) {
      level <- sub(paste0("^", pref), "", coef_raw)
      level <- gsub("_", " ", trimws(level, which = "left"))
      return(c(Factor = factor_labels[[pref]], Level = trimws(level)))
    }
  }
  c(Factor = "Other", Level = gsub("_", " ", coef_raw))
}

fixed_eff <- fixef(fit_full, probs = c(0.025, 0.975))
betas_df  <- as.data.frame(fixed_eff)
colnames(betas_df) <- c("Estimate", "Est.Error", "Q2.5", "Q97.5")
betas_df$param    <- rownames(betas_df)
betas_df$mu_raw   <- sub("^(mu[^_]+)_.+$", "\\1", betas_df$param)
betas_df$coef_raw <- sub("^mu[^_]+_(.+)$",  "\\1", betas_df$param)
betas_df$Response <- ifelse(
  betas_df$mu_raw %in% names(mu_labels),
  mu_labels[betas_df$mu_raw], betas_df$mu_raw
)
parsed <- t(sapply(betas_df$coef_raw, parse_coef_name,
                   factor_prefixes = factor_prefixes,
                   factor_labels   = factor_labels))
betas_df$Factor <- parsed[, "Factor"]
betas_df$Level  <- parsed[, "Level"]

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║      FIXED EFFECTS  —  beta (log-odds)  &  OR = exp(beta)          ║\n")
cat("║                       with 95 % credible intervals                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

for (resp in unique(betas_df$Response)) {
  sub <- betas_df[betas_df$Response == resp, ]
  cat(sprintf("  ▸ %s\n", resp))
  print(kable(
    data.frame(
      Factor    = sub$Factor,
      Level     = sub$Level,
      `β`       = sprintf("%+.3f", sub$Estimate),
      `β 2.5%`  = sprintf("%+.3f", sub$Q2.5),
      `β 97.5%` = sprintf("%+.3f", sub$Q97.5),
      OR         = sprintf("%.3f",  exp(sub$Estimate)),
      `OR 2.5%`  = sprintf("%.3f",  exp(sub$Q2.5)),
      `OR 97.5%` = sprintf("%.3f",  exp(sub$Q97.5)),
      check.names = FALSE
    ),
    format = "simple", align = c("l","l","r","r","r","r","r","r")
  ))
  cat("\n")
}

# ── Gráficos ANOVA ────────────────────────────────────────────────────────────
f90 <- function(x) {
  r <- quantile(x, probs = c(0.05, 0.05, 0.50, 0.95, 0.95), na.rm = TRUE)
  names(r) <- c("ymin", "lower", "middle", "upper", "ymax")
  r
}

make_anova_plot <- function(draws, mu_tag, title_str) {
  S_mu <- draws %>% filter(response_cat == mu_tag)

  med_order <- S_mu %>%
    group_by(factor) %>%
    summarise(med = median(S, na.rm = TRUE), .groups = "drop") %>%
    arrange(med)

  S_mu <- S_mu %>%
    mutate(factor_f = factor(factor,
                             levels = med_order$factor,
                             labels = factor_labels[med_order$factor]))

  ggplot(S_mu, aes(x = factor_f, y = S)) +
    stat_summary(
      fun.data = f90, geom = "boxplot",
      fill = "#2166ac", colour = "#0d3b6e",
      alpha = 0.80, width = 0.45, linewidth = 0.4
    ) +
    stat_summary(
      fun = median, geom = "point",
      shape = 21, size = 3.5,
      fill = "#ffffbf", colour = "#0d3b6e", stroke = 0.8
    ) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
    labs(
      title = title_str,
      y     = expression(S[alpha] ~ "(90 % posterior interval)"),
      x     = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title         = element_text(face = "bold", size = 13, colour = "grey10"),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = "grey88", linewidth = 0.4),
      axis.text.y        = element_text(size = 11, colour = "grey15"),
      axis.text.x        = element_text(size = 9,  colour = "grey40"),
      axis.title.x       = element_text(size = 10, colour = "grey30"),
      plot.margin        = margin(10, 16, 10, 10)
    )
}

S_draws <- anova_res$draws

anova_mu2 <- make_anova_plot(S_draws, "muViolenciaintrafamiliar", "Domestic violence")
anova_mu3 <- make_anova_plot(S_draws, "muViolenciasexual",        "Sexual violence")
anova_mu4 <- make_anova_plot(S_draws, "muViolenciasociopolitica", "Sociopolitical violence")

anova_panel <- anova_mu2 / anova_mu3 / anova_mu4
anova_panel

# ── Exportar PDFs ─────────────────────────────────────────────────────────────
ggsave("anova_domestic.pdf",       anova_mu2,    width = 6, height = 3.6, device = cairo_pdf)
ggsave("anova_sexual.pdf",         anova_mu3,    width = 6, height = 3.6, device = cairo_pdf)
ggsave("anova_sociopolitical.pdf", anova_mu4,    width = 6, height = 3.6, device = cairo_pdf)
ggsave("anova_panel.pdf",          anova_panel,  width = 7, height = 10,  device = cairo_pdf)
cat("✓ PDFs exportados\n")

# ── Exportar tabla ANOVA como .tex ────────────────────────────────────────────
anova_export <- anova_tbl %>%
  mutate(cell = sprintf("%.3f [%.3f,\\,%.3f]", mean, q025, q975)) %>%
  select(Factor, Response, cell) %>%
  pivot_wider(names_from = Response, values_from = cell)

anova_export <- anova_export[match(rank_global$Factor, anova_export$Factor), ]

latex_body <- apply(anova_export, 1, function(r) {
  sprintf("%-25s & %s & %s & %s \\\\",
          r["Factor"],
          r["Domestic violence"],
          r["Sexual violence"],
          r["Sociopolitical violence"])
})

latex_table <- c(
  "% Auto-generated by 04_ANOVA.R — do not edit by hand",
  "\\begin{table}[h]",
  "\\small\\centering",
  paste0("\\caption{Bayesian ANOVA: posterior mean and 95\\,\\% credible interval ",
         "of $S_{\\boldsymbol{\\alpha}}$ by predictor and type of violence. ",
         "Factors ordered by average $S_{\\boldsymbol{\\alpha}}$ across typologies.}"),
  "\\label{tab:anova_salpha}",
  "\\begin{tabular}{lccc}",
  "\\toprule",
  "\\textbf{Factor} & \\textbf{Domestic} & \\textbf{Sexual} & \\textbf{Sociopolitical} \\\\",
  "\\midrule",
  latex_body,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{table}"
)

writeLines(latex_table, "anova_table.tex")
cat("✓ anova_table.tex escrito\n")
