# Bayesian multinomial model VAW

This repository contains the data processing, descriptive analysis, and Bayesian multinomial logistic regression modeling developed for the study “Violence Against Women (VAW) in Colombia: A Bayesian Approach to a Wicked Policy Problem.”

## Directory structure

```text
├── data/
│   ├── raw/                       # Original unmodified data (zipped)
│   └── processed/                 # Cleaned dataset (non_fatal_data_model.csv, zipped)
│                                  # and the 70/30 training/testing partition (train_split.rds)
│
├── scripts/
│   ├── utils.R                    # Shared definitions (variable coding, labels, helpers)
│   ├── 01_data_procesing.R        # Data cleaning pipeline and records retained at each step
│   ├── 02_descriptive_analysis.R  # Descriptive figures
│   ├── 03_modeling.R              # Bayesian multinomial model (MCMC): fit, convergence
│   │                              # diagnostics, posterior predictive checks, odds ratios
│   │                              # and predictive evaluation on the testing set
│   ├── 04_ANOVA.R                 # Bayesian ANOVA (S_alpha) from the MCMC posterior
│   ├── 05_advi_diagnostics.R      # Diagnostics of the ADVI fit of the first submission
│   └── 06_prior_sensitivity.R     # Sensitivity of the odds ratios to the prior
│
├── results/
│   ├── model/                     # Saved model objects (.rds, see below)
│   ├── tables/                    # Manuscript tables (CSV and LaTeX)         *
│   ├── figures/                   # Manuscript figures                        *
│   └── diagnostics/               # MCMC diagnostics, ADVI diagnostics,       *
│                                  # prior sensitivity
│                                  # (* created when the scripts are run)
│
├── renv.lock                      # Reproducible environment file
└── README.md
```

## Running the analysis

Unzip `data/raw/non_fatal_injuries_data.zip` into `data/raw/` and
`data/processed/non_fatal_data_model.zip` into `data/processed/`, and run the
scripts in order from the project root. Package versions are recorded in
`renv.lock` (R 4.4.2; `renv::restore()` installs them). Scripts 03, 05 and 06
also require [CmdStan](https://mc-stan.org/cmdstanr/) through the `cmdstanr`
package (the results were obtained with cmdstanr 0.8.0 and CmdStan 2.36.0).

The model is fitted by MCMC (4 chains, 1,000 post-warmup draws each) on the
counts of each type of violence within each covariate pattern of the training
data. Because all predictors are categorical, these counts are sufficient
statistics and give the same likelihood as the 473,086 individual training
records. Weakly informative normal(0, 2.5) priors are placed on the regression
coefficients: one perpetrator category has no records of domestic violence, and
under flat priors the coefficients involving it are not identified by the data
and the sampler does not converge.

## Saved objects

The fitted models are stored in `results/model/`, so the scripts load them
instead of refitting:

| File | Content | Created by |
| --- | --- | --- |
| `brms_mcmc.rds` | Final MCMC model | `03_modeling.R` |
| `brms_mcmc_prior_sd10.rds` | MCMC model with normal(0, 10) priors | `06_prior_sensitivity.R` |
| `brms_mcmc_flat_priors.rds` | MCMC model with flat priors | `05_advi_diagnostics.R` |
| `brms_total_fullrank.rds` | Full-rank ADVI fit of the first submission | first submission |
| `advi_refit_seed2025_fixef.rds` | Coefficients of the ADVI fit refitted with another seed | `05_advi_diagnostics.R` |

The training/testing partition is stored in `data/processed/train_split.rds`.
Deleting a model file makes the corresponding script fit it again.
