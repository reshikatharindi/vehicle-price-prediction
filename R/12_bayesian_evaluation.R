# =============================================================================
# 12_bayesian_evaluation.R
# Purpose : Evaluate Bayesian methods; optional rstanarm Bayesian regression
# Outputs : outputs/tables/bayesian_evaluation.csv
#           outputs/figures/bayesian_posterior_*.png
# =============================================================================

source("R/00_setup.R")

train <- readRDS(file.path(DATA_PROC, "train.rds"))
test  <- readRDS(file.path(DATA_PROC, "test.rds"))

# =============================================================================
# SECTION A: Critical Evaluation of Bayesian Methods
# =============================================================================

bayesian_eval <- tribble(
  ~Method,                  ~Suitability, ~Advantages, ~Limitations,
  "Naïve Bayes",
    "NOT suitable",
    "Fast; works for classification",
    "Assumes predictor independence; designed for classification not continuous regression",
  "Bayesian Linear Regression",
    "Suitable — recommended for future work",
    "Posterior predictive intervals; incorporates prior beliefs; full uncertainty quantification",
    "Computationally expensive (MCMC); prior specification requires domain expertise",
  "Bayesian Decision Making",
    "Highly relevant for management pricing decisions",
    "Expected utility framework; risk-adjusted recommendations; incorporates cost of under/overpricing",
    "Requires loss function specification; management buy-in on probabilistic thinking"
)

write_csv(bayesian_eval, file.path(TAB_DIR, "bayesian_evaluation.csv"))
message("Bayesian evaluation table saved")

# =============================================================================
# SECTION B: Illustrative Bayesian Regression (rstanarm if available)
# =============================================================================

bayesian_available <- requireNamespace("rstanarm", quietly = TRUE)

if (bayesian_available) {
  library(rstanarm)

  # Use a subset for speed
  set.seed(2026)
  train_sub <- train %>%
    sample_n(min(500, nrow(train))) %>%
    filter(!is.na(Log_Price), !is.na(Vehicle_Age),
           !is.na(Log_Mileage), !is.na(Engine_Size_L))

  # Specify weakly informative priors (default in rstanarm)
  message("Fitting Bayesian regression with weakly informative priors...")
  bayes_fit <- tryCatch(
    stan_glm(
      Log_Price ~ Vehicle_Age + Log_Mileage + Engine_Size_L +
        Condition_Clean + Transmission_Clean + Fuel_Type_Clean,
      data   = train_sub,
      family = gaussian(),
      prior  = normal(location = 0, scale = 2.5, autoscale = TRUE),
      prior_intercept = normal(location = 0, scale = 10, autoscale = TRUE),
      seed   = 2026,
      iter   = 2000,
      chains = 2,
      refresh = 0   # suppress MCMC output
    ),
    error = function(e) { message("rstanarm failed: ", e$message); NULL }
  )

  if (!is.null(bayes_fit)) {
    # Posterior summary
    bayes_summ <- as.data.frame(summary(bayes_fit))
    bayes_summ$Parameter <- rownames(bayes_summ)
    write_csv(bayes_summ, file.path(TAB_DIR, "bayesian_posterior_summary.csv"))

    # Posterior predictive check
    png(file.path(FIG_DIR, "bayesian_posterior_predictive.png"),
        width = 1200, height = 700, res = 150)
    pp_check(bayes_fit)
    dev.off()

    # Posterior interval plot
    png(file.path(FIG_DIR, "bayesian_parameter_intervals.png"),
        width = 1200, height = 800, res = 150)
    plot(bayes_fit, prob = 0.90, prob_outer = 0.95)
    dev.off()

    message("Bayesian model fitted and saved")
    saveRDS(bayes_fit, file.path(MOD_DIR, "model_m_bayesian.rds"))
  }
} else {
  message("rstanarm not available — Bayesian regression is discussed conceptually")
  message("Install with: install.packages('rstanarm')")
}

# =============================================================================
# SECTION C: Bayesian Decision Making Framework (conceptual illustration)
# =============================================================================

# Posterior predictive uncertainty for pricing decisions
# Illustrative example: loss function for over/under pricing
illustrate_loss <- function(predicted, actual, overpricing_cost = 0.05,
                            underpricing_cost = 0.10) {
  # Asymmetric loss: underpricing is more costly (missed revenue)
  error <- predicted - actual
  loss  <- ifelse(error > 0,
                  overpricing_cost * abs(error),   # overpriced: may not sell
                  underpricing_cost * abs(error))  # underpriced: lost revenue
  mean(loss)
}

message(sprintf("Illustrative asymmetric loss (overpricing cost=5%%, underpricing cost=10%%):"))
message("This framework supports the 'Bayesian Decision Making' component")
message("Actual implementation requires posterior predictive samples from rstanarm")

# Comparison table: Frequentist vs Bayesian
comparison_tbl <- tribble(
  ~Aspect,              ~Frequentist_MLR,           ~Bayesian_Regression,
  "Output",             "Point estimates + CIs",     "Full posterior distribution",
  "Uncertainty",        "Confidence intervals",      "Credible intervals",
  "Prior knowledge",    "Not incorporated",          "Prior distributions specified",
  "Computation",        "Fast (seconds)",            "Slow (MCMC, minutes-hours)",
  "Interpretability",   "Widely understood",         "Requires probabilistic literacy",
  "Small sample",       "Unstable estimates",        "Priors stabilise estimates",
  "Recommended for",    "Operational use (speed)",   "Strategic decisions needing uncertainty"
)
write_csv(comparison_tbl, file.path(TAB_DIR, "frequentist_vs_bayesian.csv"))
message("Frequentist vs Bayesian comparison saved")

message("=== 12_bayesian_evaluation.R complete ===")
