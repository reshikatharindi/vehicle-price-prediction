# =============================================================================
# 13_experimental_design.R
# Purpose : Evaluate CRD and RCBD for future vehicle pricing experiments
# Outputs : outputs/tables/experimental_design_evaluation.csv
#           outputs/figures/crd_rcbd_illustrative.png
# =============================================================================

source("R/00_setup.R")

# =============================================================================
# SECTION A: Critical Evaluation of Experimental Designs
# =============================================================================

design_eval <- tribble(
  ~Design,     ~Description,                    ~Treatments,
  ~Blocks,     ~Outcome,                        ~Advantages,
  ~Limitations, ~Feasibility,                  ~Ethical,

  "CRD",
    "Completely Randomised Design: Dealers randomly assigned to pricing strategy",
    "Existing (advertised) pricing vs Model-supported pricing",
    "None — full randomisation assumed",
    "Number of qualified enquiries per listing per month",
    "Simple; controls for random error; valid if dealers are homogeneous",
    "Ignores dealer-level heterogeneity (location, experience, brand portfolio)",
    "Feasible with 20+ participating dealers; requires 3-month minimum observation window",
    "Dealers must consent; pricing autonomy must be respected; no collusion",

  "RCBD",
    "Randomised Complete Block Design: Block by dealer location or vehicle segment",
    "Existing pricing vs Model-supported pricing",
    "Geographic region (Colombo / Western / Other) or Vehicle segment (Sedan/SUV/Hatchback)",
    "Number of qualified enquiries per listing per month",
    "Reduces between-block variation; increases statistical power; controls confounders",
    "More complex; requires balanced blocks; block×treatment interactions possible",
    "Feasible if geographic data collected; requires more coordination",
    "Same as CRD; block assignment transparent to participants"
)

write_csv(design_eval, file.path(TAB_DIR, "experimental_design_evaluation.csv"))

# =============================================================================
# SECTION B: Illustrative R code for CRD Analysis
# =============================================================================

# Simulate illustrative data (NOT real data)
set.seed(2026)
n_dealers <- 30

crd_data <- data.frame(
  Dealer   = paste0("D", sprintf("%02d", 1:n_dealers)),
  Strategy = rep(c("Existing", "Model_Supported"), each = n_dealers / 2),
  Enquiries = c(
    rpois(n_dealers / 2, lambda = 4.5),   # existing pricing ~4.5 enquiries
    rpois(n_dealers / 2, lambda = 6.0)    # model-supported ~6 enquiries
  )
)

message("=== CRD Illustrative Analysis ===")
message("Note: This uses SIMULATED data — not actual experimental results")

# CRD ANOVA
crd_aov <- aov(Enquiries ~ Strategy, data = crd_data)
crd_summ <- summary(crd_aov)
print(crd_summ)

# GLM for count data (preferred over ANOVA for enquiry counts)
message("\n=== Poisson GLM (preferred for count outcomes) ===")
crd_glm <- glm(Enquiries ~ Strategy, data = crd_data, family = poisson(link = "log"))
print(summary(crd_glm))
message("IRR for Model_Supported: ", round(exp(coef(crd_glm)[2]), 3))

# =============================================================================
# SECTION C: Illustrative RCBD Analysis
# =============================================================================

set.seed(2026)
blocks   <- c("Colombo", "Western", "Southern")
n_blocks <- length(blocks)
n_treats <- 2

rcbd_data <- expand.grid(
  Block    = blocks,
  Strategy = c("Existing", "Model_Supported")
) %>%
  mutate(
    Enquiries = c(5, 4, 3, 7, 6, 5) +  # block effect
                rpois(nrow(.), lambda = 0)  # randomness already included
  )

message("\n=== RCBD Illustrative Analysis ===")
rcbd_aov <- aov(Enquiries ~ Strategy + Block, data = rcbd_data)
print(summary(rcbd_aov))

# =============================================================================
# SECTION D: Visualise illustrative results
# =============================================================================

p_crd <- crd_data %>%
  ggplot(aes(x = Strategy, y = Enquiries, fill = Strategy)) +
  geom_boxplot(show.legend = FALSE, alpha = 0.7) +
  geom_jitter(width = 0.1, alpha = 0.5) +
  scale_fill_manual(values = c("#4361ee", "#f72585")) +
  labs(title    = "CRD Illustrative: Enquiries by Pricing Strategy",
       subtitle = "Simulated data — illustrative only",
       x = "Pricing Strategy", y = "Qualified Enquiries per Month") +
  theme_vehicle()

p_rcbd <- rcbd_data %>%
  ggplot(aes(x = Block, y = Enquiries, fill = Strategy)) +
  geom_col(position = "dodge", alpha = 0.85) +
  scale_fill_manual(values = c("#4361ee", "#f72585")) +
  labs(title    = "RCBD Illustrative: Enquiries by Block and Strategy",
       subtitle = "Simulated data — illustrative only",
       x = "Geographic Block", y = "Qualified Enquiries per Month") +
  theme_vehicle()

p_combined <- cowplot::plot_grid(p_crd, p_rcbd, ncol = 2,
                                  labels = c("CRD", "RCBD"))
save_fig(p_combined, "crd_rcbd_illustrative.png", w = 14, h = 6)

# =============================================================================
# SECTION E: Count GLM vs ANOVA discussion
# =============================================================================

discussion <- tribble(
  ~Aspect,       ~ANOVA,                    ~Poisson_GLM,
  "Outcome type", "Assumes continuous",     "Designed for count data",
  "Assumptions",  "Normality, equal variances", "Poisson mean=variance (overdispersion check needed)",
  "Small counts", "Inappropriate",          "Appropriate",
  "Effect size",  "Mean difference",        "Incidence Rate Ratio (IRR)",
  "Recommendation", "Use for normally distributed outcomes", "Preferred for enquiry counts"
)
write_csv(discussion, file.path(TAB_DIR, "anova_vs_glm_discussion.csv"))

message("=== 13_experimental_design.R complete ===")
