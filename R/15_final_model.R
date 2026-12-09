# =============================================================================
# 15_final_model.R
# Purpose : Package production prediction interface using M7 Random Forest
#           with Conformal 95% Prediction Intervals; export M2 Explanatory
#           coefficients, elasticities, and diagnostic visuals.
# Outputs : outputs/tables/final_coefficients.csv
#           outputs/figures/final_model_coefficients.png
#           outputs/models/predict_price_fn.rds
# =============================================================================

source("R/00_setup.R")
library(ranger)
select <- dplyr::select
filter <- dplyr::filter

# Load Models
final_pkg <- readRDS(file.path(MOD_DIR, MODEL_RDS))            # M7 Random Forest
expl_pkg  <- readRDS(file.path(MOD_DIR, "explanatory_model.rds")) # M2 Enhanced

m_rf      <- final_pkg$model
smear_rf  <- final_pkg$smear_factor
q_crit    <- final_pkg$conformal_multiplier

m_expl    <- expl_pkg$model
smear_m2  <- expl_pkg$smear_factor

# ---- 1. Explanatory Coefficient Table (M2 Log-Linear) -----------------------
coef_df <- as.data.frame(summary(m_expl)$coefficients)
coef_df$Variable <- rownames(coef_df)
coef_df <- coef_df %>%
  rename(Estimate = Estimate, SE = `Std. Error`,
         t_stat = `t value`, p_value = `Pr(>|t|)`) %>%
  mutate(
    Significant = p_value < SIGNIFICANCE,
    # Non-linear terms and interactions cannot be interpreted as unconditional percentage changes
    Pct_Effect = case_when(
      Variable %in% c("Age_Squared", "Log_Mileage_Squared", "Engine_Squared", "Age_x_Log_Mileage") ~ NA_real_,
      Variable == "Log_Mileage" ~ NA_real_, # Elasticity conditional on Age
      Variable == "Vehicle_Age" ~ NA_real_, # Marginal effect conditional on Age & Mileage
      Variable == "Engine_Size_L" ~ NA_real_, # Marginal effect conditional on Engine
      str_detect(Variable, "Intercept") ~ NA_real_,
      TRUE ~ round((exp(Estimate) - 1) * 100, 2)
    ),
    Interpretation = case_when(
      str_detect(Variable, "Intercept") ~ "Base log-price equilibrium level for baseline vehicle cohort",
      Variable == "Vehicle_Age" ~ "Linear baseline component. Marginal depreciation rate: d(ln P)/d(Age) = beta_Age + 2*beta_Age2*Age + beta_Int*Log_Mileage (conditional on age and mileage)",
      Variable == "Age_Squared" ~ "Convex age curvature (beta = +0.00076, p < 0.001): confirms diminishing marginal depreciation as vehicles age. Cannot be interpreted as unconditional % change",
      Variable == "Log_Mileage" ~ "Baseline log-mileage component. Marginal elasticity: d(ln P)/d(ln M) = beta_LogM + 2*beta_LogM2*LogM + beta_Int*Age (conditional on age). Cannot be interpreted as unconditional % change",
      Variable == "Log_Mileage_Squared" ~ "Quadratic log-mileage curvature: captures asymptotic mileage penalty stabilization. Cannot be interpreted as unconditional % change",
      Variable == "Engine_Size_L" ~ "Baseline engine displacement component. Marginal effect: d(ln P)/d(Engine) = beta_Eng + 2*beta_Eng2*Engine (conditional on displacement). Cannot be interpreted as unconditional % change",
      Variable == "Engine_Squared" ~ "Concave engine curvature (beta = -0.1048, p < 0.001): diminishing marginal return at very high engine capacities. Cannot be interpreted as unconditional % change",
      Variable == "Age_x_Log_Mileage" ~ "Interactive effect (beta = -0.00108, p = 0.0019): age-induced depreciation is intensified in higher-mileage vehicles. Cannot be interpreted as unconditional % change",
      str_detect(Variable, "Condition_Clean|Transmission_Clean|Fuel_Type_Clean|Brand_Grouped|Model_Grouped") & Estimate > 0 ~
        paste0("+", round((exp(Estimate) - 1) * 100, 1), "% premium relative to reference factor category"),
      str_detect(Variable, "Condition_Clean|Transmission_Clean|Fuel_Type_Clean|Brand_Grouped|Model_Grouped") & Estimate < 0 ~
        paste0(round((exp(Estimate) - 1) * 100, 1), "% discount/depreciation relative to reference factor category"),
      Estimate > 0 ~ paste0("+", round((exp(Estimate) - 1) * 100, 1), "% premium relative to reference"),
      Estimate < 0 ~ paste0(round((exp(Estimate) - 1) * 100, 1), "% depreciation relative to reference"),
      TRUE ~ "Reference category"
    )
  ) %>%
  select(Variable, Estimate, SE, t_stat, p_value, Significant,
         Pct_Effect, Interpretation) %>%
  arrange(desc(abs(Estimate)))

write_csv(coef_df, file.path(TAB_DIR, "final_coefficients.csv"))
message("Explanatory coefficient table saved (total predictors: ", nrow(coef_df), ")")
print(head(coef_df, 12))

# ---- 2. Explanatory Coefficient Plot (Top 20 Features) ----------------------
p_coef <- coef_df %>%
  filter(!str_detect(Variable, "Intercept")) %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = reorder(Variable, Estimate),
             y = Estimate, fill = Significant)) +
  geom_col(alpha = 0.85, width = 0.7) +
  geom_errorbar(aes(
    ymin = Estimate - 1.96 * SE,
    ymax = Estimate + 1.96 * SE
  ), width = 0.3) +
  scale_fill_manual(values = c("grey70", "#4361ee"),
                    labels = c("p ≥ 0.05", "p < 0.05")) +
  coord_flip() +
  labs(title    = "M2 Explanatory Model: Top 20 Predictor Elasticities",
       subtitle = "Estimates on Log-Price Scale with 95% Confidence Intervals",
       x = "Predictor Attribute",
       y = "Coefficient Estimate (Log-Price Scale)") +
  theme_vehicle()

save_fig(p_coef, "final_model_coefficients.png", w = 10, h = 8)

# ---- 3. Production Prediction Function (M7 Random Forest + Conformal PIs) ----
predict_price_lkr <- function(
    vehicle_age,
    mileage,
    engine_size_l,
    condition_clean,    # "Brand New", "Import", "Used"
    transmission_clean, # "Automatic", "Manual", "Other"
    fuel_type_clean,    # "Petrol", "Diesel", "Hybrid", "Electric", "Other"
    brand_grouped,      # e.g. "Toyota", "Honda", "Other"
    model_grouped = "Other", # e.g. "Corolla", "Prius", "Other"
    model_pkg = NULL
) {
  if (is.null(model_pkg)) {
    model_path <- if (file.exists("outputs/models/final_model.rds")) {
      "outputs/models/final_model.rds"
    } else if (exists("MOD_DIR") && exists("MODEL_RDS")) {
      file.path(MOD_DIR, MODEL_RDS)
    } else {
      file.path(here::here(), "outputs", "models", "final_model.rds")
    }
    model_pkg <- readRDS(model_path)
  }

  rf_model <- model_pkg$model
  smear    <- model_pkg$smear_factor
  q_mult   <- model_pkg$conformal_multiplier

  # Input validation
  if (!is.numeric(mileage) || is.na(mileage) || mileage < 0)
    stop("Mileage cannot be negative or missing")
  if (!is.numeric(engine_size_l) || is.na(engine_size_l) || engine_size_l <= 0)
    stop("Engine size must be positive and non-zero")
  if (!is.numeric(vehicle_age) || is.na(vehicle_age) || vehicle_age < 0)
    stop("Vehicle age cannot be negative")

  # Safe factor level assignment (fall back to 'Other' or last level if unseen)
  safe_factor <- function(val, valid_levels, fallback = "Other") {
    val_clean <- as.character(val)
    if (!is.na(val_clean) && val_clean %in% valid_levels) {
      factor(val_clean, levels = valid_levels)
    } else if (fallback %in% valid_levels) {
      factor(fallback, levels = valid_levels)
    } else {
      factor(valid_levels[1], levels = valid_levels)
    }
  }

  cond_f  <- safe_factor(condition_clean,    model_pkg$factor_levels$Condition_Clean, "Used")
  trans_f <- safe_factor(transmission_clean, model_pkg$factor_levels$Transmission_Clean, "Automatic")
  fuel_f  <- safe_factor(fuel_type_clean,    model_pkg$factor_levels$Fuel_Type_Clean, "Petrol")
  brand_f <- safe_factor(brand_grouped,      model_pkg$factor_levels$Brand_Grouped, "Other")
  model_f <- safe_factor(model_grouped,      model_pkg$factor_levels$Model_Grouped, "Other")

  v_age   <- as.numeric(vehicle_age)
  log_mil <- log(as.numeric(mileage) + 1)
  e_size  <- as.numeric(engine_size_l)

  new_data <- data.frame(
    Vehicle_Age         = v_age,
    Age_Squared         = v_age^2,
    Log_Mileage         = log_mil,
    Log_Mileage_Squared = log_mil^2,
    Engine_Size_L       = e_size,
    Engine_Squared      = e_size^2,
    Age_x_Log_Mileage   = v_age * log_mil,
    Condition_Clean     = cond_f,
    Transmission_Clean  = trans_f,
    Fuel_Type_Clean     = fuel_f,
    Brand_Grouped       = brand_f,
    Model_Grouped       = model_f,
    stringsAsFactors    = FALSE
  )

  # Predict using Random Forest (namespace-safe)
  log_pred <- if (requireNamespace("ranger", quietly = TRUE)) {
    ranger:::predict.ranger(rf_model, data = new_data)$predictions
  } else {
    predict(rf_model, data = new_data)$predictions
  }

  # Point estimate with smearing factor
  price_est <- exp(log_pred) * smear

  # Conformal 95% Prediction Interval (adaptive, strictly non-negative)
  pi_low  <- pmax(0, price_est * (1 - q_mult))
  pi_high <- price_est * (1 + q_mult)

  list(
    model_used          = "M7: Random Forest (Primary Predictive Engine)",
    estimated_price_lkr = round(as.numeric(price_est), 0),
    pi_lower_lkr        = round(as.numeric(pi_low), 0),
    pi_upper_lkr        = round(as.numeric(pi_high), 0),
    interval_method     = "Split Conformal Prediction (95% Nominal Coverage)",
    warning             = if (any(is.na(new_data))) "Some inputs were NA" else NULL
  )
}

# ---- 4. Test production prediction function ---------------------------------
sample_pred <- predict_price_lkr(
  vehicle_age        = 5,
  mileage            = 50000,
  engine_size_l      = 1.5,
  condition_clean    = "Used",
  transmission_clean = "Automatic",
  fuel_type_clean    = "Hybrid",
  brand_grouped      = "Toyota",
  model_grouped      = "Prius",
  model_pkg          = final_pkg
)

message(sprintf("Sample Prediction (Toyota Prius 5yr Hybrid): LKR %s",
                formatC(sample_pred$estimated_price_lkr, format = "f", digits = 0, big.mark = ",")))
message(sprintf("95%% Conformal PI: LKR %s — LKR %s",
                formatC(sample_pred$pi_lower_lkr, format = "f", digits = 0, big.mark = ","),
                formatC(sample_pred$pi_upper_lkr, format = "f", digits = 0, big.mark = ",")))

saveRDS(predict_price_lkr, file.path(MOD_DIR, "predict_price_fn.rds"))
message("Production prediction function saved: outputs/models/predict_price_fn.rds")

message("=== 15_final_model.R complete ===")
