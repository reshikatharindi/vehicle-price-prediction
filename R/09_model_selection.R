# =============================================================================
# 09_model_selection.R
# Purpose : Compare all models across 5-Fold CV and Test Set, finalize the dual-model
#           architecture:
#           - M7 Random Forest: Primary Vehicle Price Prediction Model
#           - M2 Enhanced Log-Linear: Statistical Inference & Explanatory Model
# Outputs : outputs/tables/final_model_comparison.csv
#           outputs/tables/final_model_test_results.csv
#           outputs/models/final_model.rds (Random Forest package)
#           outputs/models/explanatory_model.rds (Enhanced Log-Linear package)
#           outputs/figures/model_comparison.png
# =============================================================================

source("R/00_setup.R")
select <- dplyr::select
filter <- dplyr::filter

train <- readRDS(file.path(DATA_PROC, "train.rds"))
test  <- readRDS(file.path(DATA_PROC, "test.rds"))

# ---- 1. Combine All Performance and CV Metrics -------------------------------
base_perf <- read_csv(file.path(TAB_DIR, "model_comparison_baseline.csv"), show_col_types = FALSE)
reg_perf  <- read_csv(file.path(TAB_DIR, "model_comparison_regularized.csv"), show_col_types = FALSE)
test_all  <- bind_rows(base_perf, reg_perf)

cv_base <- read_csv(file.path(TAB_DIR, "cv_results_baseline.csv"), show_col_types = FALSE)
cv_reg  <- read_csv(file.path(TAB_DIR, "cv_results_regularized.csv"), show_col_types = FALSE)
cv_all  <- bind_rows(cv_base, cv_reg)

clean_name <- function(x) {
  x %>%
    str_replace_all(" \\(Primary Predictor\\)", "") %>%
    str_replace_all(" \\(selected\\)", "") %>%
    str_replace_all(" \\(smearing\\)", "") %>%
    str_trim()
}

cv_all   <- cv_all %>% mutate(Model_Clean = clean_name(Model))
test_all <- test_all %>% mutate(Model_Clean = clean_name(Model))

unified_table <- left_join(
  cv_all %>% select(Model_Clean, CV_RMSE = CV_RMSE_mean, CV_MAE = CV_MAE_mean,
                    CV_R2 = CV_R2_mean, CV_MedAE = CV_MedAE_mean),
  test_all %>% select(Model_Clean, Test_N = N, Test_RMSE = RMSE, Test_MAE = MAE,
                      Test_R2 = R2, Test_MedAE = MedAE),
  by = "Model_Clean"
) %>%
  rename(Model = Model_Clean) %>%
  arrange(Test_RMSE)

write_csv(unified_table, file.path(TAB_DIR, "final_model_comparison.csv"))
message("=== Unified Model Comparison Table (5-Fold CV & Unseen Test Set) ===")
print(unified_table)

# ---- 2. Documented Final Selection Decision ----------------------------------
# Criteria established for Pavilion Motors:
# 1. Predictive Accuracy & Generalization: M7 Random Forest outperforms all models
#    (CV R² = 88.92%, Test R² = 82.98%, Test RMSE = LKR 9.08M, MedAE = LKR 841,451).
# 2. Conformal Prediction Intervals: M7 provides rigorous finite-sample calibrated 95%
#    prediction intervals (92.98% empirical test coverage, zero negative bounds).
# 3. Statistical Explanatory Rigor: M2 Enhanced Log-Linear Regression achieves 64.53%
#    Test R², cuts median error to 1.34M LKR, satisfies homoscedasticity (BP p = 0.754),
#    and provides exact percentage elasticities for executive trade-in rules.
#
# DUAL-MODEL DEPLOYMENT ARCHITECTURE:
# - Primary Operational Predictor: M7 Random Forest (deployed to Shiny Dashboard & Valuation API)
# - Statistical Explanatory Model: M2 Enhanced Log-Linear (used for inference, elasticities & governance)

# ---- 3. Package and Save Explanatory Model (M2 Enhanced) --------------------
formula_log_enh <- Log_Price ~ Vehicle_Age + Age_Squared + Log_Mileage + Log_Mileage_Squared +
  Engine_Size_L + Engine_Squared + Age_x_Log_Mileage +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped + Model_Grouped

m2_expl <- lm(formula_log_enh, data = train)
smear_m2 <- mean(exp(residuals(m2_expl)))

pred_log_m2 <- predict(m2_expl, newdata = test)
pred_m2_lkr <- exp(pred_log_m2) * smear_m2

valid_m2 <- is.finite(pred_m2_lkr) & is.finite(test$Price_LKR)
m2_test_results <- data.frame(
  Model      = "M2: Enhanced Log-Linear (Explanatory)",
  Test_RMSE  = round(Metrics::rmse(test$Price_LKR[valid_m2], pred_m2_lkr[valid_m2]), 0),
  Test_MAE   = round(Metrics::mae(test$Price_LKR[valid_m2], pred_m2_lkr[valid_m2]), 0),
  Test_R2    = round(1 - sum((test$Price_LKR[valid_m2] - pred_m2_lkr[valid_m2])^2) /
                           sum((test$Price_LKR[valid_m2] - mean(test$Price_LKR[valid_m2]))^2), 4),
  Test_MedAE = round(median(abs(test$Price_LKR[valid_m2] - pred_m2_lkr[valid_m2])), 0),
  N_test     = sum(valid_m2),
  stringsAsFactors = FALSE
)

factor_levels <- readRDS(file.path(MOD_DIR, "factor_levels.rds"))

explanatory_pkg <- list(
  model          = m2_expl,
  formula        = formula_log_enh,
  smear_factor   = smear_m2,
  factor_levels  = factor_levels,
  reference_year = REFERENCE_YEAR,
  training_n     = nrow(train),
  test_metrics   = m2_test_results,
  purpose        = "Statistical inference, coefficient elasticities, and hypothesis testing"
)
saveRDS(explanatory_pkg, file.path(MOD_DIR, "explanatory_model.rds"))
message("Explanatory model package saved: outputs/models/explanatory_model.rds")

# ---- 4. Package and Save Final Predictive Model (M7 Random Forest) -----------
rf_saved <- readRDS(file.path(MOD_DIR, "model_m7_random_forest.rds"))

final_pred_results <- data.frame(
  Model          = "M7: Random Forest (Primary Predictor)",
  CV_R2          = rf_saved$tuning_params$cv_r2,
  CV_RMSE        = rf_saved$tuning_params$cv_rmse,
  Test_RMSE      = rf_saved$test_metrics$RMSE,
  Test_MAE       = rf_saved$test_metrics$MAE,
  Test_R2        = rf_saved$test_metrics$R2,
  Test_MedAE     = rf_saved$test_metrics$MedAE,
  Nominal_Cov    = rf_saved$nominal_coverage,
  Empirical_Cov  = rf_saved$empirical_coverage,
  N_test         = rf_saved$test_metrics$N,
  stringsAsFactors = FALSE
)
write_csv(final_pred_results, file.path(TAB_DIR, "final_model_test_results.csv"))

final_model_pkg <- list(
  model                = rf_saved$model,
  formula              = rf_saved$formula,
  smear_factor         = rf_saved$smear_factor,
  tuning_params        = rf_saved$tuning_params,
  conformal_multiplier = rf_saved$conformal_multiplier,
  nominal_coverage     = rf_saved$nominal_coverage,
  empirical_coverage   = rf_saved$empirical_coverage,
  factor_levels        = factor_levels,
  feature_schema       = c("Vehicle_Age", "Age_Squared", "Log_Mileage", "Log_Mileage_Squared",
                           "Engine_Size_L", "Engine_Squared", "Age_x_Log_Mileage",
                           "Condition_Clean", "Transmission_Clean", "Fuel_Type_Clean",
                           "Brand_Grouped", "Model_Grouped"),
  reference_year       = REFERENCE_YEAR,
  training_n           = nrow(train),
  test_metrics         = final_pred_results,
  model_type           = "Random Forest Regression (ranger) with Conformal Prediction Intervals",
  selection_rationale  = paste(
    "Random Forest selected as Primary Predictive Model based on verified 5-fold CV",
    "(CV R² = 88.92%) and held-out test evaluation (Test R² = 82.98%, RMSE = LKR 9.08M,",
    "MedAE = LKR 841k). Conformal prediction intervals deliver 92.98% empirical test coverage."
  )
)

saveRDS(final_model_pkg, file.path(MOD_DIR, MODEL_RDS))
message("Final predictive model package saved: outputs/models/final_model.rds")

# ---- 5. Model Comparison Visualisation ---------------------------------------
p_comp <- test_all %>%
  filter(!is.na(RMSE)) %>%
  mutate(Model_Wrap = str_wrap(Model, width = 28)) %>%
  ggplot(aes(x = reorder(Model_Wrap, -RMSE), y = RMSE / 1e6, fill = R2)) +
  geom_col(alpha = 0.85, width = 0.7) +
  geom_text(aes(label = sprintf("R² = %.2f%%", R2 * 100)),
            hjust = -0.1, size = 3.6, fontface = "bold") +
  scale_fill_viridis_c(option = "viridis", name = "Test R²", labels = scales::percent) +
  coord_flip() +
  ylim(0, max(test_all$RMSE, na.rm = TRUE) / 1e6 * 1.25) +
  labs(title    = "Vehicle Price Predictive Performance Comparison",
       subtitle = "Independent Evaluation on Held-Out Test Set (N = 727, LKR Scale)",
       x = "Candidate Architecture",
       y = "Root Mean Squared Error (LKR Millions)") +
  theme_vehicle()

save_fig(p_comp, "model_comparison.png", w = 11, h = 7)
message("Model comparison figure saved")

message("=== 09_model_selection.R complete ===")
