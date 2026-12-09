# =============================================================================
# 07_baseline_models.R
# Purpose : Fit Models 0, 1, 2 — Baseline, MLR, and Log-Linear Regressions
#           Evaluates both original baseline M2 and Enhanced M2
# Outputs : outputs/models/model_*.rds, outputs/tables/model_comparison_baseline.csv
# =============================================================================

source("R/00_setup.R")
select <- dplyr::select
filter <- dplyr::filter

train <- readRDS(file.path(DATA_PROC, "train.rds"))
test  <- readRDS(file.path(DATA_PROC, "test.rds"))

# Helper: evaluate model on original LKR scale across all valid test observations
evaluate_model <- function(actual_lkr, predicted_lkr, model_name) {
  valid <- is.finite(actual_lkr) & is.finite(predicted_lkr)
  a <- actual_lkr[valid]
  p <- predicted_lkr[valid]
  data.frame(
    Model        = model_name,
    N            = length(a),
    RMSE         = round(Metrics::rmse(a, p), 0),
    MAE          = round(Metrics::mae(a, p), 0),
    R2           = round(1 - sum((a - p)^2) / sum((a - mean(a))^2), 4),
    MedAE        = round(median(abs(a - p)), 0),
    stringsAsFactors = FALSE
  )
}

perf_list <- list()

# =============================================================================
# MODEL 0: Naive Baseline (median training price)
# =============================================================================

median_price <- median(train$Price_LKR, na.rm = TRUE)
pred_m0_test <- rep(median_price, nrow(test))

perf_m0 <- evaluate_model(test$Price_LKR, pred_m0_test, "M0: Median Baseline")
perf_list[["M0"]] <- perf_m0
message("M0 RMSE: ", format_lkr(perf_m0$RMSE), "  MAE: ", format_lkr(perf_m0$MAE))

# =============================================================================
# MODEL 1: Multiple Linear Regression (MLR) on raw price
# =============================================================================

formula_mlr <- Price_LKR ~ Vehicle_Age + Log_Mileage + Engine_Size_L +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped

m1 <- lm(formula_mlr, data = train)
saveRDS(m1, file.path(MOD_DIR, "model_m1_mlr.rds"))

# Fix for M1 evaluation consistency: clamp negative predicted prices to 100,000 LKR
# (scrap/floor vehicle value) rather than setting to NA, keeping full N = 727 sample.
raw_pred_m1 <- predict(m1, newdata = test)
pred_m1_test <- pmax(raw_pred_m1, 100000)

perf_m1 <- evaluate_model(test$Price_LKR, pred_m1_test, "M1: MLR (raw price)")
perf_list[["M1"]] <- perf_m1
message("M1 RMSE: ", format_lkr(perf_m1$RMSE), "  R²: ", perf_m1$R2, "  (N=", perf_m1$N, ")")

m1_summ <- capture.output(summary(m1))
writeLines(m1_summ, file.path(TAB_DIR, "m1_mlr_summary.txt"))

# =============================================================================
# MODEL 2 (Baseline): Original Log-Linear Regression (7 predictors)
# =============================================================================

formula_log_base <- Log_Price ~ Vehicle_Age + Log_Mileage + Engine_Size_L +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped

m2_base <- lm(formula_log_base, data = train)
saveRDS(m2_base, file.path(MOD_DIR, "model_m2_base_loglin.rds"))

log_pred_m2_base <- predict(m2_base, newdata = test)
train_res_m2_base <- residuals(m2_base)
smear_m2_base <- mean(exp(train_res_m2_base))
pred_m2_base_test <- exp(log_pred_m2_base) * smear_m2_base

perf_m2_base <- evaluate_model(test$Price_LKR, pred_m2_base_test,
                               "M2: Log-Linear (original 7-pred)")
perf_list[["M2_Base"]] <- perf_m2_base
message("M2 Original RMSE: ", format_lkr(perf_m2_base$RMSE), "  R²: ", perf_m2_base$R2)

# =============================================================================
# MODEL 2 (Enhanced): Enhanced Log-Linear Regression
# Includes: Model_Grouped + Age^2 + Log_Mileage^2 + Engine^2 + Age:Log_Mileage
# =============================================================================

formula_log_enh <- Log_Price ~ Vehicle_Age + Age_Squared + Log_Mileage + Log_Mileage_Squared +
  Engine_Size_L + Engine_Squared + Age_x_Log_Mileage +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped + Model_Grouped

m2_enh <- lm(formula_log_enh, data = train)
saveRDS(m2_enh, file.path(MOD_DIR, "model_m2_loglin.rds"))

log_pred_m2_enh <- predict(m2_enh, newdata = test)
train_res_m2_enh <- residuals(m2_enh)
smear_m2_enh <- mean(exp(train_res_m2_enh))
pred_m2_enh_test <- exp(log_pred_m2_enh) * smear_m2_enh

perf_m2_enh <- evaluate_model(test$Price_LKR, pred_m2_enh_test,
                              "M2: Enhanced Log-Linear (selected)")
perf_list[["M2_Enhanced"]] <- perf_m2_enh
message("M2 Enhanced RMSE: ", format_lkr(perf_m2_enh$RMSE), "  R²: ", perf_m2_enh$R2,
        "  MedAE: ", format_lkr(perf_m2_enh$MedAE))

m2_summ <- capture.output(summary(m2_enh))
writeLines(m2_summ, file.path(TAB_DIR, "m2_loglin_summary.txt"))

# =============================================================================
# Cross-Validation for Baseline Models
# =============================================================================

cv_folds <- readRDS(file.path(DATA_PROC, "cv_folds.rds"))

cv_eval <- function(formula_obj, df_train, folds, log_target = FALSE,
                    model_label = "Model") {
  fold_rmse  <- numeric(length(folds))
  fold_mae   <- numeric(length(folds))
  fold_r2    <- numeric(length(folds))
  fold_medae <- numeric(length(folds))

  for (k in seq_along(folds)) {
    val_idx  <- folds[[k]]
    tr_fold  <- df_train[-val_idx, ]
    val_fold <- df_train[ val_idx, ]

    fit <- lm(formula_obj, data = tr_fold)
    pred_val <- predict(fit, newdata = val_fold)

    if (log_target) {
      smear <- mean(exp(residuals(fit)))
      pred_lkr <- exp(pred_val) * smear
    } else {
      pred_lkr <- pmax(pred_val, 100000)
    }

    actual <- val_fold$Price_LKR
    valid  <- is.finite(pred_lkr) & is.finite(actual)
    a <- actual[valid]
    p <- pred_lkr[valid]

    fold_rmse[k]  <- Metrics::rmse(a, p)
    fold_mae[k]   <- Metrics::mae(a, p)
    fold_r2[k]    <- 1 - sum((a - p)^2) / sum((a - mean(a))^2)
    fold_medae[k] <- median(abs(a - p))
  }

  data.frame(
    Model          = model_label,
    CV_RMSE_mean   = round(mean(fold_rmse), 0),
    CV_RMSE_sd     = round(sd(fold_rmse), 0),
    CV_MAE_mean    = round(mean(fold_mae), 0),
    CV_R2_mean     = round(mean(fold_r2), 4),
    CV_MedAE_mean  = round(mean(fold_medae), 0),
    stringsAsFactors = FALSE
  )
}

cv_m1       <- cv_eval(formula_mlr, train, cv_folds, FALSE, "M1: MLR (raw price)")
cv_m2_base  <- cv_eval(formula_log_base, train, cv_folds, TRUE,  "M2: Log-Linear (original 7-pred)")
cv_m2_enh   <- cv_eval(formula_log_enh,  train, cv_folds, TRUE,  "M2: Enhanced Log-Linear (selected)")

cv_results <- bind_rows(cv_m1, cv_m2_base, cv_m2_enh)
write_csv(cv_results, file.path(TAB_DIR, "cv_results_baseline.csv"))
message("Baseline CV results saved")
print(cv_results)

# =============================================================================
# Save comparison table
# =============================================================================
perf_df <- bind_rows(perf_list)
write_csv(perf_df, file.path(TAB_DIR, "model_comparison_baseline.csv"))
message("Baseline model comparison saved")
print(perf_df)

message("=== 07_baseline_models.R complete ===")
