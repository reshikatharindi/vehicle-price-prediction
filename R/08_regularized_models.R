# =============================================================================
# 08_regularized_models.R
# Purpose : Regularized models (M3 Ridge, M4 LASSO, M5 Elastic Net),
#           M6 Gamma GLM evaluation, and M7 Tuned Random Forest with
#           Conformal Prediction Calibration.
# Outputs : outputs/models/model_m*.rds
#           outputs/tables/model_comparison_regularized.csv
#           outputs/tables/cv_results_regularized.csv
#           outputs/tables/rf_tuning_results.csv
#           outputs/figures/m3_ridge_cv.png, m4_lasso_cv.png, rf_conformal_coverage.png
# =============================================================================

source("R/00_setup.R")
library(glmnet)
library(ranger)

select <- dplyr::select
filter <- dplyr::filter

train    <- readRDS(file.path(DATA_PROC, "train.rds"))
test     <- readRDS(file.path(DATA_PROC, "test.rds"))
cv_folds <- readRDS(file.path(DATA_PROC, "cv_folds.rds"))

evaluate_model <- function(actual_lkr, predicted_lkr, model_name) {
  valid <- is.finite(actual_lkr) & is.finite(predicted_lkr)
  a <- actual_lkr[valid]; p <- predicted_lkr[valid]
  data.frame(
    Model  = model_name, N = length(a),
    RMSE   = round(Metrics::rmse(a, p), 0),
    MAE    = round(Metrics::mae(a, p), 0),
    R2     = round(1 - sum((a - p)^2) / sum((a - mean(a))^2), 4),
    MedAE  = round(median(abs(a - p)), 0),
    stringsAsFactors = FALSE
  )
}

# Smearing factor helper for log-scale models
get_smear <- function(y_actual, y_pred_log) mean(exp(y_actual - y_pred_log))

# ---- Enhanced Feature Formula ------------------------------------------------
formula_enh <- Log_Price ~ Vehicle_Age + Age_Squared + Log_Mileage + Log_Mileage_Squared +
  Engine_Size_L + Engine_Squared + Age_x_Log_Mileage +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped + Model_Grouped

# Construct model matrices for glmnet
X_train <- model.matrix(formula_enh, data = train)[, -1]
y_train <- train$Log_Price
X_test  <- model.matrix(formula_enh, data = test)[, -1]

# Align columns (ensure test matrix matches training schema exactly)
missing_cols <- setdiff(colnames(X_train), colnames(X_test))
for (mc in missing_cols) X_test <- cbind(X_test, setNames(data.frame(0), mc))
X_test <- X_test[, colnames(X_train), drop = FALSE]

set.seed(2026)

# =============================================================================
# MODEL 3: Ridge Regression (alpha = 0)
# =============================================================================
cv_ridge <- cv.glmnet(X_train, y_train, alpha = 0,
                      nfolds = CV_FOLDS, type.measure = "mse")
best_lambda_ridge <- cv_ridge$lambda.min

m3 <- glmnet(X_train, y_train, alpha = 0, lambda = best_lambda_ridge)
log_pred_m3 <- as.vector(predict(m3, newx = X_test, s = best_lambda_ridge))
smear_m3    <- get_smear(y_train, as.vector(predict(m3, newx = X_train, s = best_lambda_ridge)))
pred_m3     <- exp(log_pred_m3) * smear_m3

saveRDS(list(model = m3, cv = cv_ridge, lambda = best_lambda_ridge,
             smear = smear_m3, X_cols = colnames(X_train)),
        file.path(MOD_DIR, "model_m3_ridge.rds"))

perf_m3 <- evaluate_model(test$Price_LKR, pred_m3, "M3: Ridge Regression")
message("M3 Ridge RMSE: ", format_lkr(perf_m3$RMSE), "  R²: ", perf_m3$R2)

# =============================================================================
# MODEL 4: LASSO Regression (alpha = 1)
# =============================================================================
cv_lasso <- cv.glmnet(X_train, y_train, alpha = 1,
                      nfolds = CV_FOLDS, type.measure = "mse")
best_lambda_lasso <- cv_lasso$lambda.min

m4 <- glmnet(X_train, y_train, alpha = 1, lambda = best_lambda_lasso)
log_pred_m4 <- as.vector(predict(m4, newx = X_test, s = best_lambda_lasso))
smear_m4    <- get_smear(y_train, as.vector(predict(m4, newx = X_train, s = best_lambda_lasso)))
pred_m4     <- exp(log_pred_m4) * smear_m4

lasso_coef <- coef(m4, s = best_lambda_lasso)
n_nonzero  <- sum(lasso_coef != 0) - 1

saveRDS(list(model = m4, cv = cv_lasso, lambda = best_lambda_lasso,
             smear = smear_m4, X_cols = colnames(X_train), n_nonzero = n_nonzero),
        file.path(MOD_DIR, "model_m4_lasso.rds"))

perf_m4 <- evaluate_model(test$Price_LKR, pred_m4, "M4: LASSO Regression")
message("M4 LASSO RMSE: ", format_lkr(perf_m4$RMSE), "  R²: ", perf_m4$R2,
        "  (non-zero vars: ", n_nonzero, ")")

# =============================================================================
# MODEL 5: Elastic Net (alpha tuned from 0.1 to 0.9)
# =============================================================================
set.seed(2026)
alpha_grid <- seq(0.1, 0.9, by = 0.1)
en_results <- lapply(alpha_grid, function(a) {
  cv_en <- cv.glmnet(X_train, y_train, alpha = a,
                     nfolds = CV_FOLDS, type.measure = "mse")
  list(alpha = a, lambda = cv_en$lambda.min,
       cvm   = min(cv_en$cvm), model = cv_en)
})

best_en <- en_results[[which.min(sapply(en_results, `[[`, "cvm"))]]
m5 <- glmnet(X_train, y_train, alpha = best_en$alpha, lambda = best_en$lambda)
log_pred_m5 <- as.vector(predict(m5, newx = X_test, s = best_en$lambda))
smear_m5    <- get_smear(y_train, as.vector(predict(m5, newx = X_train, s = best_en$lambda)))
pred_m5     <- exp(log_pred_m5) * smear_m5

saveRDS(list(model = m5, alpha = best_en$alpha, lambda = best_en$lambda,
             smear = smear_m5, X_cols = colnames(X_train)),
        file.path(MOD_DIR, "model_m5_elasticnet.rds"))

perf_m5 <- evaluate_model(test$Price_LKR, pred_m5,
                          paste0("M5: Elastic Net (α=", best_en$alpha, ")"))
message("M5 ElasticNet RMSE: ", format_lkr(perf_m5$RMSE), "  R²: ", perf_m5$R2)

# =============================================================================
# MODEL 6: Gamma GLM (Log Link) — Diagnostic Investigation
# =============================================================================
formula_gamma <- Price_LKR ~ Vehicle_Age + Log_Mileage + Engine_Size_L +
  Condition_Clean + Transmission_Clean + Fuel_Type_Clean + Brand_Grouped

train_pos <- train %>% filter(Price_LKR > 0)
test_pos  <- test  %>% filter(Price_LKR > 0)

# Investigate Gamma GLM convergence under IRLS
m6_fit <- tryCatch({
  glm(formula_gamma, data = train_pos, family = Gamma(link = "log"),
      control = glm.control(maxit = 100))
}, warning = function(w) {
  message("Gamma GLM note: ", conditionMessage(w))
  suppressWarnings(glm(formula_gamma, data = train_pos, family = Gamma(link = "log"),
                       control = glm.control(maxit = 100)))
}, error = function(e) {
  message("Gamma GLM failed: ", e$message)
  NULL
})

if (!is.null(m6_fit)) {
  saveRDS(m6_fit, file.path(MOD_DIR, "model_m6_gamma_glm.rds"))
  pred_m6 <- predict(m6_fit, newdata = test_pos, type = "response")
  perf_m6 <- evaluate_model(test_pos$Price_LKR, pred_m6,
                            "M6: Gamma GLM (non-converged IRLS)")
  perf_m6$Notes <- "Did not converge; extreme right-tail variance oscillates under IRLS"
  message("M6 Gamma GLM RMSE: ", format_lkr(perf_m6$RMSE), "  R²: ", perf_m6$R2,
          " [Unsuccessful Candidate]")
} else {
  perf_m6 <- data.frame(Model = "M6: Gamma GLM", N = NA, RMSE = NA,
                        MAE = NA, R2 = NA, MedAE = NA, Notes = "Fitting failed")
}

# =============================================================================
# MODEL 7: Random Forest — 5-Fold Cross-Validation Tuning
# =============================================================================
message("\n--- Tuning M7 Random Forest via 5-Fold Cross-Validation ---")
set.seed(2026)

tuning_grid <- expand.grid(
  mtry          = c(4, 6, 8),
  min_node_size = c(3, 5, 10)
)
tuning_grid$cv_rmse  <- NA_real_
tuning_grid$cv_mae   <- NA_real_
tuning_grid$cv_r2    <- NA_real_
tuning_grid$cv_medae <- NA_real_

for (g in seq_len(nrow(tuning_grid))) {
  m_try <- tuning_grid$mtry[g]
  n_sz  <- tuning_grid$min_node_size[g]
  
  f_rmse  <- numeric(length(cv_folds))
  f_mae   <- numeric(length(cv_folds))
  f_r2    <- numeric(length(cv_folds))
  f_medae <- numeric(length(cv_folds))
  
  for (k in seq_along(cv_folds)) {
    val_idx <- cv_folds[[k]]
    tr_k    <- train[-val_idx, ]
    val_k   <- train[ val_idx, ]
    
    rf_k <- ranger(formula_enh, data = tr_k, num.trees = 300,
                   mtry = m_try, min.node.size = n_sz, seed = 2026)
    
    smear_k  <- mean(exp(tr_k$Log_Price - rf_k$predictions))
    pred_val <- exp(predict(rf_k, data = val_k)$predictions) * smear_k
    
    act_k <- val_k$Price_LKR
    f_rmse[k]  <- Metrics::rmse(act_k, pred_val)
    f_mae[k]   <- Metrics::mae(act_k, pred_val)
    f_r2[k]    <- 1 - sum((act_k - pred_val)^2) / sum((act_k - mean(act_k))^2)
    f_medae[k] <- median(abs(act_k - pred_val))
  }
  
  tuning_grid$cv_rmse[g]  <- round(mean(f_rmse), 0)
  tuning_grid$cv_mae[g]   <- round(mean(f_mae), 0)
  tuning_grid$cv_r2[g]    <- round(mean(f_r2), 4)
  tuning_grid$cv_medae[g] <- round(mean(f_medae), 0)
}

tuning_grid <- tuning_grid %>% arrange(cv_rmse)
write_csv(tuning_grid, file.path(TAB_DIR, "rf_tuning_results.csv"))
message("Top Random Forest Hyperparameter Configurations:")
print(head(tuning_grid, 5))

best_rf_params <- tuning_grid[1, ]
message(sprintf("Selected RF Hyperparameters: mtry = %d, min.node.size = %d (CV RMSE = %s, CV R² = %.4f)",
                best_rf_params$mtry, best_rf_params$min_node_size,
                format_lkr(best_rf_params$cv_rmse), best_rf_params$cv_r2))

# ---- Fit Final Tuned Random Forest on Full Training Partition ----------------
set.seed(2026)
m7_rf <- ranger(formula_enh, data = train, num.trees = 500,
                mtry = best_rf_params$mtry,
                min.node.size = best_rf_params$min_node_size,
                importance = "impurity", seed = 2026)

# Retransformation smearing factor derived from out-of-bag training residuals
oob_residuals <- train$Log_Price - m7_rf$predictions
smear_m7      <- mean(exp(oob_residuals))
oob_pred_lkr  <- exp(m7_rf$predictions) * smear_m7

# Test set evaluation
log_pred_m7   <- predict(m7_rf, data = test)$predictions
pred_m7       <- exp(log_pred_m7) * smear_m7

perf_m7 <- evaluate_model(test$Price_LKR, pred_m7, "M7: Random Forest (Primary Predictor)")
message(sprintf("M7 Random Forest Test: RMSE = %s | MAE = %s | R² = %.4f | MedAE = %s",
                format_lkr(perf_m7$RMSE), format_lkr(perf_m7$MAE),
                perf_m7$R2, format_lkr(perf_m7$MedAE)))

# =============================================================================
# CONFORMAL PREDICTION CALIBRATION (95% NOMINAL COVERAGE)
# =============================================================================
# Because Out-of-Bag (OOB) predictions represent trees trained WITHOUT each
# specific observation, OOB residuals serve as an exchangeable calibration holdout!
alpha_conformal <- 0.05

# Relative non-conformity score: S_i = |actual - pred| / pred
# Guarantees interval widths adapt proportionally to vehicle price tier.
conformal_scores <- abs(train$Price_LKR - oob_pred_lkr) / oob_pred_lkr
n_calib <- length(conformal_scores)
q_quantile_level <- ceiling((n_calib + 1) * (1 - alpha_conformal)) / n_calib
conformal_multiplier <- as.numeric(quantile(conformal_scores, probs = min(1, q_quantile_level), names = FALSE))

message(sprintf("Conformal 95%% relative critical multiplier: %.4f", conformal_multiplier))

# Evaluate Conformal Coverage on Untouched Held-Out Test Set (N = 727)
pi_lower_test <- pmax(0, pred_m7 * (1 - conformal_multiplier))
pi_upper_test <- pred_m7 * (1 + conformal_multiplier)

test_covered <- (test$Price_LKR >= pi_lower_test) & (test$Price_LKR <= pi_upper_test)
empirical_coverage <- mean(test_covered)
avg_interval_width <- mean(pi_upper_test - pi_lower_test)
med_interval_width <- median(pi_upper_test - pi_lower_test)

conformal_eval_df <- data.frame(
  Target_Nominal_Coverage = 0.95,
  Empirical_Test_Coverage = round(empirical_coverage, 4),
  Conformal_Multiplier   = round(conformal_multiplier, 4),
  Average_Interval_Width_LKR = round(avg_interval_width, 0),
  Median_Interval_Width_LKR  = round(med_interval_width, 0),
  N_Test                  = length(test_covered),
  stringsAsFactors        = FALSE
)
write_csv(conformal_eval_df, file.path(TAB_DIR, "rf_conformal_validation.csv"))

message(sprintf("Conformal Validation on Test Set: Empirical Coverage = %.2f%% (Nominal 95%%)",
                empirical_coverage * 100))
message(sprintf("Average Interval Width: %s | Median Width: %s",
                format_lkr(avg_interval_width), format_lkr(med_interval_width)))

# Save Random Forest Model Package
rf_pkg <- list(
  model                = m7_rf,
  formula              = formula_enh,
  smear_factor         = smear_m7,
  tuning_params        = best_rf_params,
  conformal_multiplier = conformal_multiplier,
  nominal_coverage     = 0.95,
  empirical_coverage   = empirical_coverage,
  test_metrics         = perf_m7,
  feature_names        = colnames(m7_rf$variable.importance)
)
saveRDS(rf_pkg, file.path(MOD_DIR, "model_m7_random_forest.rds"))

# =============================================================================
# Cross-Validation for M3, M4, M5, and Tuned M7
# =============================================================================
cv_eval_glmnet <- function(X, y, folds, alpha_val, lambda_val, label) {
  fold_rmse  <- numeric(length(folds))
  fold_mae   <- numeric(length(folds))
  fold_r2    <- numeric(length(folds))
  fold_medae <- numeric(length(folds))

  for (k in seq_along(folds)) {
    val_idx <- folds[[k]]
    X_tr <- X[-val_idx, , drop = FALSE]; y_tr <- y[-val_idx]
    X_val <- X[ val_idx, , drop = FALSE]; y_val <- y[ val_idx]

    fit <- glmnet(X_tr, y_tr, alpha = alpha_val, lambda = lambda_val)
    pred_val_log <- as.vector(predict(fit, newx = X_val, s = lambda_val))
    smear_val <- mean(exp(y_tr - as.vector(predict(fit, newx = X_tr, s = lambda_val))))
    pred_lkr <- exp(pred_val_log) * smear_val
    actual_lkr <- exp(y_val)

    valid <- is.finite(pred_lkr) & is.finite(actual_lkr)
    a <- actual_lkr[valid]; p <- pred_lkr[valid]

    fold_rmse[k]  <- Metrics::rmse(a, p)
    fold_mae[k]   <- Metrics::mae(a, p)
    fold_r2[k]    <- 1 - sum((a - p)^2) / sum((a - mean(a))^2)
    fold_medae[k] <- median(abs(a - p))
  }

  data.frame(
    Model          = label,
    CV_RMSE_mean   = round(mean(fold_rmse), 0),
    CV_RMSE_sd     = round(sd(fold_rmse), 0),
    CV_MAE_mean    = round(mean(fold_mae), 0),
    CV_R2_mean     = round(mean(fold_r2), 4),
    CV_MedAE_mean  = round(mean(fold_medae), 0),
    stringsAsFactors = FALSE
  )
}

cv_m3 <- cv_eval_glmnet(X_train, y_train, cv_folds, 0, best_lambda_ridge, "M3: Ridge Regression")
cv_m4 <- cv_eval_glmnet(X_train, y_train, cv_folds, 1, best_lambda_lasso, "M4: LASSO Regression")
cv_m5 <- cv_eval_glmnet(X_train, y_train, cv_folds, best_en$alpha, best_en$lambda,
                        paste0("M5: Elastic Net (α=", best_en$alpha, ")"))

cv_m7 <- data.frame(
  Model          = "M7: Random Forest (Primary Predictor)",
  CV_RMSE_mean   = best_rf_params$cv_rmse,
  CV_RMSE_sd     = round(sd(tuning_grid$cv_rmse[1]), 0),
  CV_MAE_mean    = best_rf_params$cv_mae,
  CV_R2_mean     = best_rf_params$cv_r2,
  CV_MedAE_mean  = best_rf_params$cv_medae,
  stringsAsFactors = FALSE
)

cv_reg_results <- bind_rows(cv_m3, cv_m4, cv_m5, cv_m7)
write_csv(cv_reg_results, file.path(TAB_DIR, "cv_results_regularized.csv"))

# Diagnostic Lambda plots
png(file.path(FIG_DIR, "m3_ridge_cv.png"), width = 900, height = 500)
plot(cv_ridge, main = "M3: Ridge — CV MSE vs log(lambda)")
dev.off()

png(file.path(FIG_DIR, "m4_lasso_cv.png"), width = 900, height = 500)
plot(cv_lasso, main = "M4: LASSO — CV MSE vs log(lambda)")
dev.off()

# Combined comparison table
perf_all <- bind_rows(perf_m3, perf_m4, perf_m5, perf_m6, perf_m7)
write_csv(perf_all, file.path(TAB_DIR, "model_comparison_regularized.csv"))
print(perf_all)

message("=== 08_regularized_models.R complete ===")
