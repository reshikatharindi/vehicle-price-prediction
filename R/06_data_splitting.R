# =============================================================================
# 06_data_splitting.R
# Purpose : Create reproducible 80/20 train-test split, perform training-based
#           groupings & scaling (Zero Data Leakage), and generate CV folds.
# Outputs : data/processed/train.rds, test.rds, cv_folds.rds, model_features.rds
#           outputs/models/factor_levels.rds, scaling_params.rds
# =============================================================================

source("R/00_setup.R")
select <- dplyr::select
filter <- dplyr::filter

df <- readRDS(file.path(DATA_PROC, "features_deterministic.rds"))
set.seed(2026)

# ---- 1. Stratified Partition (80% Train, 20% Test) --------------------------
n <- nrow(df)
idx <- createDataPartition(df$Condition_Clean,
                            p     = TRAIN_PROP,
                            list  = FALSE,
                            times = 1)

train_raw <- df[ idx, ]
test_raw  <- df[-idx, ]

# Verify zero overlap
if (length(intersect(as.vector(idx), setdiff(seq_len(n), as.vector(idx)))) > 0) {
  stop("FATAL: Partition overlap detected between train and test sets!")
}
message(sprintf("Training partition : %d rows (%.1f%%)", nrow(train_raw), nrow(train_raw)/n*100))
message(sprintf("Testing partition  : %d rows (%.1f%%)", nrow(test_raw),  nrow(test_raw)/n*100))

# ---- 2. Training-Only Categorical Groupings (ZERO DATA LEAKAGE) --------------
# All grouping thresholds and frequency counts are estimated strictly on train_raw!

# A. Common Brands (threshold: n >= 25 in training)
brand_counts <- train_raw %>% count(Brand, sort = TRUE)
common_brands <- brand_counts %>% filter(n >= 25) %>% pull(Brand)
message("Training-derived common brands (n >= 25): ", length(common_brands), " brands")

# B. Top Vehicle Models (threshold: n >= 12 in training)
model_counts <- train_raw %>% count(Brand, Model, sort = TRUE) %>% filter(n >= 12)
valid_models <- paste(model_counts$Brand, model_counts$Model)
message("Training-derived top vehicle models (n >= 12): ", nrow(model_counts), " models")

# Transform datasets using training definitions
apply_groupings <- function(d) {
  d %>%
    mutate(
      Brand_Grouped = if_else(Brand %in% common_brands, Brand, "Other"),
      Brand_Model   = paste(Brand, Model),
      Model_Grouped = if_else(Brand_Model %in% valid_models, Model, "Other")
    )
}

train_df <- apply_groupings(train_raw)
test_df  <- apply_groupings(test_raw)

# ---- 2b. Deferred Mileage Imputation (Training-Only Parameters) ---------------
# Mileage imputation parameters are computed ONLY on the training partition,
# then applied to the test set. This prevents preprocessing leakage.
if (any(is.na(train_df$Mileage)) || any(is.na(test_df$Mileage))) {
  # Compute group medians using training data only
  mileage_group_medians <- train_df %>%
    group_by(Brand, Fuel_Type_Clean) %>%
    summarise(group_median_mileage = median(Mileage, na.rm = TRUE), .groups = "drop")

  # Compute global training median as fallback
  global_median_mileage <- median(train_df$Mileage, na.rm = TRUE)

  # Imputation function using training-derived parameters
  impute_mileage <- function(d, group_medians, global_med) {
    d %>%
      left_join(group_medians, by = c("Brand", "Fuel_Type_Clean")) %>%
      mutate(
        Mileage = case_when(
          !is.na(Mileage) ~ Mileage,
          !is.na(group_median_mileage) ~ group_median_mileage,
          TRUE ~ global_med
        ),
        Log_Mileage      = log(Mileage + 1),
        Mileage_per_Year = if_else(Vehicle_Age > 0, Mileage / Vehicle_Age, 0)
      ) %>%
      select(-group_median_mileage)
  }

  train_df <- impute_mileage(train_df, mileage_group_medians, global_median_mileage)
  test_df  <- impute_mileage(test_df,  mileage_group_medians, global_median_mileage)

  message(sprintf("Training-only mileage imputation applied: global median = %.0f km", global_median_mileage))
}

# ---- 3. Factor Level Harmonization (Strictly Training-Bound) ----------------
cat_cols <- c("Brand_Grouped", "Model_Grouped", "Condition_Clean",
              "Transmission_Clean", "Fuel_Type_Clean")

# Factorize training set
for (col in cat_cols) {
  train_df[[col]] <- factor(train_df[[col]])
}

# Apply training factor levels to test set; unknown levels become "Other"
for (col in cat_cols) {
  tr_levels <- levels(train_df[[col]])
  test_vals <- as.character(test_df[[col]])
  test_vals[!test_vals %in% tr_levels] <- "Other"
  test_df[[col]] <- factor(test_vals, levels = tr_levels)
}

# Save factor levels metadata
factor_levels <- lapply(cat_cols, function(col) levels(train_df[[col]]))
names(factor_levels) <- cat_cols
factor_levels[["top_models_tbl"]] <- model_counts
factor_levels[["common_brands"]]  <- common_brands
saveRDS(factor_levels, file.path(MOD_DIR, "factor_levels.rds"))
message("Factor levels and model mappings saved (derived strictly from training)")

# ---- 4. Numeric Scaling Parameters (Training-Set Only) ----------------------
num_predictors <- c("Vehicle_Age", "Age_Squared", "Mileage", "Log_Mileage",
                    "Log_Mileage_Squared", "Engine_Capacity", "Engine_Size_L",
                    "Engine_Squared", "Age_x_Log_Mileage")

train_means <- colMeans(train_df[, num_predictors], na.rm = TRUE)
train_sds   <- apply(train_df[, num_predictors], 2, sd, na.rm = TRUE)

saveRDS(list(means = train_means, sds = train_sds),
        file.path(MOD_DIR, "scaling_params.rds"))
message("Scaling parameters saved (training set only)")

# Save imputation parameters if they were computed
if (exists("mileage_group_medians")) {
  imputation_params <- list(
    mileage_group_medians  = mileage_group_medians,
    global_median_mileage  = global_median_mileage
  )
  saveRDS(imputation_params, file.path(MOD_DIR, "imputation_params.rds"))
  message("Mileage imputation parameters saved (training-derived, zero-leakage)")
}

# ---- 5. Cross-Validation Folds (Training-Set Only) --------------------------
set.seed(2026)
cv_folds <- createFolds(train_df$Condition_Clean,
                        k = CV_FOLDS,
                        list = TRUE,
                        returnTrain = FALSE)
message(sprintf("Created %d-fold stratified CV folds on training partition", CV_FOLDS))
saveRDS(cv_folds, file.path(DATA_PROC, "cv_folds.rds"))

# ---- 6. Save Partitioned Data Artifacts -------------------------------------
saveRDS(train_df, file.path(DATA_PROC, "train.rds"))
saveRDS(test_df,  file.path(DATA_PROC, "test.rds"))
write_csv(train_df, file.path(DATA_PROC, "train.csv"))
write_csv(test_df,  file.path(DATA_PROC, "test.csv"))

# Combined model_features for backward compatibility with tests
df_model_features <- bind_rows(
  train_df %>% mutate(Split = "Train"),
  test_df  %>% mutate(Split = "Test")
)
saveRDS(df_model_features, file.path(DATA_PROC, "model_features.rds"))
write_csv(df_model_features, file.path(DATA_PROC, "model_features.csv"))

message("=== 06_data_splitting.R complete ===")
