# =============================================================================
# 05_feature_engineering.R
# Purpose : Deterministic feature engineering (strictly observation-level,
#           preserving zero data leakage prior to train/test partitioning)
# Outputs : data/processed/features_deterministic.rds
# =============================================================================

source("R/00_setup.R")
select <- dplyr::select
filter <- dplyr::filter

df <- read_csv(file.path(DATA_PROC, CLEANED_CSV), show_col_types = FALSE)

# ---- 1. Verify required cleaned columns -------------------------------------
required_cols <- c("Price_LKR", "Condition_Clean", "Transmission_Clean",
                   "Fuel_Type_Clean", "Year_of_Manufacture", "Mileage", "Engine_Capacity")
for (col in required_cols) {
  if (!col %in% names(df)) stop("Missing required column: ", col)
}

# ---- 2. Deterministic feature transformations --------------------------------
# These transformations depend solely on individual vehicle characteristics
# and do not estimate any population or sample parameters.
df_feat <- df %>%
  mutate(
    # Core variables
    Vehicle_Age         = REFERENCE_YEAR - Year_of_Manufacture,
    Log_Price           = log(Price_LKR),
    Log_Mileage         = log(Mileage + 1),
    Engine_Size_L       = Engine_Capacity / 1000,
    
    # Polynomial curvature terms (diminishing marginal depreciation)
    Age_Squared         = Vehicle_Age^2,
    Log_Mileage_Squared = Log_Mileage^2,
    Engine_Squared      = Engine_Size_L^2,
    
    # Interactive term (usage decay moderated by vehicle age)
    Age_x_Log_Mileage   = Vehicle_Age * Log_Mileage,
    
    # Powertrain indicator
    Is_Electric         = if_else(Fuel_Type_Clean == "Electric", 1, 0)
  ) %>%
  filter(is.finite(Log_Price), is.finite(Log_Mileage), !is.na(Vehicle_Age))

message(sprintf("Deterministic feature engineering complete: %d rows x %d cols",
                nrow(df_feat), ncol(df_feat)))

saveRDS(df_feat, file.path(DATA_PROC, "features_deterministic.rds"))
message("Saved features_deterministic.rds")

message("=== 05_feature_engineering.R complete ===")
