# =============================================================================
# 02_data_cleaning.R
# Purpose : Clean the raw dataset; log every decision; save cleaned CSV
# Outputs : data/processed/pavilion_motors_cleaned.csv
#           outputs/logs/cleaning_log.txt
# =============================================================================

source("R/00_setup.R")

cleaning_log <- character(0)
log_entry <- function(msg) {
  cleaning_log <<- c(cleaning_log, paste(Sys.time(), "|", msg))
  message(msg)
}

# ---- 1. Load raw data --------------------------------------------------------
df <- read_csv(file.path(DATA_RAW, RAW_CSV), show_col_types = FALSE)
log_entry(sprintf("Loaded raw data: %d rows x %d cols", nrow(df), ncol(df)))

# ---- 2. Preserve a copy of the original --------------------------------------
df_original <- df

# ---- 3. Standardise column names ---------------------------------------------
df <- df %>% janitor::clean_names(case = "title")
# Restore exact expected names
names(df) <- c("Brand", "Model", "Year_of_Manufacture", "Condition",
               "Transmission", "Fuel_Type", "Engine_Capacity",
               "Mileage", "Price_LKR")
log_entry("Column names standardised")

# ---- 4. Trim whitespace in character columns ---------------------------------
df <- df %>% mutate(across(where(is.character), str_squish))
log_entry("Whitespace trimmed from character columns")

# ---- 5. Fix data types -------------------------------------------------------
df <- df %>%
  mutate(
    Year_of_Manufacture = as.integer(Year_of_Manufacture),
    Engine_Capacity     = as.numeric(Engine_Capacity),
    Mileage             = as.numeric(Mileage),
    Price_LKR           = as.numeric(Price_LKR)
  )
log_entry("Data types corrected")

# ---- 6. Remove exact duplicates ----------------------------------------------
n_before <- nrow(df)
df <- df %>% distinct()
n_removed_dup <- n_before - nrow(df)
log_entry(sprintf("Exact duplicates removed: %d", n_removed_dup))

# ---- 7. Standardise Condition labels -----------------------------------------
# Observed messy levels: "Used", "Well-maintained...", "Brand New", "Import", etc.
df <- df %>%
  mutate(Condition_Clean = case_when(
    str_detect(str_to_lower(Condition), "brand new|brandnew|new") ~ "Brand New",
    str_detect(str_to_lower(Condition), "import")                 ~ "Import",
    str_detect(str_to_lower(Condition), "used|second")            ~ "Used",
    str_detect(str_to_lower(Condition),
               "well.maintain|maintain|good|excellent|fair|recondition") ~ "Used",
    TRUE ~ "Used"   # default messy descriptions to Used
  ))
log_entry("Condition labels standardised -> Condition_Clean")

# ---- 8. Standardise Transmission labels --------------------------------------
df <- df %>%
  mutate(Transmission_Clean = case_when(
    str_detect(str_to_lower(Transmission), "manual") ~ "Manual",
    TRUE ~ "Automatic"
  ))
log_entry("Transmission labels standardised -> Transmission_Clean")

# ---- 9. Standardise Fuel_Type labels -----------------------------------------
df <- df %>%
  mutate(Fuel_Type_Clean = case_when(
    str_detect(str_to_lower(Fuel_Type), "petrol|gasoline") ~ "Petrol",
    str_detect(str_to_lower(Fuel_Type), "diesel")          ~ "Diesel",
    str_detect(str_to_lower(Fuel_Type), "hybrid")          ~ "Hybrid",
    str_detect(str_to_lower(Fuel_Type), "electric")        ~ "Electric",
    TRUE ~ "Other"
  ))
log_entry("Fuel_Type labels standardised -> Fuel_Type_Clean")

# ---- 10. Derive Vehicle_Age ---------------------------------------------------
df <- df %>%
  mutate(Vehicle_Age = REFERENCE_YEAR - Year_of_Manufacture)
log_entry(paste("Vehicle_Age derived using reference year:", REFERENCE_YEAR))

# ---- 11. Derive Mileage_per_Year (only for age > 0) -------------------------
df <- df %>%
  mutate(Mileage_per_Year = if_else(Vehicle_Age > 0,
                                    Mileage / Vehicle_Age, NA_real_))
log_entry("Mileage_per_Year derived")

# ---- 12. Engine_Size_L (cc → litres) ----------------------------------------
# Engine_Capacity column appears to be in cc
df <- df %>%
  mutate(Engine_Size_L = Engine_Capacity / 1000)
log_entry("Engine_Size_L derived (Engine_Capacity / 1000)")

# ---- 13. Log transformations -------------------------------------------------
# Log_Mileage: log(mileage+1) to handle zeros
df <- df %>%
  mutate(
    Log_Mileage = log(Mileage + 1),
    Log_Price   = log(Price_LKR)
  )
log_entry("Log_Mileage and Log_Price derived")

# ---- 14. Handle missing values -----------------------------------------------
na_by_col <- colSums(is.na(df))
log_entry(sprintf("Missing values before treatment: %s",
  paste(names(na_by_col[na_by_col > 0]),
        na_by_col[na_by_col > 0], sep = "=", collapse = ", ")))

# IMPORTANT: Mileage imputation is intentionally deferred to 06_data_splitting.R
# where training-set-only medians are used. Imputing here would use the full
# dataset's median, introducing preprocessing leakage into the test partition.
# Missing mileage rows are flagged; they will be handled after train/test split.
if (sum(is.na(df$Mileage)) > 0) {
  n_miss_mileage <- sum(is.na(df$Mileage))
  df <- df %>% mutate(flag_missing_mileage = is.na(Mileage))
  log_entry(sprintf("Missing Mileage flagged for deferred training-only imputation: %d rows", n_miss_mileage))
} else {
  df <- df %>% mutate(flag_missing_mileage = FALSE)
}

# Re-derive Log_Mileage and Mileage_per_Year (NA where Mileage is missing)
df <- df %>%
  mutate(
    Log_Mileage      = log(Mileage + 1),
    Mileage_per_Year = if_else(Vehicle_Age > 0 & !is.na(Mileage), Mileage / Vehicle_Age, NA_real_)
  )


# ---- 15. Remove rows with missing Price_LKR (cannot impute target) ----------
n_before <- nrow(df)
df <- df %>% filter(!is.na(Price_LKR))
log_entry(sprintf("Rows with missing Price_LKR removed: %d", n_before - nrow(df)))

# ---- 16. Flag suspicious observations (not removed automatically) ------------
df <- df %>%
  mutate(
    flag_zero_price    = Price_LKR == 0,
    flag_low_price     = Price_LKR < 100000,       # < 100k LKR
    flag_high_mileage  = Mileage > 500000,
    flag_future_year   = Year_of_Manufacture > REFERENCE_YEAR,
    flag_old_year      = Year_of_Manufacture < 1960,
    flag_large_engine  = Engine_Capacity > 5000     # > 5 litres
  )

suspicious_count <- df %>%
  summarise(across(starts_with("flag_"), sum, na.rm = TRUE))
log_entry("Suspicious observation flags added")
log_entry(paste(capture.output(print(suspicious_count)), collapse = "\n"))

# ---- 17. Analytical exclusions and demonstrable typo correction ------------
# Demonstrable data entry typos (10x extra zero in asking price on online portal):
# - 2013 Mitsubishi Montero: listed at 255M LKR (all 7 other 2013 Monteros are 20M-26.85M LKR; exact 10x typo for 25.5M)
# - 2013 BMW 520d: listed at 169M LKR (all 6 other 2013 520d are 17.9M-22.0M LKR; exact 10x typo for 16.9M)
# Legitimate luxury vehicles (2024-2026 Range Rover, G-Wagon, Bentley) are strictly preserved.
df <- df %>%
  mutate(
    Price_LKR = case_when(
      Brand == "Mitsubishi" & Model == "Montero" & Year_of_Manufacture == 2013 & Price_LKR == 255000000 ~ 25500000,
      Brand == "BMW" & Model == "520d" & Year_of_Manufacture == 2013 & Price_LKR == 169000000 ~ 16900000,
      TRUE ~ Price_LKR
    ),
    Log_Price = log(Price_LKR)
  )
log_entry("Corrected 2 demonstrable 10x price entry typos (2013 Montero 255M->25.5M; 2013 BMW 520d 169M->16.9M); genuine luxury vehicles preserved")

# Exclude future-year vehicles (impossible manufacturing year)
n_future <- sum(df$flag_future_year, na.rm = TRUE)
df_clean <- df %>% filter(!flag_future_year)
log_entry(sprintf("Future-year vehicles excluded: %d (Year > %d)",
                  n_future, REFERENCE_YEAR))

# Exclude zero-price rows
n_zero <- sum(df_clean$flag_zero_price, na.rm = TRUE)
df_clean <- df_clean %>% filter(!flag_zero_price)
log_entry(sprintf("Zero-price rows excluded: %d", n_zero))

# Log final counts
log_entry(sprintf("Final cleaned dataset: %d rows x %d cols",
                  nrow(df_clean), ncol(df_clean)))

# ---- 18. Save cleaned dataset ------------------------------------------------
write_csv(df_clean, file.path(DATA_PROC, CLEANED_CSV))
log_entry(paste("Cleaned dataset saved:", file.path(DATA_PROC, CLEANED_CSV)))

# ---- 19. Save cleaning log ---------------------------------------------------
writeLines(cleaning_log, file.path(LOG_DIR, "cleaning_log.txt"))
message("=== 02_data_cleaning.R complete ===")
