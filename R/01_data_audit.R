# =============================================================================
# 01_data_audit.R
# Purpose : Load raw CSV, perform initial audit, verify dataset facts
# Outputs : outputs/logs/data_audit.txt, outputs/tables/data_summary.csv
# =============================================================================

source("R/00_setup.R")

# ---- 1. Load raw data --------------------------------------------------------
raw_path <- file.path(DATA_RAW, RAW_CSV)
if (!file.exists(raw_path)) stop("Raw CSV not found: ", raw_path)

df_raw <- read_csv(raw_path, show_col_types = FALSE)
message("Rows loaded: ", nrow(df_raw))
message("Columns    : ", ncol(df_raw))
message("Column names: ", paste(names(df_raw), collapse = ", "))

# ---- 2. Verify dataset facts (per project brief) ----------------------------
audit_log <- list()
audit_log[["n_rows"]]    <- nrow(df_raw)
audit_log[["n_cols"]]    <- ncol(df_raw)
audit_log[["col_names"]] <- names(df_raw)

# Check expected columns
expected_cols <- c("Brand", "Model", "Year_of_Manufacture", "Condition",
                   "Transmission", "Fuel_Type", "Engine_Capacity",
                   "Mileage", "Price_LKR")
missing_cols <- setdiff(expected_cols, names(df_raw))
audit_log[["missing_expected_cols"]] <- if (length(missing_cols) == 0)
  "None" else paste(missing_cols, collapse = ", ")

# ---- 3. Variable types -------------------------------------------------------
audit_log[["col_types"]] <- sapply(df_raw, class)

# ---- 4. Missing values per column -------------------------------------------
na_counts <- colSums(is.na(df_raw))
na_pct    <- round(na_counts / nrow(df_raw) * 100, 2)
mv_table  <- data.frame(
  Variable = names(na_counts),
  Missing_Count = as.integer(na_counts),
  Missing_Pct   = as.numeric(na_pct)
)
audit_log[["missing_values"]] <- mv_table
message("\nMissing values:")
print(mv_table[mv_table$Missing_Count > 0, ])

# ---- 5. Exact duplicates -----------------------------------------------------
n_exact_dup <- sum(duplicated(df_raw))
audit_log[["exact_duplicates"]] <- n_exact_dup
message("Exact duplicates: ", n_exact_dup)

# ---- 6. Possible duplicate listings (same brand/model/year/mileage/price) ---
possible_dup <- df_raw %>%
  group_by(Brand, Model, Year_of_Manufacture, Mileage, Price_LKR) %>%
  filter(n() > 1) %>%
  ungroup()
audit_log[["possible_duplicate_listings"]] <- nrow(possible_dup)
message("Possible duplicate listings: ", nrow(possible_dup))

# ---- 7. Numerical summary ----------------------------------------------------
num_cols <- df_raw %>% select(where(is.numeric)) %>% names()
cat_cols <- df_raw %>% select(where(is.character)) %>% names()

num_summary <- df_raw %>%
  select(all_of(num_cols)) %>%
  summary()

audit_log[["numerical_cols"]] <- num_cols
audit_log[["categorical_cols"]] <- cat_cols

# ---- 8. Categorical levels ---------------------------------------------------
cat_levels <- lapply(cat_cols, function(col) {
  lvls <- sort(unique(df_raw[[col]]))
  list(n_unique = length(lvls), levels = lvls)
})
names(cat_levels) <- cat_cols
audit_log[["categorical_levels"]] <- cat_levels

for (col in cat_cols) {
  message(sprintf("%-25s: %d unique values", col, cat_levels[[col]]$n_unique))
}

# ---- 9. Invalid / suspicious values ------------------------------------------
# Price
audit_log[["zero_price"]]     <- sum(df_raw$Price_LKR == 0, na.rm = TRUE)
audit_log[["negative_price"]] <- sum(df_raw$Price_LKR < 0, na.rm = TRUE)
price_q <- quantile(df_raw$Price_LKR, c(0.01, 0.99), na.rm = TRUE)
audit_log[["price_1pct"]]  <- price_q[1]
audit_log[["price_99pct"]] <- price_q[2]

# Mileage
audit_log[["neg_mileage"]]  <- sum(df_raw$Mileage < 0, na.rm = TRUE)
audit_log[["zero_mileage"]] <- sum(df_raw$Mileage == 0, na.rm = TRUE)

# Engine
audit_log[["zero_engine"]] <- sum(df_raw$Engine_Capacity == 0, na.rm = TRUE)
audit_log[["neg_engine"]]  <- sum(df_raw$Engine_Capacity < 0, na.rm = TRUE)

# Year
audit_log[["invalid_year"]] <- sum(
  df_raw$Year_of_Manufacture < 1950 | df_raw$Year_of_Manufacture > REFERENCE_YEAR,
  na.rm = TRUE)

# ---- 10. Save audit log -------------------------------------------------------
audit_txt <- file.path(LOG_DIR, "data_audit.txt")
sink(audit_txt)
cat("=== DATA AUDIT REPORT ===\n")
cat("Date:", as.character(Sys.time()), "\n\n")
cat("Dataset:", RAW_CSV, "\n")
cat("Rows:", audit_log$n_rows, "\n")
cat("Columns:", audit_log$n_cols, "\n")
cat("Column names:", paste(audit_log$col_names, collapse = ", "), "\n\n")

cat("--- Missing Columns ---\n")
cat(audit_log$missing_expected_cols, "\n\n")

cat("--- Missing Values ---\n")
print(audit_log$missing_values)

cat("\n--- Duplicates ---\n")
cat("Exact duplicates:", audit_log$exact_duplicates, "\n")
cat("Possible duplicate listings:", audit_log$possible_duplicate_listings, "\n")

cat("\n--- Suspicious Values ---\n")
cat("Zero prices:", audit_log$zero_price, "\n")
cat("Negative prices:", audit_log$negative_price, "\n")
cat("Negative mileage:", audit_log$neg_mileage, "\n")
cat("Zero mileage:", audit_log$zero_mileage, "\n")
cat("Invalid years:", audit_log$invalid_year, "\n")
sink()

# ---- 11. Save MV table -------------------------------------------------------
write_csv(mv_table, file.path(TAB_DIR, "missing_values_summary.csv"))

# ---- 12. Save categorical frequency tables -----------------------------------
for (col in cat_cols) {
  freq_tbl <- df_raw %>%
    count(!!sym(col), name = "Count") %>%
    mutate(Percentage = round(Count / sum(Count) * 100, 2)) %>%
    arrange(desc(Count))
  write_csv(freq_tbl, file.path(TAB_DIR, paste0("freq_", col, ".csv")))
}

message("=== 01_data_audit.R complete ===")
message("Audit log saved to: ", audit_txt)
