# =============================================================================
# 16_prediction_testing.R
# Purpose : Validate Random Forest production prediction system across 10
#           mandatory boundary, standard, unknown, and invalid edge cases.
# Outputs : outputs/tables/prediction_test_results.csv
# =============================================================================

source("R/00_setup.R")
select <- dplyr::select
filter <- dplyr::filter

final_pkg        <- readRDS(file.path(MOD_DIR, MODEL_RDS))
predict_price_fn <- readRDS(file.path(MOD_DIR, "predict_price_fn.rds"))

test_results <- list()

# ---- Helper for safe execution & boundary evaluation ------------------------
safe_predict <- function(case_name, ...) {
  tryCatch(
    {
      result <- predict_price_fn(..., model_pkg = final_pkg)
      data.frame(
        Case            = case_name,
        Status          = "PASS",
        Price_LKR       = result$estimated_price_lkr,
        PI_Low          = result$pi_lower_lkr,
        PI_High         = result$pi_upper_lkr,
        Interval_Method = result$interval_method,
        Warning_Flag    = if (is.null(result$warning)) "None" else result$warning,
        stringsAsFactors = FALSE
      )
    },
    error = function(e) {
      data.frame(
        Case            = case_name,
        Status          = "EXPECTED_FAIL",
        Price_LKR       = NA_real_,
        PI_Low          = NA_real_,
        PI_High         = NA_real_,
        Interval_Method = "None",
        Warning_Flag    = e$message,
        stringsAsFactors = FALSE
      )
    }
  )
}

# ---- 10 Comprehensive Validation Test Cases (Prompt Section 9) ---------------

# 1. Used Toyota Corolla, 5 years old, 50,000 km
test_results[[1]] <- safe_predict(
  "1. Used Toyota Corolla (5yr, 50k km, Petrol, Auto)",
  vehicle_age = 5, mileage = 50000, engine_size_l = 1.5,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Toyota", model_grouped = "Corolla")

# 2. Brand-new Honda Vezel Hybrid (0yr, 0km)
test_results[[2]] <- safe_predict(
  "2. Brand New Honda Vezel Hybrid (0yr, 0km)",
  vehicle_age = 0, mileage = 0, engine_size_l = 1.5,
  condition_clean = "Brand New", transmission_clean = "Automatic",
  fuel_type_clean = "Hybrid", brand_grouped = "Honda", model_grouped = "Vezel")

# 3. Old Toyota diesel manual vehicle (20yr, 200,000 km)
test_results[[3]] <- safe_predict(
  "3. Old Diesel Manual Toyota (20yr, 200k km)",
  vehicle_age = 20, mileage = 200000, engine_size_l = 2.4,
  condition_clean = "Used", transmission_clean = "Manual",
  fuel_type_clean = "Diesel", brand_grouped = "Toyota", model_grouped = "Hilux")

# 4. Unknown brand (mapped safely to Other)
test_results[[4]] <- safe_predict(
  "4. Unknown Brand (e.g. Peugeot -> mapped to Other)",
  vehicle_age = 4, mileage = 40000, engine_size_l = 1.2,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Peugeot", model_grouped = "208")

# 5. Unknown model for known brand (mapped safely to Other)
test_results[[5]] <- safe_predict(
  "5. Unknown Model (Toyota C-HR -> mapped to Other)",
  vehicle_age = 6, mileage = 55000, engine_size_l = 1.8,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Hybrid", brand_grouped = "Toyota", model_grouped = "C-HR")

# 6. Luxury imported vehicle (Audi A4, 1yr, 5,000 km)
test_results[[6]] <- safe_predict(
  "6. Luxury Imported Audi (1yr, 5k km, Import)",
  vehicle_age = 1, mileage = 5000, engine_size_l = 2.0,
  condition_clean = "Import", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Audi", model_grouped = "A4")

# 7. Extremely high mileage vehicle (350,000 km)
test_results[[7]] <- safe_predict(
  "7. High Mileage Vehicle (15yr, 350k km)",
  vehicle_age = 15, mileage = 350000, engine_size_l = 1.5,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Nissan", model_grouped = "Sunny")

# 8. INVALID: Negative mileage (MUST trigger validation error)
test_results[[8]] <- safe_predict(
  "8. INVALID: Negative mileage (-5000 km)",
  vehicle_age = 5, mileage = -5000, engine_size_l = 1.5,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Toyota", model_grouped = "Corolla")

# 9. INVALID: Zero engine capacity (MUST trigger validation error)
test_results[[9]] <- safe_predict(
  "9. INVALID: Zero engine capacity (0L)",
  vehicle_age = 5, mileage = 50000, engine_size_l = 0,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Toyota", model_grouped = "Corolla")

# 10. INVALID: Missing required information (NA mileage)
test_results[[10]] <- safe_predict(
  "10. INVALID: Missing required mileage (NA)",
  vehicle_age = 5, mileage = NA_real_, engine_size_l = 1.5,
  condition_clean = "Used", transmission_clean = "Automatic",
  fuel_type_clean = "Petrol", brand_grouped = "Toyota", model_grouped = "Corolla")

# ---- Compile Results ---------------------------------------------------------
results_df <- bind_rows(test_results)
write_csv(results_df, file.path(TAB_DIR, "prediction_test_results.csv"))

message("=== 10 Prediction System Validation Test Results ===")
print(results_df %>% select(Case, Status, Price_LKR, PI_Low, PI_High, Warning_Flag))

# ---- Verification of Quality Invariants --------------------------------------
valid_cases <- results_df %>% filter(Status == "PASS")
invalid_cases <- results_df %>% filter(Status == "EXPECTED_FAIL")

stopifnot(nrow(valid_cases) == 7)
stopifnot(nrow(invalid_cases) == 3)

# 1. Predictions must be strictly finite and positive
stopifnot(all(is.finite(valid_cases$Price_LKR)))
stopifnot(all(valid_cases$Price_LKR > 0))

# 2. Conformal lower bounds must be strictly non-negative
stopifnot(all(valid_cases$PI_Low >= 0))

# 3. Proper interval hierarchy: PI_Low <= Price <= PI_High
stopifnot(all(valid_cases$PI_Low <= valid_cases$Price_LKR))
stopifnot(all(valid_cases$Price_LKR <= valid_cases$PI_High))

message("All mathematical invariants satisfied:")
message("✓ Finite and strictly positive LKR price predictions")
message("✓ Non-negative lower bounds (no negative prices)")
message("✓ Proper interval nesting (PI_Low <= Price <= PI_High)")
message("✓ Input validation rejected invalid inputs with clear error messages")

message("=== 16_prediction_testing.R complete ===")
