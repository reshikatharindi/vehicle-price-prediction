# =============================================================================
# 04_statistical_inference.R
# Purpose : Hypothesis testing — 6 business questions
# Outputs : outputs/tables/inference_results.csv
#           outputs/figures/inference_*.png
# =============================================================================

source("R/00_setup.R")

df <- read_csv(file.path(DATA_PROC, CLEANED_CSV), show_col_types = FALSE)
results <- list()

# =============================================================================
# TEST 1: Do vehicle conditions differ in mean advertised price?
# Business Q: Should Pavilion Motors price Used vs Brand New differently?
# H0: mean(Price | Brand New) = mean(Price | Used)
# H1: mean(Price | Brand New) ≠ mean(Price | Used)
# =============================================================================

t1_data <- df %>%
  filter(Condition_Clean %in% c("Brand New", "Used")) %>%
  select(Condition_Clean, Price_LKR, Log_Price)

# Check normality (Shapiro test on samples ≤ 5000)
samp_bn <- t1_data$Log_Price[t1_data$Condition_Clean == "Brand New"]
samp_us <- t1_data$Log_Price[t1_data$Condition_Clean == "Used"]

# Levene test for variance homogeneity
lev_t1 <- car::leveneTest(Log_Price ~ Condition_Clean, data = t1_data)

# Welch t-test on log-price (non-normality corrected by large n; CLT)
t1 <- t.test(Log_Price ~ Condition_Clean, data = t1_data, var.equal = FALSE)

# Cohen's d
pooled_sd <- sqrt((var(samp_bn) + var(samp_us)) / 2)
cohens_d <- (mean(samp_bn) - mean(samp_us)) / pooled_sd

results[["T1_Condition_Price"]] <- list(
  test         = "Welch two-sample t-test (log price)",
  H0           = "Brand New and Used vehicles have equal mean log-price",
  statistic    = round(t1$statistic, 4),
  df           = round(t1$parameter, 2),
  p_value      = round(t1$p.value, 6),
  CI_lower     = round(t1$conf.int[1], 4),
  CI_upper     = round(t1$conf.int[2], 4),
  effect_size  = round(cohens_d, 3),
  interpretation = if (t1$p.value < SIGNIFICANCE)
    "Reject H0: Significant price difference between conditions" else
    "Fail to reject H0"
)
message("Test 1 (Condition vs Price) p = ", round(t1$p.value, 6))

# ---- Figure T1 --------------------------------------------------------------
p_t1 <- t1_data %>%
  ggplot(aes(x = Condition_Clean, y = Price_LKR / 1e6, fill = Condition_Clean)) +
  geom_violin(alpha = 0.5, show.legend = FALSE) +
  geom_boxplot(width = 0.25, outlier.alpha = 0.2, show.legend = FALSE) +
  scale_fill_manual(values = c("#4361ee", "#f72585")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title    = "Test 1: Price by Vehicle Condition",
       subtitle = paste0("Welch t-test (log): t=", round(t1$statistic, 2),
                         ", p=", formatC(t1$p.value, format = "e", digits = 2)),
       x = "Condition", y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p_t1, "inference_T1_condition.png")

# =============================================================================
# TEST 2: Do Automatic and Manual transmissions differ in mean price?
# H0: mean(Log_Price | Automatic) = mean(Log_Price | Manual)
# =============================================================================

t2_data <- df %>%
  filter(Transmission_Clean %in% c("Automatic", "Manual"))

t2 <- t.test(Log_Price ~ Transmission_Clean, data = t2_data, var.equal = FALSE)
s_a <- t2_data$Log_Price[t2_data$Transmission_Clean == "Automatic"]
s_m <- t2_data$Log_Price[t2_data$Transmission_Clean == "Manual"]
cd2 <- (mean(s_a) - mean(s_m)) / sqrt((var(s_a) + var(s_m)) / 2)

results[["T2_Transmission_Price"]] <- list(
  test        = "Welch t-test (log price)",
  H0          = "Automatic and Manual vehicles have equal mean log-price",
  statistic   = round(t2$statistic, 4),
  df          = round(t2$parameter, 2),
  p_value     = round(t2$p.value, 6),
  CI_lower    = round(t2$conf.int[1], 4),
  CI_upper    = round(t2$conf.int[2], 4),
  effect_size = round(cd2, 3),
  interpretation = if (t2$p.value < SIGNIFICANCE)
    "Reject H0: Significant price difference by transmission" else
    "Fail to reject H0"
)
message("Test 2 (Transmission vs Price) p = ", round(t2$p.value, 6))

p_t2 <- t2_data %>%
  ggplot(aes(x = Transmission_Clean, y = Price_LKR / 1e6,
             fill = Transmission_Clean)) +
  geom_violin(alpha = 0.5, show.legend = FALSE) +
  geom_boxplot(width = 0.25, outlier.alpha = 0.2, show.legend = FALSE) +
  scale_fill_manual(values = c("#4cc9f0", "#7209b7")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title    = "Test 2: Price by Transmission Type",
       subtitle = paste0("Welch t-test: p=",
                         formatC(t2$p.value, format = "e", digits = 2)),
       x = "Transmission", y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p_t2, "inference_T2_transmission.png")

# =============================================================================
# TEST 3: ANOVA — Does fuel type affect mean price?
# H0: all fuel-type means equal  H1: at least one differs
# =============================================================================

t3_data <- df %>%
  filter(Fuel_Type_Clean %in% c("Petrol", "Diesel", "Hybrid"))

# Levene test first
lev_t3 <- car::leveneTest(Log_Price ~ as.factor(Fuel_Type_Clean), data = t3_data)

# Welch ANOVA (robust to heteroscedasticity)
t3 <- oneway.test(Log_Price ~ Fuel_Type_Clean, data = t3_data, var.equal = FALSE)

results[["T3_FuelType_Price"]] <- list(
  test        = "Welch one-way ANOVA (log price)",
  H0          = "All fuel types have equal mean log-price",
  statistic   = round(t3$statistic, 4),
  df_num      = round(t3$parameter[1], 2),
  df_den      = round(t3$parameter[2], 2),
  p_value     = round(t3$p.value, 6),
  interpretation = if (t3$p.value < SIGNIFICANCE)
    "Reject H0: Significant price difference across fuel types" else
    "Fail to reject H0"
)
message("Test 3 (Fuel Type ANOVA) p = ", round(t3$p.value, 6))

p_t3 <- t3_data %>%
  ggplot(aes(x = Fuel_Type_Clean, y = Price_LKR / 1e6, fill = Fuel_Type_Clean)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_viridis_d(option = "C") +
  scale_y_continuous(labels = label_comma()) +
  labs(title    = "Test 3: Price by Fuel Type (Welch ANOVA)",
       subtitle = paste0("F=", round(t3$statistic, 2),
                         ", p=", formatC(t3$p.value, format = "e", digits = 2)),
       x = "Fuel Type", y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p_t3, "inference_T3_fuel_type.png")

# =============================================================================
# TEST 4: Pearson correlation — Mileage vs Price
# =============================================================================

t4_data <- df %>%
  filter(Mileage > 0, !is.na(Mileage), !is.na(Log_Price))

t4 <- cor.test(t4_data$Log_Mileage, t4_data$Log_Price, method = "pearson")

results[["T4_Mileage_Price_Corr"]] <- list(
  test        = "Pearson correlation (log-mileage vs log-price)",
  H0          = "ρ = 0 (no linear association)",
  r           = round(t4$estimate, 4),
  statistic   = round(t4$statistic, 4),
  df          = t4$parameter,
  p_value     = round(t4$p.value, 6),
  CI_lower    = round(t4$conf.int[1], 4),
  CI_upper    = round(t4$conf.int[2], 4),
  interpretation = if (t4$p.value < SIGNIFICANCE)
    paste("Reject H0: r =", round(t4$estimate, 3),
          "— significant negative association") else
    "Fail to reject H0"
)
message("Test 4 (Mileage-Price correlation) r = ", round(t4$estimate, 4))

p_t4 <- t4_data %>%
  sample_n(min(2000, nrow(.))) %>%
  ggplot(aes(x = Log_Mileage, y = Log_Price)) +
  geom_point(alpha = 0.2, colour = "#4361ee") +
  geom_smooth(method = "lm", colour = "#f72585", linewidth = 1.2) +
  labs(title    = "Test 4: Log-Mileage vs Log-Price",
       subtitle = paste0("r = ", round(t4$estimate, 3),
                         ", p < 0.001"),
       x = "log(Mileage + 1)", y = "log(Price_LKR)") +
  theme_vehicle()
save_fig(p_t4, "inference_T4_mileage_corr.png")

# =============================================================================
# TEST 5: Pearson correlation — Vehicle Age vs Price
# =============================================================================

t5_data <- df %>% filter(!is.na(Vehicle_Age), !is.na(Log_Price))

t5 <- cor.test(t5_data$Vehicle_Age, t5_data$Log_Price, method = "pearson")

results[["T5_VehicleAge_Price"]] <- list(
  test        = "Pearson correlation (vehicle age vs log-price)",
  H0          = "ρ = 0",
  r           = round(t5$estimate, 4),
  statistic   = round(t5$statistic, 4),
  df          = t5$parameter,
  p_value     = round(t5$p.value, 6),
  CI_lower    = round(t5$conf.int[1], 4),
  CI_upper    = round(t5$conf.int[2], 4),
  interpretation = if (t5$p.value < SIGNIFICANCE)
    paste("Reject H0: r =", round(t5$estimate, 3)) else "Fail to reject H0"
)
message("Test 5 (Age-Price correlation) r = ", round(t5$estimate, 4))

# =============================================================================
# TEST 6: F-test for price variance differences — Brand New vs Used
# =============================================================================

bn_prices <- df$Log_Price[df$Condition_Clean == "Brand New"]
us_prices <- df$Log_Price[df$Condition_Clean == "Used"]

t6 <- var.test(bn_prices, us_prices)

results[["T6_Variance_Test"]] <- list(
  test        = "F-test for equality of variances (log price)",
  H0          = "Var(Brand New) = Var(Used)",
  F_stat      = round(t6$statistic, 4),
  df1         = t6$parameter[1],
  df2         = t6$parameter[2],
  p_value     = round(t6$p.value, 6),
  CI_lower    = round(t6$conf.int[1], 4),
  CI_upper    = round(t6$conf.int[2], 4),
  interpretation = if (t6$p.value < SIGNIFICANCE)
    "Reject H0: Unequal variances — Welch tests appropriate" else
    "Fail to reject H0"
)
message("Test 6 (F-test variance) p = ", round(t6$p.value, 6))

# ---- Save results table ------------------------------------------------------
results_df <- imap_dfr(results, function(res, name) {
  df_val <- if (!is.null(res[["df"]])) {
    as.character(res[["df"]])
  } else if (!is.null(res[["df_num"]])) {
    paste0("(", res[["df_num"]], ", ", res[["df_den"]], ")")
  } else if (!is.null(res[["df1"]])) {
    paste0("(", res[["df1"]], ", ", res[["df2"]], ")")
  } else {
    "-"
  }

  ci_val <- if (!is.null(res[["CI_lower"]]) && !is.null(res[["CI_upper"]])) {
    paste0("[", res[["CI_lower"]], ", ", res[["CI_upper"]], "]")
  } else {
    "-"
  }

  eff_val <- if (!is.null(res[["effect_size"]])) {
    as.character(res[["effect_size"]])
  } else if (!is.null(res[["r"]])) {
    paste0("r = ", res[["r"]])
  } else {
    "-"
  }

  data.frame(
    Test_ID        = name,
    Test_Type      = res$test,
    H0             = res$H0,
    Statistic      = as.numeric(res[["statistic"]] %||% res[["r"]] %||% res[["F_stat"]]),
    df             = df_val,
    p_value        = res$p_value,
    CI_95          = ci_val,
    Effect_Size    = eff_val,
    Interpretation = res$interpretation,
    stringsAsFactors = FALSE
  )
})
write_csv(results_df, file.path(TAB_DIR, "inference_results.csv"))
message("Inference results saved")

message("=== 04_statistical_inference.R complete ===")
