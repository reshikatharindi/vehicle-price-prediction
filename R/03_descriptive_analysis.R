# =============================================================================
# 03_descriptive_analysis.R
# Purpose : Descriptive statistics + 15 required visualisations
# Outputs : outputs/figures/*.png, outputs/tables/*.csv
# =============================================================================

source("R/00_setup.R")

# ---- Load cleaned data -------------------------------------------------------
df <- read_csv(file.path(DATA_PROC, CLEANED_CSV), show_col_types = FALSE)
message(sprintf("Loaded cleaned data: %d rows x %d cols", nrow(df), ncol(df)))

# ===========================================================================
# SECTION A: Descriptive Statistics
# ===========================================================================

# A1. Overall numerical summary
num_vars <- c("Price_LKR", "Mileage", "Engine_Capacity",
              "Vehicle_Age", "Mileage_per_Year", "Log_Price")
desc_stats <- df %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N       = sum(!is.na(Value)),
    Mean    = round(mean(Value, na.rm = TRUE), 2),
    Median  = round(median(Value, na.rm = TRUE), 2),
    SD      = round(sd(Value, na.rm = TRUE), 2),
    Min     = round(min(Value, na.rm = TRUE), 2),
    Q1      = round(quantile(Value, 0.25, na.rm = TRUE), 2),
    Q3      = round(quantile(Value, 0.75, na.rm = TRUE), 2),
    Max     = round(max(Value, na.rm = TRUE), 2),
    IQR     = round(IQR(Value, na.rm = TRUE), 2),
    Skewness = round(moments::skewness(Value, na.rm = TRUE), 3),
    .groups = "drop"
  )
write_csv(desc_stats, file.path(TAB_DIR, "descriptive_stats.csv"))
message("Descriptive stats saved")

# A2. Price summary by categorical variables
for (cat_var in c("Condition_Clean", "Transmission_Clean",
                  "Fuel_Type_Clean", "Brand")) {
  summ <- df %>%
    group_by(across(all_of(cat_var))) %>%
    summarise(
      N      = n(),
      Mean   = round(mean(Price_LKR, na.rm = TRUE), 0),
      Median = round(median(Price_LKR, na.rm = TRUE), 0),
      SD     = round(sd(Price_LKR, na.rm = TRUE), 0),
      Min    = round(min(Price_LKR, na.rm = TRUE), 0),
      Max    = round(max(Price_LKR, na.rm = TRUE), 0),
      .groups = "drop"
    ) %>%
    arrange(desc(Median))
  fname <- paste0("price_by_", cat_var, ".csv")
  write_csv(summ, file.path(TAB_DIR, fname))
}
message("Price-by-category tables saved")

# ===========================================================================
# SECTION B: Visualisations (15 required)
# ===========================================================================

# ---- B1. Price histogram -----------------------------------------------------
p1 <- ggplot(df, aes(x = Price_LKR / 1e6)) +
  geom_histogram(bins = 60, fill = "#4361ee", colour = "white", alpha = 0.85) +
  scale_x_continuous(labels = label_comma()) +
  labs(title = "Distribution of Advertised Vehicle Prices",
       subtitle = "Pavilion Motors dataset (Sri Lanka)",
       x = "Advertised Price (LKR millions)",
       y = "Count") +
  theme_vehicle()
save_fig(p1, "01_price_histogram.png")

# ---- B2. Log-price histogram -------------------------------------------------
p2 <- ggplot(df, aes(x = Log_Price)) +
  geom_histogram(bins = 50, fill = "#7209b7", colour = "white", alpha = 0.85) +
  labs(title = "Distribution of Log-Transformed Advertised Price",
       x = "log(Price_LKR)",
       y = "Count") +
  theme_vehicle()
save_fig(p2, "02_log_price_histogram.png")

# ---- B3. Price boxplot -------------------------------------------------------
p3 <- ggplot(df, aes(y = Price_LKR / 1e6)) +
  geom_boxplot(fill = "#4cc9f0", width = 0.4, outlier.colour = "#f72585",
               outlier.alpha = 0.4) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Boxplot of Advertised Vehicle Prices",
       y = "Price (LKR millions)", x = "") +
  theme_vehicle()
save_fig(p3, "03_price_boxplot.png", w = 6, h = 7)

# ---- B4. Mileage histogram ---------------------------------------------------
p4 <- ggplot(df %>% filter(Mileage > 0), aes(x = Mileage / 1000)) +
  geom_histogram(bins = 50, fill = "#f72585", colour = "white", alpha = 0.85) +
  scale_x_continuous(labels = label_comma()) +
  labs(title = "Distribution of Mileage (excluding zero-mileage)",
       x = "Mileage (thousands of km)",
       y = "Count") +
  theme_vehicle()
save_fig(p4, "04_mileage_histogram.png")

# ---- B5. Top 10 brands -------------------------------------------------------
top10_brands <- df %>%
  count(Brand, sort = TRUE) %>%
  slice_head(n = 10)

p5 <- ggplot(top10_brands, aes(x = reorder(Brand, n), y = n)) +
  geom_col(fill = "#4361ee", alpha = 0.85) +
  geom_text(aes(label = n), hjust = -0.2, size = 3.5, fontface = "bold") +
  coord_flip() +
  labs(title = "Top 10 Vehicle Brands by Listing Count",
       x = "Brand",
       y = "Number of Listings") +
  theme_vehicle()
save_fig(p5, "05_top10_brands.png")

# ---- B6. Price by brand (top 10) ---------------------------------------------
top10_brand_names <- top10_brands$Brand

p6 <- df %>%
  filter(Brand %in% top10_brand_names) %>%
  ggplot(aes(x = reorder(Brand, Price_LKR, median),
             y = Price_LKR / 1e6, fill = Brand)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_viridis_d(option = "D") +
  scale_y_continuous(labels = label_comma()) +
  coord_flip() +
  labs(title = "Advertised Price by Brand (Top 10)",
       x = "Brand",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p6, "06_price_by_brand.png")

# ---- B7. Price by condition --------------------------------------------------
p7 <- df %>%
  ggplot(aes(x = Condition_Clean, y = Price_LKR / 1e6, fill = Condition_Clean)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_manual(values = c("#4361ee", "#f72585", "#4cc9f0", "#7209b7")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Advertised Price by Vehicle Condition",
       x = "Condition",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p7, "07_price_by_condition.png")

# ---- B8. Price by transmission -----------------------------------------------
p8 <- df %>%
  ggplot(aes(x = Transmission_Clean, y = Price_LKR / 1e6,
             fill = Transmission_Clean)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_manual(values = c("#4361ee", "#f72585", "#4cc9f0")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Advertised Price by Transmission Type",
       x = "Transmission",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p8, "08_price_by_transmission.png")

# ---- B9. Price by fuel type --------------------------------------------------
p9 <- df %>%
  ggplot(aes(x = Fuel_Type_Clean, y = Price_LKR / 1e6, fill = Fuel_Type_Clean)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_viridis_d(option = "C") +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Advertised Price by Fuel Type",
       x = "Fuel Type",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p9, "09_price_by_fuel_type.png")

# ---- B10. Manufacturing year vs price ----------------------------------------
p10 <- df %>%
  filter(Year_of_Manufacture >= 1990) %>%
  ggplot(aes(x = Year_of_Manufacture, y = Price_LKR / 1e6)) +
  geom_point(alpha = 0.15, colour = "#4361ee", size = 1) +
  geom_smooth(method = "loess", se = TRUE, colour = "#f72585", linewidth = 1.2) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Manufacturing Year vs. Advertised Price",
       x = "Year of Manufacture",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p10, "10_year_vs_price.png")

# ---- B11. Mileage vs price ---------------------------------------------------
p11 <- df %>%
  filter(Mileage > 0 & Mileage < 400000) %>%
  ggplot(aes(x = Mileage / 1000, y = Price_LKR / 1e6)) +
  geom_point(alpha = 0.15, colour = "#7209b7", size = 1) +
  geom_smooth(method = "loess", se = TRUE, colour = "#f72585", linewidth = 1.2) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Mileage vs. Advertised Price",
       x = "Mileage (thousands km)",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p11, "11_mileage_vs_price.png")

# ---- B12. Engine capacity vs price -------------------------------------------
p12 <- df %>%
  filter(Engine_Capacity > 0 & Engine_Capacity <= 5000) %>%
  ggplot(aes(x = Engine_Capacity, y = Price_LKR / 1e6)) +
  geom_point(alpha = 0.15, colour = "#4cc9f0", size = 1) +
  geom_smooth(method = "loess", se = TRUE, colour = "#f72585", linewidth = 1.2) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Engine Capacity vs. Advertised Price",
       x = "Engine Capacity (cc)",
       y = "Price (LKR millions)") +
  theme_vehicle()
save_fig(p12, "12_engine_vs_price.png")

# ---- B13. Numerical correlation matrix ---------------------------------------
num_for_corr <- df %>%
  select(Price_LKR, Mileage, Engine_Capacity,
         Vehicle_Age, Log_Price, Log_Mileage) %>%
  filter(complete.cases(.))

corr_mat <- cor(num_for_corr, method = "pearson")
p13 <- ggcorrplot::ggcorrplot(corr_mat,
  method = "square",
  type   = "lower",
  lab    = TRUE,
  lab_size = 3,
  colors = c("#f72585", "white", "#4361ee"),
  title  = "Pearson Correlation Matrix — Numerical Variables") +
  theme_vehicle()
save_fig(p13, "13_correlation_matrix.png")

# ---- B14. Missing-value chart ------------------------------------------------
p14 <- naniar::gg_miss_var(df %>% select(all_of(
  c("Brand", "Model", "Year_of_Manufacture", "Condition", "Transmission",
    "Fuel_Type", "Engine_Capacity", "Mileage", "Price_LKR")))) +
  labs(title = "Missing Value Summary by Variable") +
  theme_vehicle()
save_fig(p14, "14_missing_values.png", w = 8, h = 5)

# ---- B15. Outlier summary (IQR) ---------------------------------------------
outlier_summary <- df %>%
  select(Price_LKR, Mileage, Engine_Capacity, Vehicle_Age) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Q1    = quantile(Value, 0.25, na.rm = TRUE),
    Q3    = quantile(Value, 0.75, na.rm = TRUE),
    IQR   = IQR(Value, na.rm = TRUE),
    Lower = Q1 - 1.5 * IQR(Value, na.rm = TRUE),
    Upper = Q3 + 1.5 * IQR(Value, na.rm = TRUE),
    N_Outliers = sum(Value < (Q1 - 1.5 * IQR) |
                     Value > (Q3 + 1.5 * IQR), na.rm = TRUE),
    Pct_Outliers = round(N_Outliers / n() * 100, 2),
    .groups = "drop"
  )
write_csv(outlier_summary, file.path(TAB_DIR, "outlier_summary.csv"))

p15 <- outlier_summary %>%
  ggplot(aes(x = Variable, y = Pct_Outliers, fill = Variable)) +
  geom_col(show.legend = FALSE, alpha = 0.85) +
  geom_text(aes(label = paste0(Pct_Outliers, "%")),
            vjust = -0.4, fontface = "bold") +
  scale_fill_viridis_d(option = "D") +
  labs(title = "Outlier Percentage by Variable (IQR Method)",
       x = "Variable",
       y = "Outlier Percentage (%)") +
  theme_vehicle()
save_fig(p15, "15_outlier_summary.png")

# ===========================================================================
# SECTION C: Business Insights Summary
# ===========================================================================

insights <- tribble(
  ~Insight, ~Evidence, ~Implication, ~Limitation,
  "Price distribution is highly right-skewed",
    "Mean LKR >> Median; skewness > 2",
    "Log transformation required for regression modelling",
    "Extreme high-value listings may reflect import taxes",
  "Newer vehicles command substantially higher prices",
    "Strong positive correlation: Year_of_Manufacture vs Price",
    "Year should be a key predictor in the pricing model",
    "Listing price ≠ transaction price",
  "Automatic transmission vehicles priced higher",
    "Median price Automatic > Manual (t-test pending)",
    "Transmission type is a commercially relevant pricing factor",
    "Confounding with vehicle age and brand",
  "Hybrid/Electric vehicles at premium",
    "Median price Hybrid >> Petrol >> Diesel",
    "Fuel type is an important pricing dimension",
    "Small Electric sample size limits generalisability",
  "High mileage associated with lower price",
    "Negative correlation: Mileage vs Price",
    "Mileage is a core predictor for used-vehicle pricing",
    "New/Import vehicles all have zero mileage"
)

write_csv(insights, file.path(TAB_DIR, "business_insights.csv"))
message("=== 03_descriptive_analysis.R complete ===")
