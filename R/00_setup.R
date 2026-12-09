# =============================================================================
# 00_setup.R
# Project : Statistical Modelling of Vehicle Prices in Sri Lanka
# Module  : IT3081 — Statistical Modelling
# Purpose : Install packages, define paths, constants, helpers
# Date    : 2026-10-14
# =============================================================================

# ---- Required packages -------------------------------------------------------
required_packages <- c(
  "tidyverse", "data.table", "lubridate", "janitor",
  "car", "lmtest", "sandwich", "MASS", "glmnet", "caret", "Metrics",
  "nortest", "moments", "DescTools",
  "factoextra", "ggcorrplot", "GGally",
  "forecast", "tseries",
  "scales", "viridis", "gridExtra", "cowplot", "kableExtra",
  "VIM", "naniar",
  "testthat",
  "shiny", "shinydashboard", "DT", "plotly", "bslib",
  "rmarkdown", "knitr", "here"
)

install_if_missing <- function(pkgs) {
  miss <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(miss) > 0) {
    message("Installing: ", paste(miss, collapse = ", "))
    install.packages(miss, repos = "https://cloud.r-project.org", quiet = TRUE)
  }
}
install_if_missing(required_packages)

# ---- Load core packages ------------------------------------------------------
suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(janitor)
  library(car)
  library(lmtest)
  library(sandwich)
  library(MASS)
  library(glmnet)
  library(caret)
  library(Metrics)
  library(nortest)
  library(moments)
  library(factoextra)
  library(ggcorrplot)
  library(GGally)
  library(forecast)
  library(tseries)
  library(scales)
  library(viridis)
  library(gridExtra)
  library(cowplot)
  library(kableExtra)
  library(VIM)
  library(naniar)
  library(here)
})

# Auto-detect pandoc for rmarkdown if not on system PATH
if (!rmarkdown::pandoc_available()) {
  pandoc_candidates <- c(
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64",
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64",
    "/Applications/RStudio.app/Contents/Resources/app/resources/pandoc",
    "/opt/homebrew/bin",
    "/usr/local/bin"
  )
  for (d in pandoc_candidates) {
    if (file.exists(file.path(d, "pandoc"))) {
      Sys.setenv(RSTUDIO_PANDOC = d)
      break
    }
  }
}

# Ensure dplyr verbs are not masked by MASS
select <- dplyr::select
filter <- dplyr::filter

# ---- Project paths (relative to project root) --------------------------------
PROJ_ROOT  <- here::here()
DATA_RAW   <- file.path(PROJ_ROOT, "data", "raw")
DATA_PROC  <- file.path(PROJ_ROOT, "data", "processed")
FIG_DIR    <- file.path(PROJ_ROOT, "outputs", "figures")
TAB_DIR    <- file.path(PROJ_ROOT, "outputs", "tables")
MOD_DIR    <- file.path(PROJ_ROOT, "outputs", "models")
DIAG_DIR   <- file.path(PROJ_ROOT, "outputs", "diagnostics")
LOG_DIR    <- file.path(PROJ_ROOT, "outputs", "logs")

# ---- Global constants --------------------------------------------------------
set.seed(2026)
REFERENCE_YEAR   <- 2026
SIGNIFICANCE     <- 0.05
TRAIN_PROP       <- 0.80
CV_FOLDS         <- 5
TARGET_VAR       <- "Price_LKR"
LOG_TARGET       <- "Log_Price"
RAW_CSV          <- "pavilion_motors_clean_master.csv"
CLEANED_CSV      <- "pavilion_motors_cleaned.csv"
MODEL_RDS        <- "final_model.rds"
PIPELINE_RDS     <- "preprocessing_pipeline.rds"

# ---- ggplot2 theme -----------------------------------------------------------
theme_vehicle <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title    = element_text(face = "bold", size = base_size + 2,
                                   colour = "#1a1a2e"),
      plot.subtitle = element_text(colour = "grey40", size = base_size - 1),
      axis.title    = element_text(face = "bold", colour = "#16213e"),
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      strip.text    = element_text(face = "bold")
    )
}
theme_set(theme_vehicle())

# ---- Helpers -----------------------------------------------------------------
save_fig <- function(p, fname, w = 10, h = 6, dpi = 300) {
  path <- file.path(FIG_DIR, fname)
  ggsave(path, plot = p, width = w, height = h, dpi = dpi, units = "in")
  message("Saved: ", path)
  invisible(path)
}

format_lkr <- function(x) paste0("LKR ", formatC(x, format = "f",
                                                  digits = 0, big.mark = ","))

pct <- function(x, digits = 1) paste0(round(x * 100, digits), "%")

message("=== 00_setup.R loaded ===")
