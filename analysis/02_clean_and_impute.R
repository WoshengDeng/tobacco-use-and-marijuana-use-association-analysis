# =============================================================================
# 02_clean_and_impute.R
# -----------------------------------------------------------------------------
# Clean, feature engineer, and impute missing values for the PATH data.
#
# This script:
#   1. Loads the merged data from data/merged_data.rds (created by 01_load_data.R)
#   2. Creates tobacco use stage variables (categorical and binary) for 10 products
#   3. Recodes confounding factors (gender, income, education, age, race, region, BMI)
#   4. Creates the binary marijuana use outcome
#   5. Handles missing values (listwise deletion for tobacco, median imputation for
#      BMI and income, reference imputation for race, deletion for education)
#   6. Checks multicollinearity using GVIF
#   7. Saves the cleaned data as data/cleaned_data.rds
# =============================================================================

# 1. Setup --------------------------------------------------------------------

# Source custom functions
source("R/feature_engineering.R")
source("R/data_cleaning.R")  # contains handle_missing_values(), check_multicollinearity()

# Load required packages (assumes renv or installed)
library(dplyr)
library(survey)
library(car)

# 2. Load merged data ---------------------------------------------------------

merged_data_path <- "data/merged_data.rds"
if (!file.exists(merged_data_path)) {
  stop("Merged data not found. Please run 01_load_data.R first.")
}
data <- readRDS(merged_data_path)
cat("Loaded merged data with dimensions:", dim(data), "\n")

# 3. Feature engineering: tobacco products ------------------------------------

cat("\nCreating tobacco use stage variables for 10 products...\n")
data <- process_all_tobacco_products(data)
cat("Tobacco variables created.\n")

# 4. Recode confounding factors -----------------------------------------------

cat("\nRecoding confounding factors...\n")
data <- recode_confounders(data)
cat("Confounders recoded.\n")

# 5. Create outcome variable (marijuana use) ----------------------------------

cat("\nCreating binary outcome variable...\n")
data <- create_outcome(data)
cat("Outcome distribution after removing NA:\n")
print(table(data$marijuana_use, useNA = "always"))

# 6. Handle missing values ----------------------------------------------------

cat("\nHandling missing values...\n")
data <- handle_missing_values(data)
cat("Missing value handling complete.\n")

# Display NA summary after handling
tobacco_vars <- c("cigarettes", "e_product", "trad_cigar", "cigarillo",
                  "filt_cigar", "pipe", "hookah", "snus", "smokeless", "pouches")
cat("\nMissing values after processing:\n")
na_counts <- sapply(data[, c(tobacco_vars, "income", "education", "age_group",
                             "gender", "race", "region", "bmi", "marijuana_use")],
                    function(x) sum(is.na(x)))
print(na_counts)

# 7. Check multicollinearity (diagnostic) ------------------------------------

cat("\nChecking multicollinearity (GVIF)...\n")
vif_results <- check_multicollinearity(data)
print(vif_results)

# 8. Save cleaned data -------------------------------------------------------

cleaned_data_path <- "data/cleaned_data.rds"
saveRDS(data, file = cleaned_data_path)
cat("\nCleaned data saved to:", cleaned_data_path, "\n")
cat("Final dataset dimensions:", dim(data), "\n")
cat("Final sample size (rows):", nrow(data), "\n")

# 9. Clean up temporary objects ----------------------------------------------
rm(merged_data_path, cleaned_data_path, tobacco_vars, na_counts, vif_results)