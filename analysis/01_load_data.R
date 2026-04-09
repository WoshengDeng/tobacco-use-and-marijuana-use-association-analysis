# =============================================================================
# 01_load_data.R
# -----------------------------------------------------------------------------
# Load raw PATH Wave 7 data files, merge with weight variables, and save as RDS.
#
# This script assumes the raw .rda files are located in the `data/` directory.
# It uses the load_and_merge_data() function from R/data_cleaning.R.
#
# Output: data/merged_data.rds (saved R object for use in subsequent scripts)
# =============================================================================

# 1. Setup --------------------------------------------------------------------

# Source custom functions
source("R/data_cleaning.R")

# Load required packages (install if missing)
if (!require("dplyr")) install.packages("dplyr")
if (!require("survey")) install.packages("survey")

library(dplyr)
library(survey)

# 2. Define file paths --------------------------------------------------------

main_path   <- "data/36498-7001-Data.rda"
weight_path <- "data/36498-7331-Data.rda"
output_rds  <- "data/merged_data.rds"

# Check if raw data files exist
if (!file.exists(main_path)) {
  stop("Main data file not found: ", main_path,
       "\nPlease place the .rda file in the 'data/' directory.")
}
if (!file.exists(weight_path)) {
  stop("Weight data file not found: ", weight_path,
       "\nPlease place the .rda file in the 'data/' directory.")
}

# 3. Load and merge data ------------------------------------------------------

cat("Loading and merging PATH Wave 7 data...\n")
data_merged <- load_and_merge_data(main_path, weight_path)

cat("Merged data dimensions:", dim(data_merged), "\n")
cat("Number of unique PERSONIDs:", length(unique(data_merged$PERSONID)), "\n")

# Check for any remaining NAs in weight-related columns
cat("\nMissing values in weight variables:\n")
cat("  R07_A_C07WGT: ", any(is.na(data_merged$R07_A_C07WGT)), "\n")
cat("  VARSTRAT:     ", any(is.na(data_merged$VARSTRAT)), "\n")
cat("  VARPSU:       ", any(is.na(data_merged$VARPSU)), "\n")

# 4. Save merged data as RDS for faster loading later -------------------------

saveRDS(data_merged, file = output_rds)
cat("\nMerged data saved to:", output_rds, "\n")

# 5. Clean up environment (optional) ------------------------------------------
rm(main_path, weight_path, output_rds)