# =============================================================================
# 03_weighted_regression.R
# -----------------------------------------------------------------------------
# Weighted logistic regression analysis for tobacco-marijuana association.
#
# This script:
#   1. Loads cleaned data (from 02_clean_and_impute.R)
#   2. Creates survey design object using weights, strata, and PSU
#   3. Runs crude (univariate) and adjusted (multivariable) weighted logistic
#      regression for each of the 10 tobacco products
#   4. Collects adjusted ORs, CIs, and p-values
#   5. Generates forest plots for each product
#   6. Creates a ranking bar chart of top ORs
#   7. Saves all tables and figures to outputs/ directory
# =============================================================================

# 1. Setup --------------------------------------------------------------------

# Source custom functions
source("R/analysis_helpers.R")
source("R/plotting.R")

# Load required packages
library(dplyr)
library(survey)
library(ggplot2)

# Create output directories if they don't exist
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# 2. Load cleaned data --------------------------------------------------------

cleaned_data_path <- "data/cleaned_data.rds"
if (!file.exists(cleaned_data_path)) {
  stop("Cleaned data not found. Please run 02_clean_and_impute.R first.")
}
data <- readRDS(cleaned_data_path)
cat("Loaded cleaned data with", nrow(data), "rows and", ncol(data), "columns\n")

# 3. Create survey design object ---------------------------------------------

survey_design <- svydesign(
  ids = ~VARPSU,           # PSU indicator
  strata = ~VARSTRAT,      # Stratum indicator
  weights = ~R07_A_C07WGT, # Cross-sectional weight
  data = data,
  nest = TRUE
)
cat("Survey design object created.\n")

# 4. Define list of tobacco products -----------------------------------------

tobacco_products <- c("cigarettes", "e_product", "trad_cigar", "cigarillo",
                      "filt_cigar", "pipe", "hookah", "snus", "smokeless", "pouches")

# 5. Run adjusted models and collect results ---------------------------------

cat("\nRunning adjusted weighted logistic regression for all products...\n")
all_adjusted_results <- list()
r2_values <- c()

for (product in tobacco_products) {
  cat("  Processing:", product, "\n")
  result <- suppressWarnings(
    fit_adjusted_model(product, survey_design, return_r2 = TRUE)
  )
  r2 <- attr(result, "r2_mcfadden")
  all_adjusted_results[[product]] <- result
  r2_values <- c(r2_values, r2)
  names(r2_values)[length(r2_values)] <- product
}

# Combine all results into one data frame for ranking
combined_or <- bind_rows(all_adjusted_results, .id = "Tobacco")
cat("\nAdjusted models completed.\n")
cat("McFadden's pseudo R-squared range:", round(min(r2_values), 4), "to", round(max(r2_values), 4), "\n")

# 6. Save combined OR table --------------------------------------------------

write.csv(combined_or, file = "outputs/tables/adjusted_OR_all_products.csv", row.names = FALSE)
cat("Saved combined OR table to outputs/tables/adjusted_OR_all_products.csv\n")

# 7. Generate forest plots for each product ----------------------------------

cat("\nGenerating forest plots...\n")
for (product in tobacco_products) {
  res <- all_adjusted_results[[product]]
  # Ensure the variable names are clean (remove product prefix from level names if needed)
  p <- plot_forest(res, title = paste("Adjusted OR for", product))
  ggsave(filename = paste0("outputs/figures/forest_", product, ".png"),
         plot = p, width = 8, height = 6, dpi = 300)
}
cat("Forest plots saved to outputs/figures/\n")

# 8. Generate OR ranking plot ------------------------------------------------

# Prepare data for ranking: need Variable, OR, p_value
ranking_df <- combined_or %>%
  mutate(
    Variable = paste(Tobacco, Variable, sep = "_")
  ) %>%
  select(Variable, OR, p_value)

# Create ranking plot
rank_plot <- plot_or_rank(ranking_df, top_n = 10, 
                          title = "Top 10 Adjusted Odds Ratios (Tobacco Products)")
ggsave(filename = "outputs/figures/or_ranking_top10.png",
       plot = rank_plot, width = 10, height = 6, dpi = 300)
cat("OR ranking plot saved to outputs/figures/or_ranking_top10.png\n")

# 9. Optional: Run crude analyses and save summary table ---------------------

cat("\nRunning crude (univariate) analyses for comparison...\n")
crude_results <- list()
for (product in tobacco_products) {
  crude_results[[product]] <- suppressWarnings(
    crude_cor_analysis(product, survey_design)
  )
}
crude_combined <- bind_rows(crude_results, .id = "Tobacco")
write.csv(crude_combined, file = "outputs/tables/crude_OR_all_products.csv", row.names = FALSE)
cat("Saved crude OR table to outputs/tables/crude_OR_all_products.csv\n")

# 10. Clean up ----------------------------------------------------------------

cat("\nWeighted regression analysis complete.\n")