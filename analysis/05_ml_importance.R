# =============================================================================
# 05_ml_importance.R
# -----------------------------------------------------------------------------
# Machine learning variable importance analysis (Random Forest & LASSO).
#
# This script:
#   1. Loads cleaned data (from 02_clean_and_impute.R)
#   2. Runs Random Forest with all predictors (tobacco + confounders)
#   3. Runs Random Forest with only tobacco predictors
#   4. Runs LASSO logistic regression with all predictors
#   5. Runs LASSO logistic regression with only tobacco predictors
#   6. Generates variable importance plots for each model
#   7. Saves importance tables and plots to outputs/ directory
# =============================================================================

# 1. Setup --------------------------------------------------------------------

# Source custom functions
source("R/plotting.R")

# Load required packages
library(dplyr)
library(ggplot2)
library(randomForest)
library(glmnet)

# Create output directories if needed
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# Set seed for reproducibility
set.seed(123)

# 2. Load cleaned data --------------------------------------------------------

cleaned_data_path <- "data/cleaned_data.rds"
if (!file.exists(cleaned_data_path)) {
  stop("Cleaned data not found. Please run 02_clean_and_impute.R first.")
}
data <- readRDS(cleaned_data_path)
cat("Loaded cleaned data with", nrow(data), "rows and", ncol(data), "columns\n")

# Create factor outcome for randomForest (classification)
data$marijuana_use_fac <- as.factor(data$marijuana_use)

# 3. Define predictor sets ----------------------------------------------------

# Tobacco predictors (four-level categorical variables)
tobacco_vars <- c("cigarettes", "e_product", "trad_cigar", "cigarillo",
                  "filt_cigar", "pipe", "hookah", "snus", "smokeless", "pouches")

# Confounding factors
confounders <- c("income", "education", "age_group", "gender", "race", "region", "bmi")

# All predictors (tobacco + confounders)
all_vars <- c(tobacco_vars, confounders)

# 4. Random Forest Model 1: All predictors -----------------------------------

cat("\n=== Random Forest (All predictors) ===\n")
cat("Fitting Random Forest with", length(all_vars), "predictors...\n")

rf_model1 <- randomForest(
  marijuana_use_fac ~ .,
  data = data[, c(all_vars, "marijuana_use_fac")],
  importance = TRUE,
  ntree = 500,
  na.action = na.omit
)

# Extract importance (MeanDecreaseGini)
importance_rf1 <- as.data.frame(importance(rf_model1, type = 2))
importance_rf1$Variable <- rownames(importance_rf1)
colnames(importance_rf1)[1] <- "Importance"
importance_rf1 <- importance_rf1[order(importance_rf1$Importance, decreasing = TRUE), ]

# Save importance table
write.csv(importance_rf1, file = "outputs/tables/rf_importance_all_predictors.csv", row.names = FALSE)

# Generate importance plot
rf_plot1 <- plot_rf_importance(importance_rf1, 
                               title = "Variable Importance (Random Forest - All Predictors)")
ggsave(filename = "outputs/figures/rf_importance_all.png",
       plot = rf_plot1, width = 8, height = 6, dpi = 300)
cat("Random Forest (all) importance plot saved to outputs/figures/rf_importance_all.png\n")

# 5. Random Forest Model 2: Tobacco only -------------------------------------

cat("\n=== Random Forest (Tobacco only) ===\n")
cat("Fitting Random Forest with", length(tobacco_vars), "tobacco predictors...\n")

rf_model2 <- randomForest(
  marijuana_use_fac ~ .,
  data = data[, c(tobacco_vars, "marijuana_use_fac")],
  importance = TRUE,
  ntree = 500,
  na.action = na.omit
)

importance_rf2 <- as.data.frame(importance(rf_model2, type = 2))
importance_rf2$Variable <- rownames(importance_rf2)
colnames(importance_rf2)[1] <- "Importance"
importance_rf2 <- importance_rf2[order(importance_rf2$Importance, decreasing = TRUE), ]

write.csv(importance_rf2, file = "outputs/tables/rf_importance_tobacco_only.csv", row.names = FALSE)

rf_plot2 <- plot_rf_importance(importance_rf2,
                               title = "Variable Importance (Random Forest - Tobacco Only)")
ggsave(filename = "outputs/figures/rf_importance_tobacco_only.png",
       plot = rf_plot2, width = 8, height = 5, dpi = 300)
cat("Random Forest (tobacco only) plot saved.\n")

# 6. LASSO Logistic Regression Model 1: All predictors -----------------------

cat("\n=== LASSO Logistic Regression (All predictors) ===\n")

# Create model matrix (exclude intercept)
x_all <- model.matrix(~ ., data = data[, all_vars])[, -1]
y <- data$marijuana_use

# Cross-validation to find optimal lambda
cv_lasso_all <- cv.glmnet(x_all, y, alpha = 1, family = "binomial", 
                          type.measure = "deviance")

# Extract coefficients at lambda.min
coef_lasso_all <- coef(cv_lasso_all, s = "lambda.min")
lasso_coef_all <- data.frame(
  variable = rownames(coef_lasso_all),
  coefficient = as.vector(coef_lasso_all)
)
lasso_coef_all <- lasso_coef_all %>% 
  filter(variable != "(Intercept)", coefficient != 0)

# Save LASSO coefficients
write.csv(lasso_coef_all, file = "outputs/tables/lasso_coefficients_all_predictors.csv", row.names = FALSE)

# Generate LASSO coefficient plot
lasso_plot1 <- plot_lasso_coefficients(lasso_coef_all,
                                       title = "LASSO Coefficients (All Predictors)")
ggsave(filename = "outputs/figures/lasso_coefficients_all.png",
       plot = lasso_plot1, width = 10, height = 6, dpi = 300)
cat("LASSO (all) coefficient plot saved.\n")

# 7. LASSO Logistic Regression Model 2: Tobacco only -------------------------

cat("\n=== LASSO Logistic Regression (Tobacco only) ===\n")

x_tobacco <- model.matrix(~ ., data = data[, tobacco_vars])[, -1]

cv_lasso_tobacco <- cv.glmnet(x_tobacco, y, alpha = 1, family = "binomial",
                              type.measure = "deviance")

coef_lasso_tobacco <- coef(cv_lasso_tobacco, s = "lambda.min")
lasso_coef_tobacco <- data.frame(
  variable = rownames(coef_lasso_tobacco),
  coefficient = as.vector(coef_lasso_tobacco)
)
lasso_coef_tobacco <- lasso_coef_tobacco %>% 
  filter(variable != "(Intercept)", coefficient != 0)

write.csv(lasso_coef_tobacco, file = "outputs/tables/lasso_coefficients_tobacco_only.csv", row.names = FALSE)

lasso_plot2 <- plot_lasso_coefficients(lasso_coef_tobacco,
                                       title = "LASSO Coefficients (Tobacco Only)")
ggsave(filename = "outputs/figures/lasso_coefficients_tobacco_only.png",
       plot = lasso_plot2, width = 8, height = 5, dpi = 300)
cat("LASSO (tobacco only) plot saved.\n")

# 8. Summary of key findings -------------------------------------------------

cat("\n=== Variable Importance Summary ===\n")
cat("Top 5 most important variables (Random Forest - all predictors):\n")
print(head(importance_rf1$Variable, 5))

cat("\nTop 5 tobacco variables (Random Forest - tobacco only):\n")
print(head(importance_rf2$Variable, 5))

cat("\nNon-zero LASSO coefficients (all predictors):\n")
print(lasso_coef_all)

cat("\nNon-zero LASSO coefficients (tobacco only):\n")
print(lasso_coef_tobacco)

# 9. Clean up -----------------------------------------------------------------

cat("\nMachine learning importance analysis completed successfully.\n")