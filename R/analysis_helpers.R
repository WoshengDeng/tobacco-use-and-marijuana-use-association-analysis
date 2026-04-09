# =============================================================================
# analysis_helpers.R
# -----------------------------------------------------------------------------
# Statistical helper functions for weighted logistic regression analyses.
#
# These functions fit univariate and multivariable models using the survey
# package, extract odds ratios, confidence intervals, p-values, and pseudo
# R-squared. They return tidy data frames suitable for further processing or
# plotting (e.g., by functions in plotting.R).
# =============================================================================

# Load required packages (these should be attached in the main script)
# library(survey)
# library(dplyr)

# 1. Crude (univariate) weighted logistic regression --------------------------

#' Perform crude (unadjusted) weighted logistic regression for a single predictor.
#'
#' @param x_var Character. Name of the predictor variable (e.g., "cigarettes").
#' @param design Survey design object from \code{svydesign}.
#'
#' @return A data frame with columns: OR, CI_lower, CI_upper, p_value.
#'   Rows correspond to the levels of the predictor (including reference if present).
#' @export
#'
#' @examples
#' \dontrun{
#' crude_cor_analysis("cigarettes", survey_design)
#' }
crude_cor_analysis <- function(x_var, design) {
  formula <- as.formula(paste("marijuana_use ~", x_var))
  model <- svyglm(formula, design = design, family = "binomial")
  
  coef_est <- coef(model)
  conf_int <- confint(model)
  p_vals <- summary(model)$coefficients[, 4]
  
  results <- data.frame(
    OR = round(exp(coef_est), 3),
    CI_lower = round(exp(conf_int[, 1]), 3),
    CI_upper = round(exp(conf_int[, 2]), 3),
    p_value = round(p_vals, 4)
  )
  return(results)
}

# 2. Adjusted weighted logistic regression (multivariable) --------------------

#' Fit adjusted weighted logistic regression model with confounders.
#'
#' The model includes the predictor of interest plus a fixed set of confounders:
#' income, education, age_group, gender, race, region, bmi.
#'
#' @param x_var Character. Name of the predictor variable (e.g., "cigarettes").
#' @param design Survey design object.
#' @param return_r2 Logical. If TRUE, the returned data frame has an attribute
#'   "r2_mcfadden" containing McFadden's pseudo R-squared.
#'
#' @return A data frame with columns: Variable, OR, CI_lower, CI_upper, p_value.
#'   Rows correspond to the levels of the predictor (intercept excluded).
#' @export
#'
#' @examples
#' \dontrun{
#' cig_results <- fit_adjusted_model("cigarettes", survey_design)
#' print(cig_results)
#' }
fit_adjusted_model <- function(x_var, design, return_r2 = TRUE) {
  # Build formula with confounders
  formula_str <- paste("marijuana_use ~", x_var,
                       "+ income + education + age_group + gender + race + region + bmi")
  formula <- as.formula(formula_str)
  model <- svyglm(formula, design = design, family = "binomial")
  
  # Extract results
  coefs <- coef(summary(model))
  OR <- exp(coef(model))
  CI <- exp(confint(model))
  
  results <- data.frame(
    Variable = names(OR),
    OR = round(OR, 3),
    CI_lower = round(CI[, 1], 3),
    CI_upper = round(CI[, 2], 3),
    p_value = round(coefs[, 4], 4)
  )
  
  # Remove intercept row
  results <- results[results$Variable != "(Intercept)", ]
  
  # Add pseudo R-squared as attribute if requested
  if (return_r2) {
    null_model <- svyglm(marijuana_use ~ 1, design = design, family = "binomial")
    r2_mcfadden <- 1 - logLik(model)/logLik(null_model)
    attr(results, "r2_mcfadden") <- round(as.numeric(r2_mcfadden), 4)
  }
  
  return(results)
}

# 3. Sensitivity analysis using binary tobacco variables ----------------------

#' Perform sensitivity analysis using binary (ever/recent/current) versions.
#'
#' For a given tobacco product, this function runs three separate adjusted
#' weighted logistic regression models using the binary versions:
#'   - tobacco_ever
#'   - tobacco_recent
#'   - tobacco_current
#'
#' @param tobacco_type Character. Base name of the tobacco variable (e.g., "cigarettes").
#' @param design Survey design object.
#'
#' @return A data frame with columns: Variable, OR, CI_lower, CI_upper, p_value.
#' @export
#'
#' @examples
#' \dontrun{
#' sensitivity_analysis("cigarettes", survey_design)
#' }
sensitivity_analysis <- function(tobacco_type, design) {
  vars <- paste0(tobacco_type, "_", c("ever", "recent", "current"))
  results <- data.frame()
  
  for (var in vars) {
    formula_str <- paste("marijuana_use ~", var,
                         "+ income + education + age_group + gender + race + region + bmi")
    formula <- as.formula(formula_str)
    
    model <- try(svyglm(formula, design = design, family = "binomial"), silent = TRUE)
    if (inherits(model, "try-error")) {
      warning("Model failed for variable: ", var)
      next
    }
    
    coef_name <- grep(paste0("^", var), names(coef(model)), value = TRUE)
    model_summary <- coef(summary(model))
    
    res <- data.frame(
      Variable = var,
      OR = round(exp(coef(model)[coef_name]), 3),
      CI_lower = round(exp(confint(model)[coef_name, 1]), 3),
      CI_upper = round(exp(confint(model)[coef_name, 2]), 3),
      p_value = format.pval(model_summary[coef_name, "Pr(>|t|)"], digits = 4, eps = 1e-4)
    )
    results <- rbind(results, res)
  }
  return(results)
}

# 4. Helper: Extract odds ratios from a fitted svyglm model -------------------

#' Extract odds ratios, confidence intervals, and p-values from a fitted model.
#'
#' Useful when you have a custom model not using the standard confounder set.
#'
#' @param model A fitted \code{svyglm} object.
#' @param round_digits Integer. Number of decimal places for OR and CI. Default 3.
#'
#' @return A data frame with columns: Variable, OR, CI_lower, CI_upper, p_value.
#' @export
#'
#' @examples
#' \dontrun{
#' model <- svyglm(marijuana_use ~ cigarettes + income, design = survey_design)
#' extract_or_table(model)
#' }
extract_or_table <- function(model, round_digits = 3) {
  coefs <- coef(summary(model))
  OR <- exp(coef(model))
  CI <- exp(confint(model))
  
  results <- data.frame(
    Variable = names(OR),
    OR = round(OR, round_digits),
    CI_lower = round(CI[, 1], round_digits),
    CI_upper = round(CI[, 2], round_digits),
    p_value = round(coefs[, 4], 4)
  )
  return(results)
}