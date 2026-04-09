# =============================================================================
# data_cleaning.R
# -----------------------------------------------------------------------------
# Functions for loading, cleaning, and preprocessing the PATH Wave 7 data.
# This script is part of the tobacco-marijuana association analysis project.
#
# All functions assume that the raw .rda files are stored in the `data/`
# directory of the project root.
# =============================================================================

# Load required packages -------------------------------------------------------
library(dplyr)      # for data manipulation
library(tidyr)      # for trimws etc.
library(survey)     # for svydesign (used later, but loaded here for completeness)
library(car)        # for vif (multicollinearity check)

# 1. Load and merge datasets --------------------------------------------------

#' Load PATH Wave 7 main and weight datasets, clean PERSONID, and merge.
#'
#' @param main_path Character. Path to the main data .rda file (relative to project root).
#' @param weight_path Character. Path to the weight data .rda file.
#' @return A data frame containing the merged data with weight variables.
#' @export
#'
#' @examples
#' \dontrun{
#' dat <- load_and_merge_data("data/36498-7001-Data.rda",
#'                            "data/36498-7331-Data.rda")
#' }
load_and_merge_data <- function(main_path = "data/36498-7001-Data.rda",
                                weight_path = "data/36498-7331-Data.rda") {
  # Load main data
  load(main_path)
  main_data <- da36498.7001
  
  # Load weight data
  load(weight_path)
  weight_data <- da36498.7331
  
  # Trim whitespace from PERSONID in both datasets
  main_data$PERSONID <- trimws(as.character(main_data$PERSONID))
  weight_data$PERSONID <- trimws(as.character(weight_data$PERSONID))
  
  # Select weight-related columns and merge
  weight_subset <- weight_data[, c("PERSONID", "R07_A_C07WGT", "VARSTRAT", "VARPSU")]
  merged_data <- merge(main_data, weight_subset, by = "PERSONID", all = FALSE)
  
  # Check for NAs in key weight columns
  if (any(is.na(merged_data$R07_A_C07WGT))) warning("NAs found in R07_A_C07WGT")
  if (any(is.na(merged_data$VARSTRAT)))    warning("NAs found in VARSTRAT")
  if (any(is.na(merged_data$VARPSU)))      warning("NAs found in VARPSU")
  
  return(merged_data)
}

# 2. Tobacco use feature engineering -------------------------------------------

#' Create a four-level tobacco use status variable.
#'
#' @param data Data frame containing the raw PATH variables.
#' @param suffix Character. Product suffix, e.g., "CIGS", "EPRODS".
#' @param output_var_name Character. Name of the new column to create.
#' @return Data frame with the added categorical variable.
#' @export
create_tobacco_status <- function(data, suffix, output_var_name) {
  ever_var    <- paste0("R07R_A_EVR_", suffix)
  past_12m_var <- paste0("R07R_A_P12M_", suffix)
  past_30d_var <- paste0("R07R_A_P30D_", suffix)
  
  data[[output_var_name]] <- as.factor(
    ifelse(data[[past_30d_var]] == "(1) 1 = Yes", "3_Current",
           ifelse(data[[past_12m_var]] == "(1) 1 = Yes", "2_Past12M",
                  ifelse(data[[ever_var]] == "(1) 1 = Yes", "1_Ever",
                         ifelse(data[[ever_var]] == "(2) 2 = No", "0_Never", NA))))
  )
  return(data)
}

#' Create binary (ever / recent / current) variables from a four-level status.
#'
#' @param data Data frame containing the four-level status variable.
#' @param status_var Character. Name of the four-level status column.
#' @return Data frame with three additional binary factor columns.
#' @export
create_binary_tobacco_vars <- function(data, status_var) {
  ever_var   <- paste0(status_var, "_ever")
  recent_var <- paste0(status_var, "_recent")
  current_var <- paste0(status_var, "_current")
  
  data[[ever_var]] <- as.factor(
    ifelse(data[[status_var]] %in% c("1_Ever", "2_Past12M", "3_Current"), 1,
           ifelse(data[[status_var]] == "0_Never", 0, NA))
  )
  
  data[[recent_var]] <- as.factor(
    ifelse(data[[status_var]] %in% c("2_Past12M", "3_Current"), 1,
           ifelse(data[[status_var]] %in% c("0_Never", "1_Ever"), 0, NA))
  )
  
  data[[current_var]] <- as.factor(
    ifelse(data[[status_var]] == "3_Current", 1,
           ifelse(data[[status_var]] %in% c("0_Never", "1_Ever", "2_Past12M"), 0, NA))
  )
  return(data)
}

#' Wrapper to create both categorical and binary tobacco variables, with table output.
#'
#' @param data Data frame.
#' @param suffix Character. Product suffix.
#' @param output_var_name Character. Base name for the four-level variable.
#' @return Data frame with all tobacco variables added.
#' @export
create_tobacco_vars <- function(data, suffix, output_var_name) {
  data <- create_tobacco_status(data, suffix, output_var_name)
  data <- create_binary_tobacco_vars(data, output_var_name)
  
  # Print frequency distributions
  cat("\n==== Data Distribution of", output_var_name, "====\n")
  print(table(data[[output_var_name]], useNA = "ifany"))
  
  ever_var   <- paste0(output_var_name, "_ever")
  recent_var <- paste0(output_var_name, "_recent")
  current_var <- paste0(output_var_name, "_current")
  print(table(data[[ever_var]], useNA = "ifany"))
  print(table(data[[recent_var]], useNA = "ifany"))
  print(table(data[[current_var]], useNA = "ifany"))
  
  return(data)
}

#' Process all 10 tobacco products by applying create_tobacco_vars repeatedly.
#'
#' @param data Data frame (merged PATH data).
#' @return Data frame with all tobacco variables added.
#' @export
process_all_tobacco_products <- function(data) {
  # List of products: (suffix, output_var_name)
  products <- list(
    c("CIGS",   "cigarettes"),
    c("EPRODS", "e_product"),
    c("GTRAD",  "trad_cigar"),
    c("GRILLO", "cigarillo"),
    c("GFILTR", "filt_cigar"),
    c("PIPE",   "pipe"),
    c("HOOK",   "hookah"),
    c("SNUS",   "snus"),
    c("SMKLS",  "smokeless"),
    c("NP",     "pouches")
  )
  
  for (prod in products) {
    data <- create_tobacco_vars(data, prod[1], prod[2])
  }
  return(data)
}

# 3. Confounding variables -----------------------------------------------------

#' Recode and label confounding factors (demographics, SES, BMI, region).
#'
#' @param data Data frame.
#' @return Data frame with newly created labelled columns:
#'   gender, income, education, age_group, race, region, bmi.
#' @export
process_confounders <- function(data) {
  # Gender
  data$gender <- factor(data$R07R_A_SEX_IMP)
  levels(data$gender) <- c("Male", "Female")
  
  # Income (household)
  data$income <- factor(data$R07R_A_AM0030)
  levels(data$income) <- c(
    "Less than $10K", "$10K to $24K", "$25K to $49K",
    "$50K to $99K", "$100K or more"
  )
  
  # Education
  data$education <- factor(data$R07R_A_AM0018_V2)
  levels(data$education) <- c(
    "< high school", "GED", "High school", "Some college", "Bachelor or advanced"
  )
  
  # Age group
  data$age_group <- factor(data$R07R_A_AGECAT6)
  levels(data$age_group) <- c(
    "18 to 24", "25 to 34", "35 to 44", "45 to 54", "55 to 64", "65 or more"
  )
  
  # Race
  data$race <- factor(data$R07R_A_RACECAT3)
  levels(data$race) <- c("White", "Black", "Other")
  
  # Census region
  data$region <- factor(data$R07X_CB_REGION)
  levels(data$region) <- c("Northeast", "Midwest", "South", "West")
  
  # BMI (numeric, will be imputed later)
  data$bmi <- data$R07R_A_BMI
  
  return(data)
}

# 4. Outcome variable ----------------------------------------------------------

#' Create binary marijuana use outcome.
#'
#' @param data Data frame.
#' @return Data frame with added column `marijuana_use` (1 = use, 0 = no use),
#'   and rows with NA outcome removed.
#' @export
create_outcome <- function(data) {
  data$marijuana_use <- ifelse(
    data$R07_AX0175_02 == "(1) 1 = Marked", 1,
    ifelse(data$R07_AX0175_02 == "(2) 2 = Not Marked", 0, NA)
  )
  # Remove NA outcomes
  data <- data[!is.na(data$marijuana_use), ]
  cat("Outcome distribution after removing NA:\n")
  print(table(data$marijuana_use, useNA = "always"))
  return(data)
}

# 5. Missing data handling -----------------------------------------------------

#' Handle missing values in tobacco, confounder, and BMI variables.
#'
#' Strategy:
#'   - Tobacco variables (10 products): listwise deletion (NA < 2%).
#'   - BMI: median imputation, then categorised into BMI groups.
#'   - Income: median imputation using factor levels.
#'   - Race: impute with reference category "White".
#'   - Education: listwise deletion (minimal missing).
#'
#' @param data Data frame.
#' @return Data frame with missing values treated.
#' @export
handle_missing_values <- function(data) {
  # Tobacco variables (listwise deletion)
  tobacco_vars <- c("cigarettes", "e_product", "trad_cigar", "cigarillo",
                    "filt_cigar", "pipe", "hookah", "snus", "smokeless", "pouches")
  for (var in tobacco_vars) {
    data <- data[!is.na(data[[var]]), ]
  }
  
  # BMI: median imputation (numeric) then categorisation
  data$bmi[is.na(data$bmi)] <- median(data$bmi, na.rm = TRUE)
  data$bmi <- cut(data$bmi,
                  breaks = c(-Inf, 18.5, 24.9, 29.9, Inf),
                  labels = c("Underweight", "Normal", "Overweight", "Obese"),
                  right = TRUE)
  
  # Income: median imputation (by factor level)
  income_levels <- levels(data$income)
  income_numeric <- as.numeric(data$income)
  income_median <- median(income_numeric, na.rm = TRUE)
  income_median_factor <- income_levels[round(income_median)]
  data$income[is.na(data$income)] <- income_median_factor
  data$income <- factor(data$income, levels = income_levels)
  
  # Race: impute with reference category "White"
  race_levels <- levels(data$race)
  reference_race <- "White"
  data$race[is.na(data$race)] <- reference_race
  data$race <- factor(data$race, levels = race_levels)
  
  # Education: listwise deletion (very few missing)
  data <- data[!is.na(data$education), ]
  
  return(data)
}

# 6. Multicollinearity check (diagnostic) -------------------------------------

#' Check multicollinearity using Generalized Variance Inflation Factor (GVIF).
#'
#' @param data Data frame with all predictors (tobacco + confounders).
#' @return A data frame containing GVIF values for each predictor.
#' @export
check_multicollinearity <- function(data) {
  # Build a linear model with all predictors (outcome not needed for VIF)
  formula_vif <- as.formula(
    "marijuana_use ~ income + education + age_group + gender + race + region + bmi +
     cigarettes + e_product + trad_cigar + cigarillo + filt_cigar + pipe +
     hookah + snus + smokeless + pouches"
  )
  vif_model <- lm(formula_vif, data = data)
  vif_results <- car::vif(vif_model)
  return(vif_results)
}