# =============================================================================
# feature_engineering.R
# -----------------------------------------------------------------------------
# Functions for creating tobacco use stage variables, binary derivatives,
# and recoding confounding factors for the PATH Wave 7 data.
#
# These functions transform raw survey variables into analysis-ready predictors.
# They are intended to be used after initial data loading and cleaning.
# =============================================================================

# 1. Tobacco use stage (four-level categorical variable) ----------------------

#' Create a four-level tobacco use status variable.
#'
#' Maps raw PATH responses for a given tobacco product into a categorical
#' variable with levels: "0_Never", "1_Ever", "2_Past12M", "3_Current".
#'
#' @param data A data frame containing the raw PATH variables.
#' @param suffix Character. Product suffix, e.g., "CIGS" for cigarettes,
#'   "EPRODS" for electronic nicotine products.
#' @param output_var_name Character. Name of the new column to create.
#'
#' @return A data frame with the added column `output_var_name` (factor).
#' @export
#'
#' @examples
#' \dontrun{
#' data <- create_tobacco_status(data, "CIGS", "cigarettes")
#' }
create_tobacco_status <- function(data, suffix, output_var_name) {
  # Construct original variable names
  ever_var    <- paste0("R07R_A_EVR_", suffix)
  past_12m_var <- paste0("R07R_A_P12M_", suffix)
  past_30d_var <- paste0("R07R_A_P30D_", suffix)
  
  # Create four-level factor
  data[[output_var_name]] <- as.factor(
    ifelse(data[[past_30d_var]] == "(1) 1 = Yes", "3_Current",
           ifelse(data[[past_12m_var]] == "(1) 1 = Yes", "2_Past12M",
                  ifelse(data[[ever_var]] == "(1) 1 = Yes", "1_Ever",
                         ifelse(data[[ever_var]] == "(2) 2 = No", "0_Never", NA))))
  )
  return(data)
}

# 2. Binary variables from four-level status ----------------------------------

#' Create binary (ever / recent / current) variables from a four-level status.
#'
#' Derives three binary indicators:
#'   - ever:    1 if status is Ever, Past12M, or Current; 0 if Never.
#'   - recent:  1 if status is Past12M or Current; 0 if Never or Ever.
#'   - current: 1 if status is Current; 0 otherwise.
#'
#' @param data A data frame containing the four-level status variable.
#' @param status_var Character. Name of the four-level status column.
#'
#' @return A data frame with three additional columns:
#'   \code{status_var_ever}, \code{status_var_recent}, \code{status_var_current}.
#' @export
#'
#' @examples
#' \dontrun{
#' data <- create_binary_tobacco_vars(data, "cigarettes")
#' }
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

# 3. Wrapper that creates both categorical and binary variables --------------

#' Create categorical and binary tobacco variables, with frequency tables.
#'
#' Wrapper that applies \code{create_tobacco_status} and
#' \code{create_binary_tobacco_vars} sequentially, and prints the distribution
#' of each newly created variable.
#'
#' @param data A data frame.
#' @param suffix Character. Product suffix (e.g., "CIGS").
#' @param output_var_name Character. Base name for the four-level variable.
#'
#' @return A data frame with the four-level variable and its three binary
#'   derivatives added.
#' @export
#'
#' @examples
#' \dontrun{
#' data <- create_tobacco_vars(data, "CIGS", "cigarettes")
#' }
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

# 4. Process all 10 tobacco products ------------------------------------------

#' Apply tobacco feature engineering to all 10 products.
#'
#' Iterates over a predefined list of tobacco products and calls
#' \code{create_tobacco_vars} for each. The products and their corresponding
#' variable suffixes are:
#' \itemize{
#'   \item cigarettes  - CIGS
#'   \item e_product   - EPRODS
#'   \item trad_cigar  - GTRAD
#'   \item cigarillo   - GRILLO
#'   \item filt_cigar  - GFILTR
#'   \item pipe        - PIPE
#'   \item hookah      - HOOK
#'   \item snus        - SNUS
#'   \item smokeless   - SMKLS
#'   \item pouches     - NP
#' }
#'
#' @param data A data frame containing the raw PATH variables for all products.
#'
#' @return A data frame with all tobacco-related variables added.
#' @export
#'
#' @examples
#' \dontrun{
#' data <- process_all_tobacco_products(data)
#' }
process_all_tobacco_products <- function(data) {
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

# 5. Recode confounding factors -----------------------------------------------

#' Recode and label demographic and socioeconomic confounders.
#'
#' Transforms raw PATH variables into user-friendly factor variables:
#'   - gender (Male/Female)
#'   - income (5 household income brackets)
#'   - education (5 levels from < high school to bachelor or advanced)
#'   - age_group (6 age brackets)
#'   - race (White/Black/Other)
#'   - region (Northeast/Midwest/South/West)
#'   - bmi (numeric, original value; imputation to be done later)
#'
#' @param data A data frame containing the raw PATH confounder variables.
#'
#' @return A data frame with the following new columns:
#'   gender, income, education, age_group, race, region, bmi.
#' @export
#'
#' @examples
#' \dontrun{
#' data <- recode_confounders(data)
#' }
recode_confounders <- function(data) {
  # Gender
  data$gender <- factor(data$R07R_A_SEX_IMP)
  levels(data$gender) <- c("Male", "Female")
  
  # Household income
  data$income <- factor(data$R07R_A_AM0030)
  levels(data$income) <- c(
    "Less than $10K", "$10K to $24K", "$25K to $49K",
    "$50K to $99K", "$100K or more"
  )
  
  # Education level
  data$education <- factor(data$R07R_A_AM0018_V2)
  levels(data$education) <- c(
    "< high school", "GED", "High school", "Some college", "Bachelor or advanced"
  )
  
  # Age category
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
  
  # Body Mass Index (numeric, keep as is for now)
  data$bmi <- data$R07R_A_BMI
  
  return(data)
}