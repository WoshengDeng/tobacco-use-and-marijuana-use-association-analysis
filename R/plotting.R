# =============================================================================
# plotting.R
# -----------------------------------------------------------------------------
# Custom visualization functions for the tobacco-marijuana association project.
#
# These functions produce publication-ready plots from analysis results:
#   - Forest plots for odds ratios
#   - Bar charts ranking odds ratios by effect size
#   - Variable importance plots from Random Forest
#   - Coefficient plots from LASSO regression
#
# All functions return ggplot2 objects, allowing further customization or
# saving with ggsave().
# =============================================================================

# Load required packages (these should be attached in the main script)
# library(ggplot2)
# library(dplyr)

# 1. Forest plot for adjusted odds ratios -------------------------------------

#' Create a forest plot from odds ratio results.
#'
#' The plot displays point estimates (OR) with horizontal error bars (CI).
#' A vertical dashed line at OR = 1 is added for reference.
#'
#' @param or_results Data frame with columns: Variable (character or factor),
#'   OR (numeric), CI_lower (numeric), CI_upper (numeric). Typically the output
#'   of `fit_adjusted_model` after removing the intercept row.
#' @param title Character. Plot title. Default NULL uses "Forest Plot".
#' @param x_lab Character. X-axis label. Default "Odds Ratio (log scale)".
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' \dontrun{
#' # Assuming 'cig_results' is a data frame from fit_adjusted_model()
#' plot_forest(cig_results, title = "Cigarettes and Marijuana Use")
#' }
plot_forest <- function(or_results, title = NULL, x_lab = "Odds Ratio (log scale)") {
  if (is.null(title)) title <- "Forest Plot"
  
  # Ensure Variable is a factor with levels in reverse order for nice plotting
  or_results <- or_results %>%
    mutate(Variable = factor(Variable, levels = rev(Variable)))
  
  p <- ggplot(or_results, aes(x = OR, y = Variable)) +
    geom_point(size = 3, color = "blue") +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2, color = "gray40") +
    geom_vline(xintercept = 1, linetype = "dashed", color = "red") +
    scale_x_log10() +
    labs(
      title = title,
      x = x_lab,
      y = NULL
    ) +
    theme_minimal(base_size = 14)
  
  return(p)
}

# 2. Odds Ratio ranking bar chart ---------------------------------------------

#' Create a bar chart of top odds ratios ranked by absolute deviation from 1.
#'
#' Bars are coloured based on significance and direction:
#'   - lightblue: significant OR > 1 (positive association)
#'   - pink: significant OR < 1 (negative association)
#'   - gray: non-significant (p >= 0.05)
#'
#' @param or_df Data frame with columns: Variable (character), OR (numeric),
#'   p_value (numeric). Must contain at least these three columns.
#' @param top_n Integer. Number of top variables to display. Default 10.
#' @param title Character. Plot title. Default NULL.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' \dontrun{
#' # Combine results from multiple models into one data frame
#' all_or <- bind_rows(cigarettes_or, e_product_or, trad_cigar_or)
#' plot_or_rank(all_or, top_n = 10)
#' }
plot_or_rank <- function(or_df, top_n = 10, title = NULL) {
  if (is.null(title)) title <- paste("Top", top_n, "Variables by Odds Ratio")
  
  # Compute absolute deviation from 1 and select top N
  top_df <- or_df %>%
    mutate(abs_OR = abs(OR - 1)) %>%
    arrange(desc(abs_OR)) %>%
    slice(1:top_n) %>%
    mutate(
      Color = case_when(
        p_value < 0.05 & OR > 1 ~ "lightblue",
        p_value < 0.05 & OR < 1 ~ "pink",
        TRUE ~ "gray"
      ),
      Variable = factor(Variable, levels = Variable[order(OR)])
    )
  
  p <- ggplot(top_df, aes(x = OR, y = Variable, fill = Color)) +
    geom_col(width = 0.6) +
    scale_fill_manual(values = c("lightblue" = "lightblue", "pink" = "pink", "gray" = "gray")) +
    labs(
      title = title,
      x = "Odds Ratio",
      y = "Variable"
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "none")
  
  return(p)
}

# 3. Random Forest importance plot --------------------------------------------

#' Create a horizontal bar chart of variable importance from Random Forest.
#'
#' The importance metric is typically Mean Decrease in Gini (type = 2) for
#' classification, or %IncMSE (type = 1) for regression.
#'
#' @param importance_df Data frame with columns: Variable (character) and
#'   Importance (numeric). Importance should be a positive value; larger means
#'   more important.
#' @param title Character. Plot title. Default "Variable Importance in Random Forest".
#' @param x_lab Character. X-axis label. Default "Mean Decrease in Gini".
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' \dontrun{
#' # Extract importance from randomForest object
#' imp <- as.data.frame(importance(rf_model, type = 2))
#' imp$Variable <- rownames(imp)
#' colnames(imp)[1] <- "Importance"
#' plot_rf_importance(imp)
#' }
plot_rf_importance <- function(importance_df, 
                               title = "Variable Importance in Random Forest",
                               x_lab = "Mean Decrease in Gini") {
  # Order by importance (ascending) so that the most important appears at top
  importance_df <- importance_df %>%
    arrange(Importance) %>%
    mutate(Variable = factor(Variable, levels = Variable))
  
  p <- ggplot(importance_df, aes(x = Importance, y = Variable)) +
    geom_bar(stat = "identity", fill = "lightblue") +
    labs(
      title = title,
      x = x_lab,
      y = NULL
    ) +
    theme_minimal(base_size = 13)
  
  return(p)
}

# 4. LASSO coefficient plot ---------------------------------------------------

#' Create a bar chart of LASSO coefficients, coloured by sign.
#'
#' Positive coefficients (associated with increased odds) are coloured
#' lightblue; negative coefficients (protective) are coloured pink.
#'
#' @param coef_df Data frame with columns: variable (character) and
#'   coefficient (numeric). The intercept row should already be removed.
#' @param title Character. Plot title. Default "LASSO Coefficients for Marijuana Use".
#' @param x_lab Character. X-axis label. Default "Coefficient".
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' \dontrun{
#' # After cv.glmnet, extract coefficients at lambda.min
#' coef_lasso <- coef(cv.lasso, s = "lambda.min")
#' coef_df <- data.frame(
#'   variable = rownames(coef_lasso)[-1],
#'   coefficient = as.vector(coef_lasso)[-1]
#' )
#' plot_lasso_coefficients(coef_df)
#' }
plot_lasso_coefficients <- function(coef_df, 
                                    title = "LASSO Coefficients for Marijuana Use",
                                    x_lab = "Coefficient") {
  coef_df <- coef_df %>%
    filter(variable != "(Intercept)") %>%
    mutate(
      positive = coefficient > 0,
      variable = factor(variable, levels = variable[order(coefficient)])
    )
  
  p <- ggplot(coef_df, aes(x = coefficient, y = variable, fill = positive)) +
    geom_bar(stat = "identity") +
    scale_fill_manual(values = c("pink", "lightblue"), labels = c("Negative", "Positive")) +
    labs(
      title = title,
      x = x_lab,
      y = NULL,
      fill = "Effect"
    ) +
    theme_minimal(base_size = 8) +
    theme(plot.title = element_text(hjust = 0.5))
  
  return(p)
}