# Tobacco Use and Marijuana Use Association Analysis

A data-driven study investigating the association between tobacco product use and frequent marijuana use using weighted statistical modeling and machine learning.

## 1. Project Overview

This project analyzes the relationship between tobacco use and frequent marijuana use based on the PATH Wave 7 dataset, which contains over 3,000 variables. The workflow includes comprehensive data cleaning, feature engineering, and survey-weighted analysis to ensure robust and interpretable results.

Four-category usage stage features are constructed for 10 types of tobacco products, with demographic confounders and survey weights incorporated into the analysis. Multicollinearity is assessed using the Generalized Variance Inflation Factor (GVIF) to ensure model stability.

To evaluate associations, weighted logistic regression models (both univariate and multivariate) are implemented, along with binary sensitivity analyses to validate robustness. In parallel, Random Forest and LASSO are applied for feature importance ranking and variable selection, providing cross-validation support for the regression findings.

All three methodological approaches yield consistent results, identifying little cigars, e-cigarettes, and cigarettes as the most strongly associated tobacco products with frequent marijuana use. The adjusted models achieve a pseudo R² ranging from 0.075 to 0.09, which is considered acceptable explanatory power in public health research.

## 2. Technical Highlights

- **High-dimensional survey data handling (3000+ variables)**  
  Performed end-to-end data processing on PATH Wave 7 dataset, including EDA, feature selection, and missing data strategies tailored by variable type and importance.

- **Custom feature engineering for behavioral stages**  
  Designed a reusable function to transform raw survey variables into standardized four-level usage stage features ("Never", "Ever", "Past 12M", "Current") across 10 tobacco products, enabling consistent cross-product comparison.

- **Survey-weighted statistical modeling (complex design)**  
  Implemented weighted logistic regression incorporating PSU, stratification, and sampling weights to correct for bias from complex survey design and ensure population-level inference.

- **Robust causal-oriented analysis design (non-causal setting)**  
  Structured analysis into univariate, multivariate, and sensitivity models to isolate associations while controlling for confounders and validating robustness under alternative variable encoding.

- **Multicollinearity diagnostics with GVIF**  
  Systematically validated model stability using adjusted GVIF (all < 2), ensuring reliable coefficient estimation in high-dimensional settings.

- **Cross-method validation (statistics + machine learning)**  
  Combined logistic regression, Random Forest, and LASSO for triangulation; consistent findings across methods significantly strengthen result credibility.

- **Interpretability-focused modeling for public health**  
  Prioritized interpretable models (odds ratios, pseudo R²) over black-box prediction, aligning with real-world public health research standards.

## 3. Analysis Objective & Core Methods

### Objective
Quantify the association between different tobacco products and frequent marijuana use (weekly or more), across four usage stages ("Never", "Ever", "Past 12M", "Current"). The goal is to identify high-risk tobacco products and usage patterns that are most strongly linked to marijuana use.

### Core Methods

- **Feature Engineering (Behavioral Stage Modeling)**  
  Transformed raw survey variables into standardized four-level categorical features for 10 tobacco products, with additional binary versions used for robustness checks.

- **Confounder-Controlled Modeling**  
  Incorporated key demographic and socioeconomic variables (age, sex, income, education, race, BMI, region) based on literature to reduce bias in estimated associations.

- **Survey-Weighted Logistic Regression**  
  Applied weighted logistic regression using PSU, stratification, and sampling weights to account for complex survey design and ensure population-level inference.

- **Three-Stage Association Analysis**  
  - Univariate models to estimate crude associations  
  - Multivariate models to obtain adjusted odds ratios (core results)  
  - Sensitivity analysis using binary features to validate robustness  

- **Multicollinearity Diagnostics (GVIF)**  
  Evaluated all predictors using adjusted GVIF (< 2), confirming model stability and reliability in multivariable settings.

- **Machine Learning for Feature Validation**  
  - Random Forest for variable importance ranking  
  - LASSO regression for feature selection  
  Used to cross-validate statistical findings and identify consistently important predictors.

## 4. Analysis Workflow

- **Data Loading**  
  Import and initialize PATH Wave 7 dataset for analysis.

- **Data Cleaning & Imputation**  
  Handle missing values using variable-specific strategies (deletion, median imputation, reference group imputation).

- **Weighted Regression Modeling**  
  Perform univariate and multivariate weighted logistic regression to estimate associations.

- **Sensitivity Analysis**  
  Re-run adjusted models using binary tobacco variables to validate robustness.

- **Machine Learning Validation**  
  Apply Random Forest and LASSO to evaluate variable importance and cross-check key findings.

## 5. Project Structure

```text
tobacco-use-and-marijuana-use-association-analysis/
├── R/  
│   ├── analysis_helpers.R      # Helper functions for modeling and evaluation  
│   ├── data_cleaning.R         # Data preprocessing and missing value handling  
│   ├── feature_engineering.R   # Tobacco usage feature construction  
│   └── plotting.R              # Visualization utilities (forest plots, importance plots)  
├── analysis/  
│   ├── 01_load_data.R          # Load and initialize dataset  
│   ├── 02_clean_and_impute.R   # Data cleaning and imputation  
│   ├── 03_weighted_regression.R# Weighted logistic regression (core analysis)  
│   ├── 04_sensitivity_analysis.R # Robustness checks with binary variables  
│   └── 05_ml_importance.R      # Random Forest & LASSO for feature validation  
├── data/                       # Data documentation (raw data not included)  
├── outputs/                    # Generated figures and tables  
├── reports/                    # Final report (PDF)  
├── renv.lock                   # Reproducible R environment  
└── *.Rproj                     # R project configuration  
```

- **Separation of concerns**: Core logic is modularized into reusable scripts (`R/`) and executable pipeline steps (`analysis/`)
- **Pipeline-driven workflow**: Numbered scripts (01–05) enforce a clear and reproducible analysis order
- **Reproducibility**: Dependency management via `renv` ensures consistent environments across runs
- **Analysis transparency**: Each step of data processing and modeling is explicitly scripted and traceable

## 6. How to Run

This project is implemented in R and organized with a clear, modular structure. It is intended to showcase analytical skills for job applications rather than for exact replication of results.

### Environment Setup
The project uses `renv` to manage dependencies, which ensures consistent R package versions. Users can restore the environment if they wish to run the scripts.

### Data Preparation
Place the required data files in the `data/` directory. See `data/README.md` for guidance on file organization and paths.

### Analysis Workflow
Scripts in the `analysis/` directory follow the logical steps of the project:
- `01_load_data.R` – Load and inspect the dataset.
- `02_clean_and_impute.R` – Clean data and handle missing values.
- `03_weighted_regression.R` – Core association analyses.
- `04_sensitivity_analysis.R` – Robustness checks.
- `05_ml_importance.R` – Variable importance assessment (Random Forest & LASSO).

### Outputs
Results are saved under the `outputs/` directory:
- Figures: `outputs/figures/`
- Tables: `outputs/tables/`
- Final report: `reports/final_report.pdf`
