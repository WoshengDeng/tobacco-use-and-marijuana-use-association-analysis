# PATH Study Adult Data (Public-Use)

## Background

This project uses the Adult Questionnaire Data from the Population Assessment of Tobacco and Health (PATH) Study, part of the public-use files (ICPSR 36498) from the United States.

The PATH Study is a nationally representative longitudinal research initiative, launched in 2011 through a collaboration between:

- National Institute on Drug Abuse (NIDA)
- National Institutes of Health (NIH)
- Center for Tobacco Products (CTP) at the Food and Drug Administration (FDA)

The study aims to support tobacco regulatory efforts by examining patterns in tobacco use, public attitudes and beliefs, and associated health outcomes.

## Dataset Description

The PATH dataset is divided into:

1. **Public-use data** – accessible without special permissions.
2. **Restricted-use data** – contains sensitive information and requires approval to access.

This project focuses on the **public-use adult data**.

The PATH study collects data in **waves**, each covering roughly 1–2 years:

| Wave | Collection Period | Population |
|------|-----------------|------------|
| 1    | Sep 2013 – Dec 2014 | Youth & Adults |
| …    | … | … |
| 7    | Jan 2022 – Apr 2023 | Youth & Adults |

For each wave, the dataset includes **thousands of variables**, with separate questionnaires for **youth (12–17)** and **adults (18+)**. This project focuses on **adult data**, primarily **Wave 7**, with previous waves used for COVID-19 related comparisons.

**Wave 7 Adult Questionnaire** includes:

- Tobacco use patterns (cigarettes, e-cigarettes, cigars, smokeless tobacco)
- Cessation attempts
- Exposure to tobacco marketing
- Health-related outcomes
- COVID-19 impact on tobacco use behaviors

Variables in the codebook are displayed as:

1. **Frequency tables** – categorical variables with labels and unweighted counts
2. **Summary statistics** – numeric variables (mean, median, SD)
3. **Suppressed displays** – free-text responses, lengthy categorical variables, or ID variables (e.g., CASEID)

Variable naming example:

- `R07R_A_P30D_CIGS` → Wave 7, adult data, past 30-day cigarette use

## Data Complexity

- Wave 7 codebook spans over **2,300 pages**, with thousands of variables
- Many variables have **>50% missing values**
- To reduce complexity, we focused on **aggregated variables** (~800 pages)
- Each team member manually selected relevant variables (~200 pages/person)

Key selected variables include:

- **Smoking behavior**: smoking in the past 30 days, living with a current smoker
- **Socio-demographics**: education, income, gender, ethnicity, home ownership
- **Mental health scores**: internalization & externalization

## Notes

- Only **public-use adult data** is included in this project
- Original dataset is highly complex; preprocessing and variable selection were crucial
- This README serves as a reference for the dataset and variables used in analysis

## References

- Inter-university Consortium for Political and Social Research. (n.d.). *Population Assessment of Tobacco and Health (PATH) Study Series*. ICPSR. [https://www.icpsr.umich.edu/web/NAHDAP/series/606/publications](https://www.icpsr.umich.edu/web/NAHDAP/series/606/publications)