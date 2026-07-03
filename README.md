# Predictors of Net Income at Age 25

Nested multiple linear regression analysis of a national UK cohort study, examining how demographics, socioeconomic background, education, and adolescent behavioural factors predict income at age 25.

**Stack:** R (base regression, `car`, `ggplot2`) · LSYPE cohort data (5,792 individuals)

**[Open the results dashboard →](portfolio_dashboard.html)** (download and open in a browser — shows the real model results below)

---

## Overview

Using data from the Longitudinal Study of Young People in England (LSYPE) — a nationally representative cohort tracked from age 14 to 25 — this project estimates three nested linear regression models to assess how much of the variation in income at 25 is explained by demographic characteristics, family socioeconomic background, educational attainment, and early-life behavioural/psychological factors, in that order.

**Read [`report/ST211_Group_Report.pdf`](report/ST211_Group_Report.pdf) for the full write-up** — data preparation, full regression tables, diagnostics, and a plain-language summary of the findings.

## Key Findings

| Factor | Effect on income at 25 |
|---|---|
| Has a degree | +22% vs. no degree |
| Female (vs. male) | −10.6% |
| Household income at 14 (+£10k) | +2% |
| Attitude to school (+10 points) | +9.9% |
| Ethnicity: Indian (vs. White British) | Significantly higher |
| Mental health at 15 | No significant individual effect |

Model fit improved at every stage (R² rose from 0.019 to 0.052; AIC fell from 3,489 to 3,464.5), with each addition a statistically significant improvement over the last — though the R² of the final model is still low, meaning income at 25 is shaped by many factors this analysis can't observe. The model identifies real, statistically robust associations; it isn't a predictive tool for any one person's income.

## Method

Three models were fit on the same 1,371-observation complete-case sample so their F-tests and AIC values are directly comparable:

1. **Demographics** — ethnicity, sex, disability status
2. **+ Socioeconomic background & education** — degree attainment, family social class (NS-SEC), household income at 14
3. **+ Behavioural factors** — attitude to school at 14, GHQ-12 mental health score at 15

An interaction model (ethnicity × degree attainment) was also tested to check whether the return on getting a degree varies by ethnic group — it's a statistically significant addition, but most individual interaction terms aren't, so it's treated as a supplementary check rather than the preferred specification.

Diagnostics covered multicollinearity (VIF), standardised residuals, Cook's distance, and DFFITS for influential observations, with a robustness check re-fitting the model after removing high-residual outliers.

## Notes

- `exploratory_and_drafts/` holds an earlier individual exploration of the same dataset, kept for reference.
- `reference/` has the LSYPE data dictionary and a variable-list summary, useful for decoding the column names in `data/net_annual_group.csv`.

## Project Structure

```
├── README.md
├── portfolio_dashboard.html         # Real model results, open in a browser
├── report/
│   └── ST211_Group_Report.pdf       # Full write-up: methodology, results, diagnostics
├── analysis/
│   └── regression_analysis.R        # The three nested models, diagnostics, interaction check
├── data/
│   └── net_annual_group.csv         # LSYPE extract used for estimation
├── reference/
│   ├── LSYPE_data_dictionary.pdf    # Official variable definitions
│   └── variable_list.xlsx           # Quick-reference variable summary
└── exploratory_and_drafts/          # Earlier individual exploration, kept for reference
```

## Setup

```r
install.packages(c("car", "ggplot2"))
```

Run `analysis/regression_analysis.R` with `data/net_annual_group.csv` in the working directory.

## Skills Used

`R` · `Multiple Linear Regression` · `Nested Model Comparison` · `Regression Diagnostics` · `Survey/Cohort Data`
