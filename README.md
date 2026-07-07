# employee-attrition-logistic-regression

Finding out what makes employees leave a company, using logistic regression. Written in R.

The dataset has 1,470 employees described by 28 features (income, overtime, job level, satisfaction, and so on), and the goal is to model whether an employee left. I went through univariate and bivariate analysis, then used LASSO and stepwise (BIC) selection to reduce 27 predictors down to 13, and interpreted the drivers of attrition through odds ratios.

## Files

- `logistic_regression_analysis.R` — the full R analysis (data exploration, model selection, final model and interpretation)
- `report.pdf` — the written report with the findings
