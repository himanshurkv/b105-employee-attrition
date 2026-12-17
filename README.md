# Employee Attrition Analysis (B105 Applied Statistical Modelling)

A statistical analysis in R of the factors linked to employees leaving a company, written for the B105 Applied Statistical Modelling individual project.

## Business problem

Employee turnover is expensive. This project looks at which factors (workload, pay, satisfaction, tenure, personal circumstances) are linked to attrition, and how well employees at risk of leaving can be identified, so HR can target its retention measures.

## Hypotheses (α = 0.05)

| | Hypothesis | Test |
|---|---|---|
| H1 | Overtime and attrition are associated | Chi-square test of independence |
| H2 | Monthly income differs between leavers and stayers | Welch two-sample t-test (Wilcoxon as robustness check) |
| H3 | At least one predictor is related to attrition | Multiple logistic regression (likelihood-ratio test, ROC/AUC) |

## Dataset

IBM HR Analytics Employee Attrition & Performance: 1,470 employees, 35 variables. The dataset is fictional and was created by IBM data scientists.

Source: https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset

Download `WA_Fn-UseC_-HR-Employee-Attrition.csv` from Kaggle and place it in the `data/` folder.

## Repository structure

```
├── attrition_analysis.R   # full analysis, run top to bottom
├── data/                  # put the Kaggle CSV here
├── figures/               # plots created by the script
└── outputs/               # tables created by the script (CSV / TXT)
```

## How to run

1. Install R (4.2 or later) and RStudio.
2. Clone this repository and put the CSV in `data/`.
3. Open `attrition_analysis.R` in RStudio and set the working directory to the repository folder (*Session → Set Working Directory → To Source File Location*).
4. Run the whole script. Missing packages (`dplyr`, `tidyr`, `ggplot2`, `car`, `pROC`) are installed automatically.

The random seed is fixed (`set.seed(105)`), so the train/test split and all results can be reproduced.

## Script sections

0. Setup: packages and seed
1. Load the data
2. Cleaning and preparation: missing values, duplicates, constant columns, factor conversion, outliers, log transform
3. Exploratory data analysis: descriptive statistics, attrition rates, correlations, Figures 1–5
4. H1: chi-square test, expected counts, Cramér's V
5. H2: Shapiro–Wilk, Q-Q plots, Levene's test, Welch t-test, Cohen's d, Wilcoxon test
6. H3: stratified split, logistic regression, likelihood-ratio test, odds ratios, VIF, Box–Tidwell, Cook's distance, threshold tuning, confusion matrix, ROC/AUC
7. Session information
