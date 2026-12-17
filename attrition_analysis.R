# =============================================================================
# B105 Applied Statistical Modelling - Individual Project
# Employee attrition analysis
#
# Dataset: IBM HR Analytics Employee Attrition & Performance (Kaggle)
# https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset
#
# Business problem: which factors are linked to employees leaving the company,
# and can employees at risk of leaving be identified in advance?
#
# Hypotheses (alpha = 0.05)
#   H1: Overtime and attrition are associated            -> chi-square test
#   H2: Monthly income differs between leavers/stayers   -> Welch t-test
#   H3: At least one predictor is related to attrition   -> logistic regression
#
# How to run: put the CSV in a folder called "data" next to this script,
# open the project in RStudio, and run the whole script (Ctrl/Cmd + Shift + Enter).
# Figures are saved to "figures/", tables to "outputs/".
# =============================================================================


# ---- 0. Setup ---------------------------------------------------------------

packages <- c("dplyr", "tidyr", "ggplot2", "car", "pROC")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)

library(dplyr)
library(tidyr)
library(ggplot2)
library(car)    # leveneTest(), vif()
library(pROC)   # roc(), auc(), coords()

set.seed(105)   # makes the train/test split reproducible

dir.create("figures", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

theme_set(theme_minimal(base_size = 12))
save_plot <- function(plot, file, width = 7, height = 5) {
  ggsave(file.path("figures", file), plot, width = width, height = height, dpi = 150)
}


# ---- 1. Load the data -------------------------------------------------------

# "UTF-8-BOM" stops the first column being read as "ï..Age" on some systems
hr_raw <- read.csv("data/WA_Fn-UseC_-HR-Employee-Attrition.csv",
                   fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

dim(hr_raw)     # expected: 1470 rows, 35 columns
str(hr_raw)


# ---- 2. Data cleaning and preparation ---------------------------------------

# 2.1 Missing values and duplicates
cat("Missing values:", sum(is.na(hr_raw)), "\n")
cat("Duplicate rows:", sum(duplicated(hr_raw)), "\n")
colSums(is.na(hr_raw))[colSums(is.na(hr_raw)) > 0]   # lists any column with NAs

# 2.2 Columns with a single value carry no information
constant_cols <- names(hr_raw)[sapply(hr_raw, function(x) length(unique(x)) == 1)]
cat("Constant columns removed:", constant_cols, "\n")

hr <- hr_raw %>%
  select(-all_of(constant_cols), -EmployeeNumber)   # EmployeeNumber is only an ID

# 2.3 Convert coded variables to labelled factors
likert4 <- c("Low", "Medium", "High", "Very High")

hr <- hr %>%
  mutate(
    Attrition      = factor(Attrition, levels = c("No", "Yes")),
    attrition_bin  = as.integer(Attrition == "Yes"),          # 0/1 for glm()
    OverTime       = factor(OverTime, levels = c("No", "Yes")),
    BusinessTravel = factor(BusinessTravel,
                            levels = c("Non-Travel", "Travel_Rarely", "Travel_Frequently")),
    across(c(Department, EducationField, Gender, JobRole, MaritalStatus), factor),
    across(c(EnvironmentSatisfaction, JobSatisfaction,
             RelationshipSatisfaction, JobInvolvement),
           ~ factor(.x, levels = 1:4, labels = likert4)),
    WorkLifeBalance = factor(WorkLifeBalance, levels = 1:4,
                             labels = c("Bad", "Good", "Better", "Best")),
    Education = factor(Education, levels = 1:5,
                       labels = c("Below College", "College", "Bachelor", "Master", "Doctor")),
    log_income = log(MonthlyIncome)   # income is right-skewed (see 3.2)
  )

str(hr)

# 2.4 Outliers in monthly income
income_outliers <- boxplot.stats(hr$MonthlyIncome)$out
cat("Monthly income outliers (1.5 x IQR rule):", length(income_outliers),
    " | smallest outlier:", min(income_outliers), "\n")
# Decision: keep them. They are plausible senior salaries, not data errors.

skewness <- function(x) mean((x - mean(x))^3) / sd(x)^3
cat("Skewness of MonthlyIncome:", round(skewness(hr$MonthlyIncome), 2), "\n")
cat("Skewness of log(MonthlyIncome):", round(skewness(hr$log_income), 2), "\n")


# ---- 3. Exploratory data analysis -------------------------------------------

# 3.1 The outcome variable
attrition_counts <- hr %>% count(Attrition) %>% mutate(percent = round(100 * n / sum(n), 1))
attrition_counts

fig1 <- ggplot(attrition_counts, aes(Attrition, n, fill = Attrition)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = paste0(n, " (", percent, "%)")), vjust = -0.4) +
  scale_fill_manual(values = c(No = "grey60", Yes = "firebrick")) +
  labs(title = "Figure 1: Employees who left vs stayed", x = "Attrition", y = "Employees")
save_plot(fig1, "fig1_attrition_count.png")

# 3.2 Descriptive statistics of numeric variables
num_vars <- c("Age", "MonthlyIncome", "YearsAtCompany", "DistanceFromHome",
              "YearsSinceLastPromotion", "NumCompaniesWorked", "TotalWorkingYears")

descriptives_overall <- hr %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "variable") %>%
  group_by(variable) %>%
  summarise(mean = mean(value), sd = sd(value), median = median(value),
            IQR = IQR(value), min = min(value), max = max(value), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
descriptives_overall

descriptives_by_group <- hr %>%
  select(Attrition, all_of(num_vars)) %>%
  pivot_longer(-Attrition, names_to = "variable") %>%
  group_by(variable, Attrition) %>%
  summarise(mean = mean(value), sd = sd(value), median = median(value), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
descriptives_by_group

write.csv(descriptives_overall,  "outputs/descriptives_overall.csv",  row.names = FALSE)
write.csv(descriptives_by_group, "outputs/descriptives_by_group.csv", row.names = FALSE)

fig2 <- ggplot(hr, aes(Attrition, MonthlyIncome, fill = Attrition)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_manual(values = c(No = "grey70", Yes = "firebrick")) +
  labs(title = "Figure 2a: Monthly income by attrition", x = "Attrition", y = "Monthly income")
save_plot(fig2, "fig2_income_by_attrition.png")

fig2b <- ggplot(hr, aes(MonthlyIncome, fill = Attrition)) +
  geom_histogram(bins = 30, colour = "white", position = "identity", alpha = 0.7) +
  scale_fill_manual(values = c(No = "grey60", Yes = "firebrick")) +
  labs(title = "Figure 2b: Distribution of monthly income", x = "Monthly income", y = "Employees")
save_plot(fig2b, "fig2b_income_histogram.png")

# 3.3 Attrition rate by categorical variables
cat_vars <- c("OverTime", "MaritalStatus", "BusinessTravel", "Department", "JobRole",
              "Gender", "JobSatisfaction", "EnvironmentSatisfaction", "WorkLifeBalance")

attrition_rates <- lapply(cat_vars, function(v) {
  hr %>%
    group_by(level = .data[[v]]) %>%
    summarise(employees = n(), leavers = sum(attrition_bin), .groups = "drop") %>%
    mutate(variable = v, level = as.character(level),
           attrition_rate = round(100 * leavers / employees, 1))
}) %>%
  bind_rows() %>%
  select(variable, level, employees, leavers, attrition_rate)
print(attrition_rates, n = Inf)
write.csv(attrition_rates, "outputs/attrition_rates.csv", row.names = FALSE)

fig3 <- attrition_rates %>%
  filter(variable == "OverTime") %>%
  ggplot(aes(level, attrition_rate, fill = level)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = paste0(attrition_rate, "%")), vjust = -0.4) +
  scale_fill_manual(values = c(No = "grey60", Yes = "firebrick")) +
  labs(title = "Figure 3: Attrition rate by overtime", x = "Works overtime", y = "Attrition rate (%)")
save_plot(fig3, "fig3_attrition_by_overtime.png")

fig4 <- attrition_rates %>%
  filter(variable == "JobRole") %>%
  ggplot(aes(reorder(level, attrition_rate), attrition_rate)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(attrition_rate, "%")), hjust = -0.1, size = 3.5) +
  coord_flip() +
  expand_limits(y = max(attrition_rates$attrition_rate) * 1.15) +
  labs(title = "Figure 4: Attrition rate by job role", x = NULL, y = "Attrition rate (%)")
save_plot(fig4, "fig4_attrition_by_jobrole.png")

# 3.4 Correlations between numeric variables
numeric_cols <- hr %>%
  select(where(is.numeric), -attrition_bin, -log_income)
cor_matrix <- round(cor(numeric_cols), 2)

# Pairs with |r| >= 0.7 (used to choose predictors for H3)
high_cor <- as.data.frame(as.table(cor_matrix)) %>%
  filter(as.character(Var1) < as.character(Var2), abs(Freq) >= 0.7) %>%
  arrange(desc(abs(Freq)))
high_cor
write.csv(high_cor, "outputs/high_correlations.csv", row.names = FALSE)

fig5 <- as.data.frame(as.table(cor_matrix)) %>%
  ggplot(aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                       limits = c(-1, 1), name = "r") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  labs(title = "Figure 5: Correlation matrix of numeric variables", x = NULL, y = NULL)
save_plot(fig5, "fig5_correlation_matrix.png", width = 9, height = 8)


# ---- 4. H1: Overtime and attrition (chi-square test) ------------------------

overtime_table <- table(OverTime = hr$OverTime, Attrition = hr$Attrition)
overtime_table
round(100 * prop.table(overtime_table, margin = 1), 1)   # attrition rate per group

chi_h1 <- chisq.test(overtime_table)   # Yates' correction applied by default for 2x2

# Assumption: all expected counts >= 5
chi_h1$expected
cat("Smallest expected count:", round(min(chi_h1$expected), 1), "\n")

chi_h1

# Effect size: Cramer's V
cramers_v <- sqrt(as.numeric(chi_h1$statistic) /
                    (sum(overtime_table) * (min(dim(overtime_table)) - 1)))
cat("Cramer's V:", round(cramers_v, 3), "\n")


# ---- 5. H2: Monthly income of leavers vs stayers (Welch t-test) -------------

# 5.1 Normality: Shapiro-Wilk per group + Q-Q plots
hr %>%
  group_by(Attrition) %>%
  summarise(n = n(),
            shapiro_W = shapiro.test(MonthlyIncome)$statistic,
            shapiro_p = shapiro.test(MonthlyIncome)$p.value)

fig6 <- ggplot(hr, aes(sample = MonthlyIncome)) +
  stat_qq(alpha = 0.5) +
  stat_qq_line(colour = "firebrick") +
  facet_wrap(~ Attrition, labeller = label_both) +
  labs(title = "Figure 6: Q-Q plots of monthly income", x = "Theoretical quantiles",
       y = "Sample quantiles")
save_plot(fig6, "fig6_income_qq.png", width = 8, height = 4.5)

# 5.2 Equal variances: Levene's test
leveneTest(MonthlyIncome ~ Attrition, data = hr)

# 5.3 Welch two-sample t-test (does not assume equal variances)
t_h2 <- t.test(MonthlyIncome ~ Attrition, data = hr, var.equal = FALSE)
t_h2   # CI is for mean(No) - mean(Yes)

# 5.4 Effect size: Cohen's d (pooled SD)
income_no  <- hr$MonthlyIncome[hr$Attrition == "No"]
income_yes <- hr$MonthlyIncome[hr$Attrition == "Yes"]
pooled_sd <- sqrt(((length(income_no) - 1) * var(income_no) +
                     (length(income_yes) - 1) * var(income_yes)) /
                    (length(income_no) + length(income_yes) - 2))
cohens_d <- (mean(income_no) - mean(income_yes)) / pooled_sd
cat("Cohen's d:", round(cohens_d, 3), "\n")

# 5.5 Robustness check: Wilcoxon rank-sum test (no normality assumption)
wilcox.test(MonthlyIncome ~ Attrition, data = hr, conf.int = TRUE)


# ---- 6. H3: Logistic regression model of attrition --------------------------

# 6.1 Stratified 70/30 train-test split (keeps ~16% leavers in both sets)
hr$row_id <- seq_len(nrow(hr))
train_ids <- hr %>%
  group_by(Attrition) %>%
  slice_sample(prop = 0.7) %>%
  pull(row_id)

train <- hr %>% filter(row_id %in% train_ids)
test  <- hr %>% filter(!row_id %in% train_ids)

cat("Training set:", nrow(train), "| Test set:", nrow(test), "\n")
round(100 * prop.table(table(train$Attrition)), 1)
round(100 * prop.table(table(test$Attrition)), 1)
cat("Leavers in test set:", sum(test$attrition_bin), "\n")

# 6.2 Fit the model
# Excluded on purpose (high correlation, see high_correlations.csv):
#   JobLevel, TotalWorkingYears (overlap with income/age),
#   YearsInCurrentRole, YearsWithCurrManager (overlap with YearsAtCompany)
model_formula <- attrition_bin ~ OverTime + log_income + Age + DistanceFromHome +
  NumCompaniesWorked + YearsAtCompany + YearsSinceLastPromotion + StockOptionLevel +
  JobSatisfaction + EnvironmentSatisfaction + WorkLifeBalance + JobInvolvement +
  BusinessTravel + MaritalStatus

logit_model <- glm(model_formula, data = train, family = binomial)
null_model  <- glm(attrition_bin ~ 1, data = train, family = binomial)

summary(logit_model)

# 6.3 Overall test of H3: likelihood-ratio test against the intercept-only model
anova(null_model, logit_model, test = "Chisq")

# Goodness of fit: McFadden's pseudo R-squared
mcfadden_r2 <- 1 - as.numeric(logLik(logit_model) / logLik(null_model))
cat("McFadden pseudo R2:", round(mcfadden_r2, 3), "\n")

# 6.4 Odds ratios with 95% confidence intervals
odds_ratios <- data.frame(
  term       = names(coef(logit_model)),
  odds_ratio = exp(coef(logit_model)),
  ci_lower   = exp(suppressMessages(confint(logit_model)))[, 1],
  ci_upper   = exp(suppressMessages(confint(logit_model)))[, 2],
  p_value    = summary(logit_model)$coefficients[, 4],
  row.names  = NULL
) %>%
  mutate(across(c(odds_ratio, ci_lower, ci_upper), ~ round(.x, 3)),
         p_value = signif(p_value, 3),
         significant = p_value < 0.05)
odds_ratios
write.csv(odds_ratios, "outputs/odds_ratios.csv", row.names = FALSE)

# 6.5 Assumption checks
# (a) Multicollinearity: GVIF^(1/(2*Df)) < sqrt(5) ~ 2.24 is acceptable
vif(logit_model)

# (b) Linearity of continuous predictors with the logit: Box-Tidwell approach.
#     Add x * log(x) terms; a significant term suggests non-linearity.
#     (+1 is added where a variable can be 0, because log(0) is undefined.)
bt_data <- train %>%
  mutate(age_bt    = Age * log(Age),
         income_bt = log_income * log(log_income),
         dist_bt   = DistanceFromHome * log(DistanceFromHome),
         yac_bt    = (YearsAtCompany + 1) * log(YearsAtCompany + 1))
bt_model <- glm(update(model_formula, . ~ . + age_bt + income_bt + dist_bt + yac_bt),
                data = bt_data, family = binomial)
summary(bt_model)$coefficients[c("age_bt", "income_bt", "dist_bt", "yac_bt"), ]

# (c) Influential observations: Cook's distance
cooks_d <- cooks.distance(logit_model)
cat("Observations with Cook's D > 4/n:", sum(cooks_d > 4 / nrow(train)),
    "| max Cook's D:", round(max(cooks_d), 3), "\n")

# 6.6 Choose a classification threshold on the TRAINING set (Youden's J)
train_prob <- predict(logit_model, type = "response")
roc_train  <- roc(train$attrition_bin, train_prob, levels = c(0, 1), direction = "<")
best_threshold <- coords(roc_train, x = "best", best.method = "youden",
                         ret = "threshold", transpose = FALSE)$threshold[1]
cat("Tuned threshold (Youden, training set):", round(best_threshold, 3), "\n")

# 6.7 Evaluate on the TEST set
test$prob <- predict(logit_model, newdata = test, type = "response")

classification_metrics <- function(actual, prob, threshold) {
  predicted <- as.integer(prob >= threshold)
  cm <- table(Predicted = factor(predicted, levels = c(0, 1)),
              Actual    = factor(actual,    levels = c(0, 1)))
  tp <- cm["1", "1"]; tn <- cm["0", "0"]; fp <- cm["1", "0"]; fn <- cm["0", "1"]
  precision <- if (tp + fp == 0) NA else tp / (tp + fp)
  recall    <- tp / (tp + fn)
  list(confusion_matrix = cm,
       metrics = data.frame(threshold   = round(threshold, 3),
                            accuracy    = (tp + tn) / sum(cm),
                            precision   = precision,
                            recall      = recall,
                            specificity = tn / (tn + fp),
                            f1          = 2 * precision * recall / (precision + recall)))
}

eval_default <- classification_metrics(test$attrition_bin, test$prob, 0.5)
eval_tuned   <- classification_metrics(test$attrition_bin, test$prob, best_threshold)

eval_default$confusion_matrix
eval_tuned$confusion_matrix

performance <- bind_rows(eval_default$metrics, eval_tuned$metrics) %>%
  mutate(across(-threshold, ~ round(.x, 3)))
performance
write.csv(performance, "outputs/model_performance.csv", row.names = FALSE)

capture.output(
  cat("Threshold 0.5\n"), print(eval_default$confusion_matrix),
  cat("\nTuned threshold", round(best_threshold, 3), "\n"), print(eval_tuned$confusion_matrix),
  file = "outputs/confusion_matrices.txt"
)

# 6.8 ROC curve and AUC on the test set
roc_test <- roc(test$attrition_bin, test$prob, levels = c(0, 1), direction = "<")
auc(roc_test)
ci.auc(roc_test)

fig7 <- ggroc(roc_test, colour = "firebrick", linewidth = 1) +
  geom_abline(slope = 1, intercept = 1, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 0.3, y = 0.15,
           label = paste0("AUC = ", round(as.numeric(auc(roc_test)), 3))) +
  labs(title = "Figure 7: ROC curve on the test set", x = "Specificity", y = "Sensitivity")
save_plot(fig7, "fig7_roc_curve.png", width = 6, height = 6)


# ---- 7. Session information (for reproducibility) ---------------------------
sessionInfo()
