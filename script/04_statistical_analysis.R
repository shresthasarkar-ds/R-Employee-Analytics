# ============================================================
# Project : Employee Analytics Using R
# Phase   : Statistical Analysis
# Script  : 04_statistical_analysis.R
# Author  : Shrestha Sarkar
# Purpose : Perform statistical tests and hypothesis testing
# ============================================================

# Load required packages

library(ggplot2)

# Import cleaned employee dataset

employee <- read.csv("data/employee_cleaned.csv")

# Display first six observations

head(employee)

# Convert date columns

employee$birth_date <- as.Date(employee$birth_date)

employee$latest_start_date <- as.Date(employee$latest_start_date)

employee$end_of_contract_date <- as.Date(employee$end_of_contract_date)

# Convert categorical variables into factors

employee$gender <- as.factor(employee$gender)

employee$title <- as.factor(employee$title)

employee$employment_status <- as.factor(employee$employment_status)

# Check dataset structure

str(employee)

# Check summary statistics

summary(employee)

# Check dimensions

dim(employee)

# Check missing values

colSums(is.na(employee))

# Check duplicate observations

sum(duplicated(employee))

# Check whether age and years of service exist

names(employee)

# ============================================================
# Statistical Test 1
# Independent Samples t-test
# Business Question: Gender Vs. Salary
# ============================================================

# Calculate descriptive statistics

# Average salary by gender
salary_gender <- aggregate(
  salary ~ gender,
  data = employee,
  FUN = mean
)

salary_gender

# Calculate the median salary by gender
median_gender <- aggregate(
  salary ~ gender,
  data = employee,
  FUN = median
)

median_gender

# Calculate the number of employees in each group
table(employee$gender)

# Visualize salary differences

library(ggplot2)

gender_salary_boxplot <- ggplot(
  employee,
  aes(x = gender, y = salary, fill = gender)
) +
  geom_boxplot(
    outlier.color = "red",
    outlier.size = 2
  ) +
  labs(
    title = "Salary Distribution by Gender",
    subtitle = "Comparison of Male and Female Employees",
    x = "Gender",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

gender_salary_boxplot

# Perform the Independent Samples t-test

gender_t_test <- t.test(
  salary ~ gender,
  data = employee
)

gender_t_test

# Save Gender vs Salary boxplot

ggsave(
  "plots/gender_vs_salary_t_test.png",
  plot = gender_salary_boxplot,
  width = 8,
  height = 6,
  dpi = 300
)

# Export descriptive statistics

# Export average salary by gender

write.csv(
  salary_gender,
  "output/average_salary_by_gender.csv",
  row.names = FALSE
)

# Gender-wise employee count

gender_count <- as.data.frame(
  table(employee$gender)
)

colnames(gender_count) <- c(
  "Gender",
  "Employee_Count"
)

write.csv(
  gender_count,
  "output/employee_count_by_gender.csv",
  row.names = FALSE
)

# Extract Independent Samples t-test results

gender_test_results <- data.frame(
  Test_Name = "Independent Samples t-test",
  Comparison = "Gender vs Salary",
  Test_Method = gender_t_test$method,
  T_Statistic = unname(gender_t_test$statistic),
  Degrees_of_Freedom = unname(gender_t_test$parameter),
  P_Value = gender_t_test$p.value,
  Confidence_Level = 0.95,
  CI_Lower = gender_t_test$conf.int[1],
  CI_Upper = gender_t_test$conf.int[2],
  Female_Mean = gender_t_test$estimate[1],
  Male_Mean = gender_t_test$estimate[2],
  Decision = ifelse(
    gender_t_test$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

gender_test_results

# Export the statistical test results: t-test results

write.csv(
  gender_test_results,
  "output/gender_vs_salary_t_test_results.csv",
  row.names = FALSE
)

# Business interpretation

gender_conclusion <- paste0(
  "Independent Samples t-test: Gender vs Salary\n\n",
  "Female average salary: ",
  round(gender_t_test$estimate[1], 2),
  "\nMale average salary: ",
  round(gender_t_test$estimate[2], 2),
  "\nt-statistic: ",
  round(gender_t_test$statistic, 4),
  "\nDegrees of freedom: ",
  round(gender_t_test$parameter, 2),
  "\np-value: ",
  round(gender_t_test$p.value, 4),
  "\n\nConclusion: ",
  ifelse(
    gender_t_test$p.value < 0.05,
    "There is a statistically significant difference in average salaries between male and female employees.",
    "There is insufficient statistical evidence of a significant difference in average salaries between male and female employees."
  )
)

writeLines(
  gender_conclusion,
  "output/gender_vs_salary_t_test_interpretation.txt"
)
# ============================================================
# Statistical Test 2
# Independent Samples t-test
# Business Question: Employment Status Vs. Salary
# ============================================================
# Calculate descriptive statistics

# Average salary by employment status

salary_status <- aggregate(
  salary ~ employment_status,
  data = employee,
  FUN = mean
)

colnames(salary_status) <- c(
  "Employment_Status",
  "Average_Salary"
)

salary_status$Average_Salary <- round(
  salary_status$Average_Salary,
  2
)

salary_status

# Median salary by employment status

median_status <- aggregate(
  salary ~ employment_status,
  data = employee,
  FUN = median
)

colnames(median_status) <- c(
  "Employment_Status",
  "Median_Salary"
)

median_status

# Employee count by employment status

table(employee$employment_status)

# Create a boxplot

library(ggplot2)

status_salary_boxplot <- ggplot(
  employee,
  aes(
    x = employment_status,
    y = salary,
    fill = employment_status
  )
) +
  geom_boxplot(
    outlier.color = "red",
    outlier.size = 2
  ) +
  scale_fill_manual(
    values = c(
      "Active" = "#2E8B57",
      "Former" = "#CD5C5C"
    )
  ) +
  labs(
    title = "Salary Distribution by Employment Status",
    subtitle = "Comparison of Active and Former Employees",
    x = "Employment Status",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

status_salary_boxplot

# Save the visualization
ggsave(
  "plots/employment_status_vs_salary_t_test.png",
  plot = status_salary_boxplot,
  width = 8,
  height = 6,
  dpi = 300
)

# Perform the Independent Samples t-test

status_t_test <- t.test(
  salary ~ employment_status,
  data = employee
)

status_t_test

# Extract statistical results

status_test_results <- data.frame(
  Test_Name = "Independent Samples t-test",
  Comparison = "Employment Status vs Salary",
  Test_Method = status_t_test$method,
  T_Statistic = unname(status_t_test$statistic),
  Degrees_of_Freedom = unname(status_t_test$parameter),
  P_Value = status_t_test$p.value,
  Confidence_Level = 0.95,
  CI_Lower = status_t_test$conf.int[1],
  CI_Upper = status_t_test$conf.int[2],
  Active_Mean = status_t_test$estimate[1],
  Former_Mean = status_t_test$estimate[2],
  Decision = ifelse(
    status_t_test$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

status_test_results

# Export the results
# Export average salary

write.csv(
  salary_status,
  "output/average_salary_by_employment_status.csv",
  row.names = FALSE
)

# Export median salary

write.csv(
  median_status,
  "output/median_salary_by_employment_status.csv",
  row.names = FALSE
)

# Export statistical test results

write.csv(
  status_test_results,
  "output/employment_status_vs_salary_t_test_results.csv",
  row.names = FALSE
)

# Export employee count

status_count <- as.data.frame(
  table(employee$employment_status)
)

# Export business interpretation

status_conclusion <- paste0(
  "Independent Samples t-test: Employment Status vs Salary\n\n",
  "Active employee mean salary: ",
  round(status_t_test$estimate[1], 2),
  "\nFormer employee mean salary: ",
  round(status_t_test$estimate[2], 2),
  "\nt-statistic: ",
  round(status_t_test$statistic, 4),
  "\nDegrees of freedom: ",
  round(status_t_test$parameter, 2),
  "\np-value: ",
  round(status_t_test$p.value, 4),
  "\n\nConclusion: ",
  ifelse(
    status_t_test$p.value < 0.05,
    "There is a statistically significant difference in average salaries between Active and Former employees.",
    "There is insufficient statistical evidence of a significant difference in average salaries between Active and Former employees."
  )
)

writeLines(
  status_conclusion,
  "output/employment_status_vs_salary_t_test_interpretation.txt"
)


# ============================================================
# Statistical Test 3
# One-way ANOVA
# Business Question: Salary Vs. Job Title
# ============================================================

# Calculate descriptive statistics

# Average salary by job title

salary_title <- aggregate(
  salary ~ title,
  data = employee,
  FUN = mean
)

colnames(salary_title) <- c(
  "Job_Title",
  "Average_Salary"
)

salary_title$Average_Salary <- round(
  salary_title$Average_Salary,
  2
)

salary_title

# Median salary by job title

median_title <- aggregate(
  salary ~ title,
  data = employee,
  FUN = median
)

colnames(median_title) <- c(
  "Job_Title",
  "Median_Salary"
)

median_title

# Calculate the number of employees in each group

table(employee$title)

# Calculate standard deviation by job title

sd_title <- aggregate(
  salary ~ title,
  data = employee,
  FUN = sd
)

colnames(sd_title) <- c(
  "Job_Title",
  "Salary_SD"
)

sd_title

# Visualize salary distribution by job title

library(ggplot2)

title_salary_boxplot <- ggplot(
  employee,
  aes(
    x = title,
    y = salary,
    fill = title
  )
) +
  geom_boxplot(
    outlier.color = "red",
    outlier.size = 2
  ) +
  coord_flip() +
  labs(
    title = "Salary Distribution Across Job Titles",
    subtitle = "Comparison of Salary Variation Across Six Job Categories",
    x = "Job Title",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

title_salary_boxplot

# Perform One-way ANOVA
# One-way ANOVA: Salary vs Job Title

salary_anova <- aov(
  salary ~ title,
  data = employee
)

summary(salary_anova)

# Extract the residuals

anova_residuals <- residuals(salary_anova)

# Create a Q-Q plot

qqnorm(
  anova_residuals,
  main = "Normal Q-Q Plot of ANOVA Residuals",
  xlab = "Theoretical Quantiles",
  ylab = "Sample Quantiles",
  pch = 19,
  col = "#4682B4"
)

qqline(
  anova_residuals,
  col = "#CD5C5C",
  lwd = 2
)


# perform a Shapiro-Wilk test

shapiro.test(anova_residuals)

# Homogeneity of variance
# use Levene's test

install.packages("car")
library(car)

leveneTest(
  salary ~ title,
  data = employee
)

# Welch's ANOVA

oneway.test(
  salary ~ title,
  data = employee,
  var.equal = FALSE
)

# Post-hoc test: Games-Howell

install.packages("rstatix")
library(rstatix)
games_howell_results <- games_howell_test(
  employee,
  salary ~ title
)

games_howell_results
# Save the visualization

ggsave(
  "plots/salary_by_job_title_anova.png",
  plot = title_salary_boxplot,
  width = 9,
  height = 6,
  dpi = 300
)

png(
  "plots/anova_residuals_qq_plot.png",
  width = 2400,
  height = 1800,
  res = 300
)


# Export descriptive statistics

write.csv(
  salary_title,
  "output/average_salary_by_job_title_anova.csv",
  row.names = FALSE
)

write.csv(
  median_title,
  "output/median_salary_by_job_title_anova.csv",
  row.names = FALSE
)

write.csv(
  sd_title,
  "output/salary_sd_by_job_title_anova.csv",
  row.names = FALSE
)

# Export statistical test results

salary_welch_anova <- oneway.test(
  salary ~ title,
  data = employee,
  var.equal = FALSE
)

welch_anova_results <- data.frame(
  Test_Name = "Welch One-way ANOVA",
  Comparison = "Salary vs Job Title",
  F_Statistic = unname(salary_welch_anova$statistic),
  Numerator_DF = unname(salary_welch_anova$parameter[1]),
  Denominator_DF = unname(salary_welch_anova$parameter[2]),
  P_Value = salary_welch_anova$p.value,
  Decision = ifelse(
    salary_welch_anova$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

welch_anova_results

write.csv(
  welch_anova_results,
  "output/welch_anova_salary_by_job_title.csv",
  row.names = FALSE
)

write.csv(
  games_howell_results,
  "output/games_howell_salary_by_job_title.csv",
  row.names = FALSE
)

# Export Normality test – Shapiro-Wilk

shapiro_result <- shapiro.test(anova_residuals)

shapiro_results <- data.frame(
  Test_Name = "Shapiro-Wilk Normality Test",
  Variable = "ANOVA Residuals",
  W_Statistic = unname(shapiro_result$statistic),
  P_Value = shapiro_result$p.value,
  Decision = ifelse(
    shapiro_result$p.value < 0.05,
    "Reject H0 - Residuals are not normally distributed",
    "Fail to reject H0 - No significant evidence against normality"
  )
)

shapiro_results

write.csv(
  shapiro_results,
  "output/shapiro_wilk_normality_test.csv",
  row.names = FALSE
)

# Export Homogeneity of variance – Levene's test

levene_result <- leveneTest(
  salary ~ title,
  data = employee
)

levene_results <- data.frame(
  Test_Name = "Levene's Test",
  Variable = "Salary by Job Title",
  F_Statistic = levene_result[1, "F value"],
  Degrees_of_Freedom = levene_result[1, "Df"],
  P_Value = levene_result[1, "Pr(>F)"],
  Decision = ifelse(
    levene_result[1, "Pr(>F)"] < 0.05,
    "Reject H0 - Equal variance assumption is violated",
    "Fail to reject H0 - No significant evidence of unequal variances"
  )
)

levene_results

write.csv(
  levene_results,
  "output/levene_homogeneity_test.csv",
  row.names = FALSE
)

# Export the assumption-test interpretation

assumption_conclusion <- paste0(
  "ANOVA Assumption Tests: Salary vs Job Title\n\n",
  
  "1. Shapiro-Wilk Normality Test\n",
  "W Statistic: ",
  round(shapiro_result$statistic, 5),
  "\nP-value: ",
  format.pval(shapiro_result$p.value, digits = 5),
  "\nConclusion: Residuals deviate significantly from normality.\n\n",
  
  "2. Levene's Test for Homogeneity of Variance\n",
  "F Statistic: ",
  round(levene_results$F_Statistic, 4),
  "\nP-value: ",
  format.pval(levene_results$P_Value, digits = 5),
  "\nConclusion: Equal variance assumption is violated.\n\n",
  
  "Overall: Welch's ANOVA is preferred because it does not assume equal population variances."
)

writeLines(
  assumption_conclusion,
  "output/anova_assumption_test_interpretation.txt"
)

# Create a summary of significant comparisons

significant_comparisons <- subset(
  games_howell_results,
  p.adj < 0.05
)

significant_comparisons

# Business conclusion

games_howell_conclusion <- paste0(
  "Games-Howell Post-hoc Test: Salary vs Job Title\n\n",
  "Total pairwise comparisons: ",
  nrow(games_howell_results),
  "\nSignificant comparisons: ",
  nrow(significant_comparisons),
  "\nNon-significant comparisons: ",
  nrow(games_howell_results) - nrow(significant_comparisons),
  "\n\nConclusion: Eight out of fifteen pairwise comparisons ",
  "show statistically significant salary differences at the 5% level."
)

writeLines(
  games_howell_conclusion,
  "output/games_howell_business_interpretation.txt"
)
# ============================================================
# Statistical Test 4
# Correlation Analysis
# Business Question: Age Vs. Salary
# ============================================================

# Calculate employee age at joining

class(employee$birth_date)

class(employee$latest_start_date)

# AGE CALCULATION

# Extract birth year and joining year

birth_year <- as.integer(
  format(employee$birth_date, "%Y")
)

joining_year <- as.integer(
  format(employee$latest_start_date, "%Y")
)

# Check whether birthday had occurred by joining date

birthday_pending <- format(
  employee$latest_start_date, "%m-%d"
) < format(
  employee$birth_date, "%m-%d"
)

# Calculate completed age at joining

employee$age_at_joining <- joining_year - birth_year -
  as.integer(birthday_pending)

# Display first six records

head(
  employee[, c(
    "birth_date",
    "latest_start_date",
    "age_at_joining",
    "salary"
  )]
)

summary(employee$age_at_joining)
sum(is.na(employee$age_at_joining))

sum(
  employee$age_at_joining < 18 |
    employee$age_at_joining > 100,
  na.rm = TRUE
)

# Calculate descriptive statistics

age_summary <- data.frame(
  Statistic = c(
    "Mean",
    "Median",
    "Minimum",
    "Maximum",
    "Standard Deviation"
  ),
  Value = c(
    mean(employee$age_at_joining, na.rm = TRUE),
    median(employee$age_at_joining, na.rm = TRUE),
    min(employee$age_at_joining, na.rm = TRUE),
    max(employee$age_at_joining, na.rm = TRUE),
    sd(employee$age_at_joining, na.rm = TRUE)
  )
)

age_summary$Value <- round(age_summary$Value, 2)

age_summary

# Create a scatterplot

library(ggplot2)

age_salary_plot <- ggplot(
  employee,
  aes(
    x = age_at_joining,
    y = salary
  )
) +
  geom_point(
    color = "#4682B4",
    alpha = 0.6,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#CD5C5C"
  ) +
  labs(
    title = "Relationship Between Age at Joining and Salary",
    subtitle = "Employee Age vs Salary Analysis",
    x = "Age at Joining (Years)",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

age_salary_plot

# Save the visualization

ggsave(
  "plots/age_vs_salary_scatterplot.png",
  plot = age_salary_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# Pearson Correlation Test

pearson_age_salary <- cor.test(
  employee$age_at_joining,
  employee$salary,
  method = "pearson"
)

pearson_age_salary

# Spearman Correlation Test

spearman_age_salary <- cor.test(
  employee$age_at_joining,
  employee$salary,
  method = "spearman",
  exact = FALSE
)

spearman_age_salary

# Correlation comparison

age_salary_correlation <- data.frame(
  Method = c("Pearson", "Spearman"),
  Correlation = c(
    unname(pearson_age_salary$estimate),
    unname(spearman_age_salary$estimate)
  ),
  P_Value = c(
    pearson_age_salary$p.value,
    spearman_age_salary$p.value
  ),
  Decision = c(
    ifelse(
      pearson_age_salary$p.value < 0.05,
      "Reject H0",
      "Fail to reject H0"
    ),
    ifelse(
      spearman_age_salary$p.value < 0.05,
      "Reject H0",
      "Fail to reject H0"
    )
  )
)

age_salary_correlation

# Export age summary

write.csv(
  age_summary,
  "output/age_at_joining_summary.csv",
  row.names = FALSE
)

write.csv(
  age_salary_correlation,
  "output/age_salary_correlation_comparison.csv",
  row.names = FALSE
)

# Export detailed Pearson test results

pearson_results <- data.frame(
  Test_Name = "Pearson Correlation",
  Variables = "Age at Joining vs Salary",
  Correlation = unname(pearson_age_salary$estimate),
  T_Statistic = unname(pearson_age_salary$statistic),
  Degrees_of_Freedom = unname(pearson_age_salary$parameter),
  P_Value = pearson_age_salary$p.value,
  CI_Lower = pearson_age_salary$conf.int[1],
  CI_Upper = pearson_age_salary$conf.int[2],
  Decision = ifelse(
    pearson_age_salary$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

write.csv(
  pearson_results,
  "output/pearson_age_salary_results.csv",
  row.names = FALSE
)

# Export detailed Spearman test results

spearman_results <- data.frame(
  Test_Name = "Spearman Correlation",
  Variables = "Age at Joining vs Salary",
  Correlation = unname(spearman_age_salary$estimate),
  S_Statistic = unname(spearman_age_salary$statistic),
  P_Value = spearman_age_salary$p.value,
  Decision = ifelse(
    spearman_age_salary$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

write.csv(
  spearman_results,
  "output/spearman_age_salary_results.csv",
  row.names = FALSE
)

# Export business interpretation

age_salary_conclusion <- paste0(
  "Statistical Test 4: Age at Joining vs Salary\n\n",
  
  "Pearson Correlation: ",
  round(pearson_age_salary$estimate, 5),
  "\nPearson P-value: ",
  round(pearson_age_salary$p.value, 4),
  
  "\n\nSpearman Correlation: ",
  round(spearman_age_salary$estimate, 5),
  "\nSpearman P-value: ",
  round(spearman_age_salary$p.value, 4),
  
  "\n\nConclusion: Both correlation tests indicate ",
  "an extremely weak positive association. ",
  "There is insufficient statistical evidence of ",
  "a significant relationship between age at joining and salary."
)

writeLines(
  age_salary_conclusion,
  "output/age_salary_correlation_interpretation.txt"
)
# ============================================================
# Statistical Test 5
# Chi-square Test of Independence
# Business Question: Gender Vs. Job Title
# ============================================================
# Create contingency table

gender_title_table <- table(
  employee$gender,
  employee$title
)

gender_title_table

# Row-wise percentages

gender_title_row_pct <- prop.table(
  gender_title_table,
  margin = 1
) * 100

round(gender_title_row_pct, 2)

# Visualize gender distribution across job titles

library(ggplot2)

gender_title_plot <- ggplot(
  employee,
  aes(
    x = title,
    fill = gender
  )
) +
  geom_bar(
    position = "dodge"
  ) +
  labs(
    title = "Gender Distribution Across Job Titles",
    subtitle = "Comparison of Male and Female Employees",
    x = "Job Title",
    y = "Number of Employees",
    fill = "Gender",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

gender_title_plot

# Chi-square Test of Independence

gender_title_chisq <- chisq.test(
  gender_title_table
)

gender_title_chisq

# Expected frequencies

gender_title_chisq$expected

# Minimum expected frequency

min(gender_title_chisq$expected)

# Calculate Cramér's V

install.packages("effectsize")

library(effectsize)

gender_title_effect <- cramers_v(
  gender_title_table
)

gender_title_effect

# Save the visualization

ggsave(
  "plots/gender_vs_job_title_chisquare.png",
  plot = gender_title_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# Export the contingency table

gender_title_export <- as.data.frame(
  gender_title_table
)

colnames(gender_title_export) <- c(
  "Gender",
  "Job_Title",
  "Employee_Count"
)

write.csv(
  gender_title_export,
  "output/gender_job_title_contingency_table.csv",
  row.names = FALSE
)

gender_title_pct_export <- as.data.frame(
  round(gender_title_row_pct, 2)
)

colnames(gender_title_pct_export) <- c(
  "Gender",
  "Job_Title",
  "Percentage"
)

write.csv(
  gender_title_pct_export,
  "output/gender_job_title_row_percentages.csv",
  row.names = FALSE
)

# Calculate unadjusted Cramer's V

n <- sum(gender_title_table)

cramers_v_value <- sqrt(
  as.numeric(gender_title_chisq$statistic) /
    (n * min(dim(gender_title_table) - 1))
)

cramers_v_value

# Export expected frequencies

gender_title_expected <- as.data.frame(
  gender_title_chisq$expected
)

colnames(gender_title_expected) <- c(
  "Gender",
  "Job_Title",
  "Expected_Count"
)

write.csv(
  gender_title_expected,
  "output/gender_job_title_expected_frequencies.csv",
  row.names = FALSE
)

# Export Chi-square results

gender_title_chisq_results <- data.frame(
  Test_Name = "Pearson Chi-square Test",
  Variables = "Gender vs Job Title",
  Chi_Square = unname(gender_title_chisq$statistic),
  Degrees_of_Freedom = unname(gender_title_chisq$parameter),
  P_Value = gender_title_chisq$p.value,
  Minimum_Expected_Frequency = min(gender_title_chisq$expected),
  Decision = ifelse(
    gender_title_chisq$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

gender_title_chisq_results

write.csv(
  gender_title_chisq_results,
  "output/gender_job_title_chisquare_results.csv",
  row.names = FALSE
)

gender_title_effect_results <- data.frame(
  Measure = "Unadjusted Cramer's V",
  Value = cramers_v_value,
  Interpretation = "Very weak observed association"
)

write.csv(
  gender_title_effect_results,
  "output/gender_job_title_cramers_v.csv",
  row.names = FALSE
)

# Export business interpretation

gender_title_conclusion <- paste0(
  "Statistical Test 5: Gender vs Job Title\n\n",
  "Test: Pearson Chi-square Test of Independence\n",
  "Chi-square statistic: ",
  round(gender_title_chisq$statistic, 4),
  "\nDegrees of freedom: ",
  gender_title_chisq$parameter,
  "\nP-value: ",
  round(gender_title_chisq$p.value, 4),
  "\nUnadjusted Cramer's V: ",
  round(cramers_v_value, 4),
  "\nMinimum expected frequency: ",
  round(min(gender_title_chisq$expected), 2),
  "\n\nConclusion: There is insufficient statistical ",
  "evidence of an association between gender and job title."
)

writeLines(
  gender_title_conclusion,
  "output/gender_job_title_interpretation.txt"
)

# Save your grouped bar chart

ggsave(
  "plots/gender_vs_job_title_chisquare.png",
  plot = gender_title_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# ============================================================
# Statistical Test 6
# Chi-square Test of Independence
# Business Question: Employment Status Vs. Gender
# ============================================================
# Create contingency table

status_gender_table <- table(
  employee$employment_status,
  employee$gender
)

status_gender_table

# Calculate percentages
# Row-wise percentages

status_gender_row_pct <- prop.table(
  status_gender_table,
  margin = 1
) * 100

round(status_gender_row_pct, 2)

# Column-wise percentages

status_gender_col_pct <- prop.table(
  status_gender_table,
  margin = 2
) * 100

round(status_gender_col_pct, 2)

# Create a grouped bar chart

library(ggplot2)

status_gender_plot <- ggplot(
  employee,
  aes(
    x = gender,
    fill = employment_status
  )
) +
  geom_bar(
    position = "dodge"
  ) +
  scale_fill_manual(
    values = c(
      "Active" = "#2E8B57",
      "Former" = "#CD5C5C"
    )
  ) +
  labs(
    title = "Employment Status Distribution by Gender",
    subtitle = "Comparison of Active and Former Employees",
    x = "Gender",
    y = "Number of Employees",
    fill = "Employment Status",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

status_gender_plot

# Chi-square Test of Independence

status_gender_chisq <- chisq.test(
  status_gender_table
)

status_gender_chisq

# Expected frequencies

status_gender_chisq$expected

min(status_gender_chisq$expected)

sum(status_gender_chisq$expected < 5)

# Calculate Cramér's V

install.packages("effectsize")
library(effectsize)
status_gender_effect <- cramers_v(
  status_gender_table
)

status_gender_effect

# Save the visualization

ggsave(
  "plots/employment_status_vs_gender_chisquare.png",
  plot = status_gender_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# Export the contingency table

status_gender_export <- as.data.frame(
  status_gender_table
)

colnames(status_gender_export) <- c(
  "Employment_Status",
  "Gender",
  "Employee_Count"
)

write.csv(
  status_gender_export,
  "output/employment_status_gender_contingency_table.csv",
  row.names = FALSE
)

# Export row percentages

status_gender_row_export <- as.data.frame(
  round(status_gender_row_pct, 2)
)

colnames(status_gender_row_export) <- c(
  "Employment_Status",
  "Gender",
  "Percentage"
)

write.csv(
  status_gender_row_export,
  "output/employment_status_gender_row_percentages.csv",
  row.names = FALSE
)

# Export column percentages

status_gender_col_export <- as.data.frame(
  round(status_gender_col_pct, 2)
)

colnames(status_gender_col_export) <- c(
  "Employment_Status",
  "Gender",
  "Percentage"
)

write.csv(
  status_gender_col_export,
  "output/employment_status_gender_column_percentages.csv",
  row.names = FALSE
)

# Pearson Chi-square without Yates' correction

status_gender_chisq_uncorrected <- chisq.test(
  status_gender_table,
  correct = FALSE
)

# Calculate unadjusted Cramer's V

status_gender_v <- sqrt(
  as.numeric(status_gender_chisq_uncorrected$statistic) /
    (sum(status_gender_table) *
       min(dim(status_gender_table) - 1))
)

status_gender_v

# Export expected frequencies

status_gender_expected <- as.data.frame(
  status_gender_chisq$expected
)

colnames(status_gender_expected) <- c(
  "Employment_Status",
  "Gender",
  "Expected_Count"
)

write.csv(
  status_gender_expected,
  "output/employment_status_gender_expected_frequencies.csv",
  row.names = FALSE
)

# Export Chi-square test results

status_gender_chisq_results <- data.frame(
  Test_Name = "Pearson Chi-square Test with Yates Correction",
  Variables = "Employment Status vs Gender",
  Chi_Square = unname(status_gender_chisq$statistic),
  Degrees_of_Freedom = unname(status_gender_chisq$parameter),
  P_Value = status_gender_chisq$p.value,
  Minimum_Expected_Frequency = min(status_gender_chisq$expected),
  Decision = ifelse(
    status_gender_chisq$p.value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  )
)

status_gender_chisq_results

write.csv(
  status_gender_chisq_results,
  "output/employment_status_gender_chisquare_results.csv",
  row.names = FALSE
)

# Export Cramér's V

status_gender_effect_results <- data.frame(
  Measure = "Bias-adjusted Cramer's V",
  Value = 0.02,
  Interpretation = "Very weak observed association"
)

write.csv(
  status_gender_effect_results,
  "output/employment_status_gender_cramers_v.csv",
  row.names = FALSE
)

# Export business interpretation

status_gender_conclusion <- paste0(
  "Statistical Test 6: Employment Status vs Gender\n\n",
  "Test: Pearson Chi-square Test with Yates Correction\n",
  "Chi-square statistic: ",
  round(status_gender_chisq$statistic, 4),
  "\nDegrees of freedom: ",
  status_gender_chisq$parameter,
  "\nP-value: ",
  round(status_gender_chisq$p.value, 4),
  "\nMinimum expected frequency: ",
  round(min(status_gender_chisq$expected), 2),
  "\nBias-adjusted Cramer's V: 0.02",
  "\n\nConclusion: There is insufficient statistical ",
  "evidence of an association between gender and employment status."
)

writeLines(
  status_gender_conclusion,
  "output/employment_status_gender_interpretation.txt"
)

# Save the grouped bar chart

ggsave(
  "plots/employment_status_vs_gender_chisquare.png",
  plot = status_gender_plot,
  width = 9,
  height = 6,
  dpi = 300
)