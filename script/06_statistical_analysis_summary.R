# ============================================================
# Project : Employee Analytics Using R
# Phase   : Statistical Analysis Summary
# Script  : 06_statistical_analysis_summary.R
# Author  : Shrestha Sarkar
# Purpose : Consolidate results of statistical tests
# ============================================================

# Statistical significance level

alpha <- 0.05

# Create master statistical results table

statistical_summary <- data.frame(
  
  Test_No = 1:6,
  
  Statistical_Test = c(
    "Independent Samples t-test",
    "Independent Samples t-test",
    "Welch One-way ANOVA",
    "Correlation Analysis",
    "Chi-square Test",
    "Chi-square Test"
  ),
  
  Variables = c(
    "Gender vs Salary",
    "Employment Status vs Salary",
    "Salary vs Job Title",
    "Age at Joining vs Salary",
    "Gender vs Job Title",
    "Employment Status vs Gender"
  ),
  
  Test_Statistic = c(
    1.2872,
    -0.71188,
    19.831,
    0.01155606,
    3.2096,
    1.1954
  ),
  
  P_Value = c(
    0.1984,
    0.4771,
    2.2e-16,
    0.7151189,
    0.6677,
    0.2742
  ),
  
  Decision = c(
    "Fail to reject H0",
    "Fail to reject H0",
    "Reject H0",
    "Fail to reject H0",
    "Fail to reject H0",
    "Fail to reject H0"
  ),
  
  stringsAsFactors = FALSE
)

statistical_summary

# Add business interpretations

statistical_summary$Business_Finding <- c(
  
  "No statistically significant salary difference between female and male employees.",
  
  "No statistically significant salary difference between active and former employees.",
  
  "Average salary differs significantly across job-title categories.",
  
  "No statistically significant correlation between age at joining and salary.",
  
  "No statistically significant association between gender and job title.",
  
  "No statistically significant association between gender and employment status."
  
)

statistical_summary

write.csv(
  statistical_summary,
  "output/master_statistical_analysis_summary.csv",
  row.names = FALSE
)