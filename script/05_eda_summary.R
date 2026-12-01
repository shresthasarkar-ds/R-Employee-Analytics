# ============================================================
# Project : Employee Analytics Using R
# Phase   : Exploratory Data Analysis Summary
# Script  : 05_eda_summary.R
# Author  : Shrestha Sarkar
# Purpose : Consolidate and export EDA findings
# ============================================================

# 1. LOAD DATA AND PACKAGES

library(ggplot2)

# Import cleaned employee dataset

employee <- read.csv(
  "data/employee_cleaned.csv",
  stringsAsFactors = FALSE
)

# Convert date columns

employee$birth_date <- as.Date(employee$birth_date)
employee$latest_start_date <- as.Date(employee$latest_start_date)
employee$end_of_contract_date <- as.Date(employee$end_of_contract_date)

# Convert categorical variables into factors

employee$gender <- as.factor(employee$gender)
employee$title <- as.factor(employee$title)
employee$employment_status <- as.factor(employee$employment_status)

# Verify dataset

str(employee)

dim(employee)

# 2. DATASET OVERVIEW

total_employees <- nrow(employee)

total_variables <- ncol(employee)

total_missing_values <- sum(is.na(employee))

total_duplicates <- sum(duplicated(employee))

dataset_overview <- data.frame(
  Metric = c(
    "Total Employees",
    "Total Variables",
    "Missing Values",
    "Duplicate Records"
  ),
  Value = c(
    total_employees,
    total_variables,
    total_missing_values,
    total_duplicates
  )
)

dataset_overview

write.csv(
  dataset_overview,
  "output/eda_dataset_overview.csv",
  row.names = FALSE
)

# 3. EMPLOYEE DISTRIBUTION SUMMARY

# Gender distribution

gender_summary <- as.data.frame(
  table(employee$gender)
)

colnames(gender_summary) <- c(
  "Gender",
  "Employee_Count"
)

gender_summary$Percentage <- round(
  gender_summary$Employee_Count /
    sum(gender_summary$Employee_Count) * 100,
  2
)

gender_summary


# Job title distribution

title_summary <- as.data.frame(
  table(employee$title)
)

colnames(title_summary) <- c(
  "Job_Title",
  "Employee_Count"
)

title_summary$Percentage <- round(
  title_summary$Employee_Count /
    sum(title_summary$Employee_Count) * 100,
  2
)

title_summary


# Employment status distribution

status_summary <- as.data.frame(
  table(employee$employment_status)
)

colnames(status_summary) <- c(
  "Employment_Status",
  "Employee_Count"
)

status_summary$Percentage <- round(
  status_summary$Employee_Count /
    sum(status_summary$Employee_Count) * 100,
  2
)

status_summary

write.csv(gender_summary,
          "output/eda_gender_summary.csv",
          row.names = FALSE)

write.csv(title_summary,
          "output/eda_job_title_summary.csv",
          row.names = FALSE)

write.csv(status_summary,
          "output/eda_employment_status_summary.csv",
          row.names = FALSE)

# 4. SALARY ANALYSIS

salary_summary <- data.frame(
  Statistic = c(
    "Minimum",
    "First Quartile",
    "Median",
    "Mean",
    "Third Quartile",
    "Maximum",
    "Standard Deviation"
  ),
  
  Value = c(
    min(employee$salary, na.rm = TRUE),
    quantile(employee$salary, 0.25, na.rm = TRUE),
    median(employee$salary, na.rm = TRUE),
    mean(employee$salary, na.rm = TRUE),
    quantile(employee$salary, 0.75, na.rm = TRUE),
    max(employee$salary, na.rm = TRUE),
    sd(employee$salary, na.rm = TRUE)
  )
)

salary_summary$Value <- round(salary_summary$Value, 2)

salary_summary

# Salary by gender

salary_gender_summary <- aggregate(
  salary ~ gender,
  data = employee,
  FUN = function(x) {
    c(
      Count = length(x),
      Mean = mean(x),
      Median = median(x),
      SD = sd(x)
    )
  }
)

salary_gender_summary

# Salary by job title

salary_title_summary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = function(x) {
    c(
      Count = length(x),
      Mean = mean(x),
      Median = median(x),
      SD = sd(x)
    )
  }
)

salary_title_summary

# Salary by employment status

salary_status_summary <- aggregate(
  salary ~ employment_status,
  data = employee,
  FUN = function(x) {
    c(
      Count = length(x),
      Mean = mean(x),
      Median = median(x),
      SD = sd(x)
    )
  }
)

salary_status_summary

# Salary outlier summary

Q1 <- quantile(employee$salary, 0.25)

Q3 <- quantile(employee$salary, 0.75)

IQR_value <- IQR(employee$salary)

lower_limit <- Q1 - 1.5 * IQR_value

upper_limit <- Q3 + 1.5 * IQR_value

salary_outliers <- subset(
  employee,
  salary < lower_limit | salary > upper_limit
)

salary_outlier_summary <- data.frame(
  Metric = c(
    "Lower Limit",
    "Upper Limit",
    "Number of Outliers"
  ),
  Value = c(
    as.numeric(lower_limit),
    as.numeric(upper_limit),
    nrow(salary_outliers)
  )
)

salary_outlier_summary

write.csv(
  salary_summary,
  "output/eda_overall_salary_summary.csv",
  row.names = FALSE
)

write.csv(
  salary_outlier_summary,
  "output/eda_salary_outlier_summary.csv",
  row.names = FALSE
)

# 5. CATEGORICAL RELATIONSHIP SUMMARY

# Gender vs Job Title

gender_title_summary <- table(
  employee$gender,
  employee$title
)

gender_title_summary


# Employment Status vs Gender

status_gender_summary <- table(
  employee$employment_status,
  employee$gender
)

status_gender_summary

write.csv(
  as.data.frame(gender_title_summary),
  "output/eda_gender_job_title_summary.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame(status_gender_summary),
  "output/eda_status_gender_summary.csv",
  row.names = FALSE
)

# 6. AGE AND SERVICE ANALYSIS

birth_year <- as.integer(
  format(employee$birth_date, "%Y")
)

joining_year <- as.integer(
  format(employee$latest_start_date, "%Y")
)

birthday_pending <- format(
  employee$latest_start_date, "%m-%d"
) < format(
  employee$birth_date, "%m-%d"
)

employee$age_at_joining <- joining_year -
  birth_year - as.integer(birthday_pending)

age_summary <- data.frame(
  Statistic = c(
    "Minimum Age",
    "Maximum Age",
    "Mean Age",
    "Median Age",
    "Standard Deviation"
  ),
  Value = c(
    min(employee$age_at_joining, na.rm = TRUE),
    max(employee$age_at_joining, na.rm = TRUE),
    mean(employee$age_at_joining, na.rm = TRUE),
    median(employee$age_at_joining, na.rm = TRUE),
    sd(employee$age_at_joining, na.rm = TRUE)
  )
)

age_summary$Value <- round(age_summary$Value, 2)

age_summary

write.csv(
  age_summary,
  "output/eda_age_summary.csv",
  row.names = FALSE
)

# 7. CORRELATION ANALYSIS

# Select numerical variables

correlation_data <- employee[, c(
  "salary",
  "age_at_joining"
)]

# Pearson correlation matrix

correlation_matrix <- cor(
  correlation_data,
  use = "complete.obs",
  method = "pearson"
)

round(correlation_matrix, 4)

write.csv(
  correlation_matrix,
  "output/eda_correlation_matrix.csv"
)

# 8. EDA SUMMARY REPORT

eda_conclusion <- paste0(
  "EMPLOYEE ANALYTICS USING R\n",
  "EXPLORATORY DATA ANALYSIS SUMMARY\n\n",
  
  "Total Employees: ", total_employees, "\n",
  "Total Variables: ", total_variables, "\n",
  "Missing Values: ", total_missing_values, "\n",
  "Duplicate Records: ", total_duplicates, "\n\n",
  
  "Gender Distribution:\n",
  paste(capture.output(gender_summary), collapse = "\n"),
  "\n\nJob Title Distribution:\n",
  paste(capture.output(title_summary), collapse = "\n"),
  "\n\nEmployment Status Distribution:\n",
  paste(capture.output(status_summary), collapse = "\n"),
  "\n\nSalary Summary:\n",
  paste(capture.output(salary_summary), collapse = "\n"),
  "\n\nAge Summary:\n",
  paste(capture.output(age_summary), collapse = "\n")
)

writeLines(
  eda_conclusion,
  "output/eda_summary_report.txt"
)

# ============================================================
# 9. FINAL EDA FINDINGS
# ============================================================

eda_findings <- c(
  
  "EMPLOYEE ANALYTICS USING R",
  "EXPLORATORY DATA ANALYSIS FINDINGS",
  "====================================",
  
  "",
  
  "1. DATASET OVERVIEW",
  paste("Total Employees:", total_employees),
  paste("Total Variables:", total_variables),
  paste("Missing Values:", total_missing_values),
  paste("Duplicate Records:", total_duplicates),
  
  "",
  
  "2. EMPLOYEE DEMOGRAPHICS",
  "Female employees represent 39% of the dataset.",
  "Male employees represent 61% of the dataset.",
  "Engineers form the largest job-title group.",
  "Active employees represent 80.2% of the dataset.",
  
  "",
  
  "3. SALARY ANALYSIS",
  paste("Average Salary:", round(mean(employee$salary), 2)),
  paste("Median Salary:", median(employee$salary)),
  paste("Maximum Salary:", max(employee$salary)),
  paste("Salary Outliers:", nrow(salary_outliers)),
  
  "",
  
  "4. AGE ANALYSIS",
  paste("Average Age at Joining:",
        round(mean(employee$age_at_joining), 2)),
  paste("Minimum Age:",
        min(employee$age_at_joining)),
  paste("Maximum Age:",
        max(employee$age_at_joining)),
  
  "",
  
  "5. CORRELATION ANALYSIS",
  paste("Age and Salary Correlation:",
        round(correlation_matrix["salary",
                                 "age_at_joining"], 4)),
  
  "",
  
  "6. OVERALL FINDINGS",
  "Salary varies across job-title categories.",
  "Female and male employees have different observed salary averages.",
  "Active and former employees have relatively similar salary averages.",
  "Age at joining has a very weak correlation with salary."
)

writeLines(
  eda_findings,
  "output/eda_summary_report.txt"
)