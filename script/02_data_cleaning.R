# ============================================================
# Project : Employee Analytics Using R
# Phase   : Data Cleaning
# Script  : 02_data_cleaning.R
# Author  : Shrestha Sarkar
# Purpose : Clean and transform employee dataset
# ============================================================

# Import dataset
employee <- read.csv("data/employee-data.csv")

# Check data structure
str(employee)

# Convert birth_date to Date
employee$birth_date <- as.Date(
  employee$birth_date,
  format = "%d/%m/%Y"
)

# Convert latest_start_date to Date
employee$latest_start_date <- as.Date(
  employee$latest_start_date,
  format = "%d/%m/%Y"
)

# Convert end_of_contract_date to Date
employee$end_of_contract_date <- as.Date(
  employee$end_of_contract_date,
  format = "%d/%m/%Y"
)

str(employee)

unique(employee$end_of_contract_date)

table(employee$end_of_contract_date)

employee$employment_status <- ifelse(
  employee$end_of_contract_date == as.Date("9999-01-01"),
  "Active",
  "Former"
)

table(employee$employment_status)

# Convert gender to factor
employee$gender <- as.factor(employee$gender)

# Check structure
str(employee)

# Display factor levels
levels(employee$gender)

# Count each category
table(employee$gender)

# Convert title to factor
employee$title <- as.factor(employee$title)

levels(employee$title)

table(employee$title)

# Convert employment status to factor
employee$employment_status <- as.factor(employee$employment_status)

str(employee)

levels(employee$employment_status)

table(employee$employment_status)

# Save cleaned dataset
write.csv(
  employee,
  "data/employee_cleaned.csv",
  row.names = FALSE
)