# ============================================================
# Project : Employee Analytics Using R
# Phase   : Data Understanding
# Script  : 01_data_understanding.R
# Author  : Shrestha Sarkar
# ============================================================

employee <- read.csv("data/employee-data.csv")
View(employee)
# Display the first 6 rows
head(employee)
# Display the last 6 rows
tail(employee)
# Dataset dimensions
dim(employee)

# Initial Observations
# --------------------
# Dataset contains 1000 employees and 9 variables.
# emp_no is a unique employee identifier.
# birth_date and latest_start_date are stored as text and
# will need to be converted to Date format.
# gender and title are categorical variables.
# salary is a numerical variable.
# end_of_contract_date may use 01/01/9999 to indicate active employees.

# Display the structure of the dataset
str(employee)
summary(employee)

# Summary Observations
# --------------------
# The dataset contains one important numeric variable: salary.
# Average salary is 53,271.
# Salary ranges from 40,000 to 106,905.
# Mean salary is greater than the median, indicating a possible
# right-skewed salary distribution.
# Character variables will be converted to appropriate data types
# during the data cleaning phase.

#Column names
names(employee)

#No of row
nrow(employee)

#No of column
ncol(employee)

# Missing values
colSums(is.na(employee))

# Duplicate rows
sum(duplicated(employee))


# ======================================================
# Data Quality Assessment
# ======================================================

# Observations:
# 1. Dataset contains 1000 employee records.
# 2. Dataset contains 9 variables.
# 3. No missing values were found.
# 4. No duplicate records were found.
# 5. Column names are clear and meaningful.
# 6. Date variables are currently stored as character and
#    will be converted during data cleaning.
