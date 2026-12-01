# ============================================================
# Project : Employee Analytics Using R
# Phase   : Exploratory Data Analysis (EDA)
# Script  : 03_exploratory_data_analysis.R
# Author  : Shrestha Sarkar
# Purpose : Explore employee data and generate business insights
# ============================================================

# Import cleaned dataset
employee <- read.csv(
  "data/employee_cleaned.csv"
)

str(employee)

# ============================================================
# Restore Data Types
# ============================================================

# Convert date variables
employee$birth_date <- as.Date(employee$birth_date)

employee$latest_start_date <- as.Date(employee$latest_start_date)

employee$end_of_contract_date <- as.Date(employee$end_of_contract_date)

# Convert categorical variables
employee$gender <- as.factor(employee$gender)

employee$title <- as.factor(employee$title)

employee$employment_status <- as.factor(employee$employment_status)

# Verify the structure
str(employee)

saveRDS(employee, "data/employee_cleaned.rds")

employee <- readRDS("data/employee_cleaned.rds")

# ============================================================
# Business Question 1
# Gender Distribution
# ============================================================

# Frequency count
gender_count <- table(employee$gender)
gender_count

# Percentage distribution
round(
  prop.table(table(employee$gender)) * 100,
  1
)

#create Visualize with ggplot2
library(ggplot2)

# Convert to data frame
gender_df <- as.data.frame(gender_count)

# Rename columns
colnames(gender_df) <- c("Gender", "Count")
gender_df

gender_plot <- ggplot(
  gender_df,
  aes(
    x = Gender,
    y = Count,
    fill = Gender
  )
) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = Count),
    vjust = -0.4,
    size = 5
  ) +
  
  labs(
    title = "Gender Distribution of Employees",
    subtitle = "Employee Analytics Project",
    x = "Gender",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13)

gender_plot

ggsave(
  filename = "plots/gender_distribution.png",
  plot = gender_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Add percentage column
gender_df$Percentage <- round(
  gender_df$Count / sum(gender_df$Count) * 100,
  1
)

gender_df

gender_df$Label <- paste0(
  gender_df$Count,
  "\n(",
  gender_df$Percentage,
  "%)"
)

gender_df

gender_plot <- ggplot(
  gender_df,
  aes(
    x = Gender,
    y = Count,
    fill = Gender
  )
) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = Label),
    vjust = -0.3,
    size = 5
  ) +
  
  scale_fill_manual(
    values = c(
      "#FF69B4",
      "#4682B4"
    )
  ) +
  
  labs(
    title = "Gender Distribution of Employees",
    subtitle = "Employee Analytics Project",
    x = "Gender",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )+ ylim(0, 700)

gender_plot

ggsave(
  filename = "plots/gender_distribution_v2.png",
  plot = gender_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# Business Question 2
# Job Title Distribution
# ============================================================

# Frequency count of job titles
title_count <- table(employee$title)

title_count

round(
  prop.table(title_count) * 100,
  1
)

title_df <- as.data.frame(title_count)

title_df

colnames(title_df) <- c(
  "Job_Title",
  "Count"
)

title_df

title_df$Percentage <- round(
  title_df$Count /
    sum(title_df$Count) * 100,
  1
)

title_df

title_df$Label <- paste0(
  title_df$Count,
  "\n(",
  title_df$Percentage,
  "%)"
)

title_df

title_df_sorted <-
  title_df[
    order(-title_df$Count),
  ]

title_df_sorted

title_plot <- ggplot(
  title_df_sorted,
  aes(
    x = reorder(Job_Title, Count),
    y = Count,
    fill = Job_Title
  )
) +
  
  geom_col(width = 0.7) +
  
  geom_text(
    aes(label = Label),
    hjust = -0.2,
    size = 4.5
  ) +
  
  coord_flip() +
  
  labs(
    title = "Distribution of Employees by Job Title",
    subtitle = "Employee Analytics Project",
    x = "Job Title",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ) + scale_y_continuous(
    limits = c(0, 400)
  ) 

title_plot

ggsave(
  filename = "plots/job_title_distribution.png",
  plot = title_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# ============================================================
# Business Question 3
# Employment Status Distribution
# ============================================================

# Frequency count
status_count <- table(employee$employment_status)

status_count

round(
  prop.table(status_count) * 100,
  1
)

status_df <- as.data.frame(status_count)

status_df

colnames(status_df) <- c(
  "Status",
  "Count"
)

status_df

status_df$Percentage <- round(
  status_df$Count /
    sum(status_df$Count) * 100,
  1
)

status_df$Label <- paste0(
  status_df$Count,
  "\n(",
  status_df$Percentage,
  "%)"
)

status_plot <- ggplot(
  status_df,
  aes(
    x = Status,
    y = Count,
    fill = Status
  )
) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = Label),
    vjust = -0.3,
    size = 5
  ) +
  
  scale_fill_manual(
    values = c(
      "#2E8B57",   # Active (green)
      "#CD5C5C"    # Former (red)
    )
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Employment Status Distribution",
    subtitle = "Employee Analytics Project",
    x = "Employment Status",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

status_plot

ggsave(
  filename = "plots/employment_status_distribution.png",
  plot = status_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# Business Question 4
# Salary Distribution
# ============================================================

summary(employee$salary)
sd(employee$salary)
var(employee$salary)
range(employee$salary)

salary_plot <- ggplot(
  employee,
  aes(x = salary)
) +
  
  geom_histogram(
    bins = 30,
    fill = "#4682B4",
    color = "black"
  ) +
  
  labs(
    title = "Salary Distribution",
    subtitle = "Employee Analytics Project",
    x = "Salary",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold")
  )

salary_plot

ggsave(
  filename = "plots/salary_distribution.png",
  plot = salary_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# Business Question 5
# Salary Outlier Detection
# ============================================================

summary(employee$salary)
IQR(employee$salary)

salary_boxplot <- ggplot(
  employee,
  aes(
    y = salary
  )
) +
  
  geom_boxplot(
    fill = "#87CEEB",
    color = "black",
    outlier.color = "red",
    outlier.size = 3
  ) +
  
  labs(
    title = "Salary Boxplot",
    subtitle = "Employee Analytics Project",
    y = "Salary",
    x = "",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold")
  )

salary_boxplot

ggsave(
  filename = "plots/salary_boxplot.png",
  plot = salary_boxplot,
  width = 6,
  height = 7,
  dpi = 300
)

Q1 <- quantile(employee$salary, 0.25)

Q3 <- quantile(employee$salary, 0.75)

IQR_value <- IQR(employee$salary)

lower_limit <- Q1 - 1.5 * IQR_value

upper_limit <- Q3 + 1.5 * IQR_value

lower_limit

upper_limit

employee[
  employee$salary > upper_limit,
]

salary_outliers <- subset(
  employee,
  salary > upper_limit
)

salary_outliers

View(salary_outliers)

write.csv(
  salary_outliers,
  "output/salary_outliers.csv",
  row.names = FALSE
)

# ============================================================
# Business Question 6
# Average Salary by Gender
# ============================================================

salary_gender <- aggregate(
  salary ~ gender,
  data = employee,
  FUN = mean
)

colnames(salary_gender) <- c(
  "Gender",
  "Average_Salary"
)

salary_gender$Average_Salary <-
  round(
    salary_gender$Average_Salary,
    1
  )

salary_gender

salary_gender_plot <- ggplot(
  salary_gender,
  aes(
    x = Gender,
    y = Average_Salary,
    fill = Gender
  )
) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(label = Average_Salary),
    vjust = -0.3,
    size = 5
  ) +
  
  scale_fill_manual(
    values = c(
      "#FF69B4",
      "#4682B4"
    )
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10))
  ) +
  
  labs(
    title = "Average Salary by Gender",
    subtitle = "Employee Analytics Project",
    x = "Gender",
    y = "Average Salary",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

salary_gender_plot

ggsave(
  filename = "plots/average_salary_by_gender.png",
  plot = salary_gender_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# Business Question 7
# Salary Analysis by Job Title
# ============================================================

# Average salary by job title
salary_title <- aggregate(
  salary ~ title,
  data = employee,
  FUN = mean
)

salary_title

colnames(salary_title) <- c(
  "Job_Title",
  "Average_Salary"
)

# Round average salary to two decimal places
salary_title$Average_Salary <- round(
  salary_title$Average_Salary,
  2
)

salary_title

#Calculate descriptive statistics

# Median salary
median_salary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = median
)

# Minimum salary
min_salary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = min
)

# Maximum salary
max_salary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = max
)

# Standard deviation
sd_salary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = sd
)

# Number of employees
employee_count <- as.data.frame(
  table(employee$title)
)

# Create a professional salary summary table
salary_summary <- aggregate(
  salary ~ title,
  data = employee,
  FUN = function(x) {
    c(
      Count = length(x),
      Mean = mean(x),
      Median = median(x),
      Minimum = min(x),
      Maximum = max(x),
      SD = sd(x)
    )
  }
)

salary_summary <- data.frame(
  Job_Title = salary_summary$title,
  salary_summary$salary,
  row.names = NULL,
  check.names = FALSE
)

# Round the statistics
salary_summary[, c(
  "Mean", "Median", "Minimum", "Maximum", "SD"
)] <- round(
  salary_summary[, c(
    "Mean", "Median", "Minimum", "Maximum", "SD"
  )],
  2
)

salary_summary


# Create a bar chart of average salary by job title
library(ggplot2)

salary_title_plot <- ggplot(
  salary_title,
  aes(
    x = reorder(Job_Title, Average_Salary),
    y = Average_Salary
  )
) +
  
  geom_col(
    fill = "#4682B4",
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = format(
        round(Average_Salary, 0),
        big.mark = ",",
        scientific = FALSE
      )
    ),
    hjust = -0.2,
    size = 4
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.25))
  ) +
  
  labs(
    title = "Average Salary by Job Title",
    subtitle = "Employee Analytics Project",
    x = "Job Title",
    y = "Average Salary",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold")
  )

salary_title_plot

# Save the visualization
ggsave(
  filename = "plots/average_salary_by_job_title.png",
  plot = salary_title_plot,
  width = 10,
  height = 7,
  dpi = 300
)


# Create a salary boxplot by job title
salary_title_boxplot <- ggplot(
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
    title = "Salary Distribution by Job Title",
    subtitle = "Comparison of Salary Variability",
    x = "Job Title",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

salary_title_boxplot

# Save the visualization
ggsave(
  filename = "plots/salary_boxplot_by_job_title.png",
  plot = salary_title_boxplot,
  width = 10,
  height = 7,
  dpi = 300
)

# Export the summary statistics
write.csv(
  salary_summary,
  file = "output/salary_summary_by_job_title.csv",
  row.names = FALSE
)

# ============================================================
# Business Question 8
# Salary Analysis by Employment Status
# ============================================================

# Average salary by employment status

salary_status <- aggregate(
  salary ~ employment_status,
  data = employee,
  FUN = mean
)

salary_status

colnames(salary_status) <- c(
  "Employment_Status",
  "Average_Salary"
)

# Round average salary
salary_status$Average_Salary <- round(
  salary_status$Average_Salary,
  2
)

salary_status

# Create comprehensive salary summary

salary_status_summary <- aggregate(
  salary ~ employment_status,
  data = employee,
  FUN = function(x) {
    c(
      Count = length(x),
      Mean = mean(x),
      Median = median(x),
      Minimum = min(x),
      Maximum = max(x),
      SD = sd(x)
    )
  }
)

# Convert into a data frame

salary_status_summary <- data.frame(
  Employment_Status = salary_status_summary$employment_status,
  salary_status_summary$salary,
  row.names = NULL,
  check.names = FALSE
)

# Round salary statistics

salary_status_summary[, c(
  "Mean", "Median", "Minimum", "Maximum", "SD"
)] <- round(
  salary_status_summary[, c(
    "Mean", "Median", "Minimum", "Maximum", "SD"
  )],
  2
)

salary_status_summary


# Create a bar chart
library(ggplot2)

salary_status_plot <- ggplot(
  salary_status,
  aes(
    x = Employment_Status,
    y = Average_Salary,
    fill = Employment_Status
  )
) +
  
  geom_col(width = 0.6) +
  
  geom_text(
    aes(
      label = format(
        round(Average_Salary, 0),
        big.mark = ",",
        scientific = FALSE
      )
    ),
    vjust = -0.4,
    size = 5
  ) +
  
  scale_fill_manual(
    values = c(
      "Active" = "#2E8B57",
      "Former" = "#CD5C5C"
    )
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Average Salary by Employment Status",
    subtitle = "Employee Analytics Project",
    x = "Employment Status",
    y = "Average Salary",
    caption = "Source: Employee Dataset"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

salary_status_plot


# Save the visualization
ggsave(
  filename = "plots/average_salary_by_employment_status.png",
  plot = salary_status_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# Create a boxplot
salary_status_boxplot <- ggplot(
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
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

salary_status_boxplot


# Save the Visualization
ggsave(
  filename = "plots/salary_boxplot_by_employment_status.png",
  plot = salary_status_boxplot,
  width = 9,
  height = 6,
  dpi = 300
)


write.csv(
  salary_status_summary,
  file = "output/salary_summary_by_employment_status.csv",
  row.names = FALSE
)


# ============================================================
# Business Question 9
# Gender vs Job Title
# ============================================================

# Create a contingency table

gender_title_table <- table(employee$gender, employee$title)

gender_title_table

# Calculate percentages
gender_title_percentage <- prop.table(gender_title_table, margin = 1) * 100

round(gender_title_percentage, 2)

# Convert the contingency table into a data frame
gender_title_df <- as.data.frame(gender_title_table)

colnames(gender_title_df) <- c("Gender", "Job_Title", "Count")

gender_title_df

gender_title_df$Percentage <- round(
  ave(
    gender_title_df$Count,
    gender_title_df$Gender,
    FUN = function(x) (x / sum(x)) * 100
  ),
  2
)

gender_title_df

# Create a stacked bar chart

library(ggplot2)

gender_title_plot <- ggplot(
  gender_title_df,
  aes(x = Gender, y = Count, fill = Job_Title)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Count),
    position = position_stack(vjust = 0.5),
    size = 3.5
  ) +
  labs(
    title = "Gender Distribution Across Job Titles",
    subtitle = "Comparison of Male and Female Employees",
    x = "Gender",
    y = "Number of Employees",
    fill = "Job Title",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

gender_title_plot

ggsave(
  "plots/gender_vs_job_title.png",
  plot = gender_title_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# Perform the Chi-square test of independence

gender_title_chisq <- chisq.test(gender_title_table)

gender_title_chisq

gender_title_chisq$expected

# Export the results

write.csv(
  gender_title_df,
  "output/gender_vs_job_title.csv",
  row.names = FALSE
)

# ============================================================
# Business Question 10
# Employment Status vs Gender
# ============================================================

# Create a contingency table

status_gender_table <- table(
  employee$employment_status,
  employee$gender
)

status_gender_table

# Calculate percentages

status_gender_percentage <- prop.table(
  status_gender_table,
  margin = 2
) * 100

round(status_gender_percentage, 2)

# Convert the contingency table into a data frame

status_gender_df <- as.data.frame(status_gender_table)

colnames(status_gender_df) <- c(
  "Employment_Status",
  "Gender",
  "Count"
)

status_gender_df

status_gender_df$Percentage <- round(
  ave(
    status_gender_df$Count,
    status_gender_df$Gender,
    FUN = function(x) (x / sum(x)) * 100
  ),
  2
)

status_gender_df

# Create a stacked bar chart

library(ggplot2)

status_gender_plot <- ggplot(
  status_gender_df,
  aes(
    x = Gender,
    y = Count,
    fill = Employment_Status
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Count),
    position = position_stack(vjust = 0.5),
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "Active" = "#2E8B57",
      "Former" = "#CD5C5C"
    )
  ) +
  labs(
    title = "Employment Status by Gender",
    subtitle = "Comparison of Active and Former Employees",
    x = "Gender",
    y = "Number of Employees",
    fill = "Employment Status",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

status_gender_plot

ggsave(
  "plots/employment_status_vs_gender.png",
  plot = status_gender_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# Perform the Chi-square test of independence

status_gender_chisq <- chisq.test(status_gender_table)

status_gender_chisq

status_gender_chisq$expected

# Export the results

write.csv(
  status_gender_df,
  "output/employment_status_vs_gender.csv",
  row.names = FALSE
)

# ============================================================
# Business Question 11
# Age Distribution
# ============================================================

# Calculate employee age

reference_date <- as.Date("2025-12-31")

employee$age <- floor(
  as.numeric(reference_date - employee$birth_date) / 365.25
)

head(employee[, c("birth_date", "age")])

# Check the age variable

summary(employee$age)
range(employee$age)
sum(is.na(employee$age))
str(employee$age)

# Calculate descriptive statistics

mean(employee$age)
median(employee$age)
sd(employee$age)
var(employee$age)
min(employee$age)
max(employee$age)

age_summary <- data.frame(
  Count = length(employee$age),
  Mean = mean(employee$age, na.rm = TRUE),
  Median = median(employee$age, na.rm = TRUE),
  Standard_Deviation = sd(employee$age, na.rm = TRUE),
  Minimum = min(employee$age, na.rm = TRUE),
  Maximum = max(employee$age, na.rm = TRUE)
)

age_summary

# Create age groups

employee$age_group <- cut(
  employee$age,
  breaks = c(-Inf, 24, 34, 44, 54, Inf),
  labels = c(
    "Below 25",
    "25-34",
    "35-44",
    "45-54",
    "55 and Above"
  ),
  right = TRUE
)

table(employee$age_group)

# Calculate age-group percentages

age_group_count <- table(employee$age_group)

age_group_percentage <- prop.table(age_group_count) * 100

round(age_group_percentage, 2)

age_group_df <- as.data.frame(age_group_count)

colnames(age_group_df) <- c("Age_Group", "Count")

age_group_df$Percentage <- round(
  prop.table(age_group_count) * 100,
  2
)

age_group_df

# Create an age distribution histogram

library(ggplot2)

age_histogram <- ggplot(
  employee,
  aes(x = age)
) +
  geom_histogram(
    binwidth = 5,
    fill = "#4682B4",
    color = "black"
  ) +
  labs(
    title = "Employee Age Distribution",
    subtitle = "Distribution of Employee Ages",
    x = "Age (Years)",
    y = "Number of Employees",
    caption = "Reference date: 31 December 2025"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

age_histogram

# Create an age-group bar chart

age_group_plot <- ggplot(
  age_group_df,
  aes(x = Age_Group, y = Count)
) +
  geom_col(
    fill = "#4682B4",
    width = 0.7
  ) +
  geom_text(
    aes(label = Count),
    vjust = -0.4,
    size = 4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Employee Distribution by Age Group",
    subtitle = "Workforce Age Composition",
    x = "Age Group",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

age_group_plot

# Save the Visualization

ggsave(
  "plots/employee_age_distribution.png",
  plot = age_histogram,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/employee_age_group_distribution.png",
  plot = age_group_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Export the results

write.csv(
  age_summary,
  "output/age_summary.csv",
  row.names = FALSE
)

write.csv(
  age_group_df,
  "output/age_group_distribution.csv",
  row.names = FALSE
)
# ============================================================
# Business Question 12
# Years of Service
# ============================================================

# Calculate years of service

reference_date <- as.Date("2026-11-08")
employee$service_end_date <- ifelse(
  employee$employment_status == "Active",
  as.numeric(reference_date),
  as.numeric(employee$end_of_contract_date)
)

employee$service_end_date <- as.Date(
  employee$service_end_date,
  origin = "1970-01-01"
)

employee$years_of_service <- floor(
  as.numeric(
    employee$service_end_date - employee$latest_start_date
  ) / 365.25
)

head(employee[, c(
  "latest_start_date",
  "service_end_date",
  "employment_status",
  "years_of_service"
)])

# Validate the years-of-service variable

summary(employee$years_of_service)
range(employee$years_of_service, na.rm = TRUE)
sum(is.na(employee$years_of_service))
sum(employee$years_of_service < 0, na.rm = TRUE)

# Calculate descriptive statistics

mean(employee$years_of_service, na.rm = TRUE)

median(employee$years_of_service, na.rm = TRUE)

sd(employee$years_of_service, na.rm = TRUE)

min(employee$years_of_service, na.rm = TRUE)

max(employee$years_of_service, na.rm = TRUE)

service_summary <- data.frame(
  Count = sum(!is.na(employee$years_of_service)),
  Mean = mean(employee$years_of_service, na.rm = TRUE),
  Median = median(employee$years_of_service, na.rm = TRUE),
  Standard_Deviation = sd(employee$years_of_service, na.rm = TRUE),
  Minimum = min(employee$years_of_service, na.rm = TRUE),
  Maximum = max(employee$years_of_service, na.rm = TRUE)
)

service_summary

# Create service groups

employee$service_group <- cut(
  employee$years_of_service,
  breaks = c(-Inf, 0, 3, 6, 10, Inf),
  labels = c(
    "Less than 1 year",
    "1-3 years",
    "4-6 years",
    "7-10 years",
    "More than 10 years"
  ),
  right = TRUE
)

table(employee$service_group)

# Calculate frequency and percentage

service_group_count <- table(employee$service_group)

service_group_percentage <- prop.table(
  service_group_count
) * 100

round(service_group_percentage, 2)

service_group_df <- as.data.frame(service_group_count)

colnames(service_group_df) <- c(
  "Service_Group",
  "Count"
)

service_group_df$Percentage <- round(
  prop.table(service_group_count) * 100,
  2
)

service_group_df

# Create a histogram

library(ggplot2)

service_histogram <- ggplot(
  employee,
  aes(x = years_of_service)
) +
  geom_histogram(
    binwidth = 1,
    fill = "#4682B4",
    color = "black"
  ) +
  labs(
    title = "Employee Years of Service Distribution",
    subtitle = "Distribution of Employee Tenure",
    x = "Years of Service",
    y = "Number of Employees",
    caption = "Reference date: 8 November 2026"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

service_histogram

# Create a service-group bar chart

service_group_plot <- ggplot(
  service_group_df,
  aes(x = Service_Group, y = Count)
) +
  geom_col(
    fill = "#4682B4",
    width = 0.7
  ) +
  geom_text(
    aes(label = Count),
    vjust = -0.4,
    size = 4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Employee Distribution by Years of Service",
    subtitle = "Workforce Tenure Analysis",
    x = "Years of Service",
    y = "Number of Employees",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

service_group_plot

# save the plots

ggsave(
  "plots/employee_years_of_service.png",
  plot = service_histogram,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/employee_service_group_distribution.png",
  plot = service_group_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# Compare years of service by employment status

service_by_status <- aggregate(
  years_of_service ~ employment_status,
  data = employee,
  FUN = mean
)

colnames(service_by_status) <- c(
  "Employment_Status",
  "Average_Years_of_Service"
)

service_by_status$Average_Years_of_Service <- round(
  service_by_status$Average_Years_of_Service,
  2
)

service_by_status

# Export the results

write.csv(
  service_summary,
  "output/years_of_service_summary.csv",
  row.names = FALSE
)

write.csv(
  service_group_df,
  "output/service_group_distribution.csv",
  row.names = FALSE
)

write.csv(
  service_by_status,
  "output/service_by_employment_status.csv",
  row.names = FALSE
)


# ============================================================
# Business Question 13
# Correlation
# ============================================================

# Select the numerical variables
names(employee)
str(employee[, c("age", "salary", "years_of_service")])

# Prepare the correlation dataset
correlation_data <- employee[, c(
  "age",
  "salary",
  "years_of_service"
)]

head(correlation_data)

colSums(is.na(correlation_data))

correlation_data <- na.omit(correlation_data)

nrow(correlation_data)

# Calculate the correlation matrix

correlation_matrix <- cor(
  correlation_data,
  method = "pearson"
)

round(correlation_matrix, 3)

# Calculate individual correlations
# A. Age vs Salary

cor(
  employee$age,
  employee$salary,
  use = "complete.obs",
  method = "pearson"
)

# Age vs Years of Service

cor(
  employee$age,
  employee$years_of_service,
  use = "complete.obs",
  method = "pearson"
)

# Years of Service vs Salary

cor(
  employee$years_of_service,
  employee$salary,
  use = "complete.obs",
  method = "pearson"
)

# Perform correlation significance tests
# Age vs Salary

cor.test(
  employee$age,
  employee$salary,
  method = "pearson"
)

# Age vs Years of Service

cor.test(
  employee$age,
  employee$years_of_service,
  method = "pearson"
)

# Years of Service vs Salary

cor.test(
  employee$years_of_service,
  employee$salary,
  method = "pearson"
)

# Create scatter plots
# Age vs Salary

library(ggplot2)

age_salary_plot <- ggplot(
  correlation_data,
  aes(x = age, y = salary)
) +
  geom_point(
    color = "#4682B4",
    alpha = 0.6
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#CD5C5C"
  ) +
  labs(
    title = "Correlation Between Age and Salary",
    subtitle = "Employee Analytics Project",
    x = "Age (Years)",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

age_salary_plot

# Age vs Years of Service

age_service_plot <- ggplot(
  correlation_data,
  aes(x = age, y = years_of_service)
) +
  geom_point(
    color = "#4682B4",
    alpha = 0.6
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#CD5C5C"
  ) +
  labs(
    title = "Correlation Between Age and Years of Service",
    subtitle = "Employee Analytics Project",
    x = "Age (Years)",
    y = "Years of Service",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

age_service_plot

# Years of Service vs Salary

service_salary_plot <- ggplot(
  correlation_data,
  aes(x = years_of_service, y = salary)
) +
  geom_point(
    color = "#4682B4",
    alpha = 0.6
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#CD5C5C"
  ) +
  labs(
    title = "Correlation Between Years of Service and Salary",
    subtitle = "Employee Analytics Project",
    x = "Years of Service",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

service_salary_plot

# Save the plots
ggsave(
  "plots/age_vs_salary_correlation.png",
  plot = age_salary_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/age_vs_years_of_service_correlation.png",
  plot = age_service_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/years_of_service_vs_salary_correlation.png",
  plot = service_salary_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Understand Pearson vs Spearman correlation

correlation_spearman <- cor(
  correlation_data,
  method = "spearman"
)

round(correlation_spearman, 3)

cor.test(
  employee$years_of_service,
  employee$salary,
  method = "spearman",
  exact = FALSE
)

# Export the correlation results

write.csv(
  correlation_matrix,
  "output/pearson_correlation_matrix.csv"
)

write.csv(
  correlation_spearman,
  "output/spearman_correlation_matrix.csv"
)
# ============================================================
# Business Question 14
# Years of Service vs Salary
# ============================================================
# Select the required variables

service_salary_data <- employee[, c(
  "years_of_service",
  "salary"
)]

head(service_salary_data)
str(service_salary_data)
colSums(is.na(service_salary_data))
service_salary_data <- na.omit(service_salary_data)

nrow(service_salary_data)

# Calculate descriptive statistics

summary(service_salary_data)
mean(service_salary_data$years_of_service)
median(service_salary_data$years_of_service)
sd(service_salary_data$years_of_service)

mean(service_salary_data$salary)
median(service_salary_data$salary)
sd(service_salary_data$salary)

service_salary_summary <- data.frame(
  Variable = c("Years of Service", "Salary"),
  Mean = c(
    mean(service_salary_data$years_of_service),
    mean(service_salary_data$salary)
  ),
  Median = c(
    median(service_salary_data$years_of_service),
    median(service_salary_data$salary)
  ),
  Standard_Deviation = c(
    sd(service_salary_data$years_of_service),
    sd(service_salary_data$salary)
  ),
  Minimum = c(
    min(service_salary_data$years_of_service),
    min(service_salary_data$salary)
  ),
  Maximum = c(
    max(service_salary_data$years_of_service),
    max(service_salary_data$salary)
  )
)

service_salary_summary[, -1] <- round(
  service_salary_summary[, -1],
  2
)

service_salary_summary

# Calculate Pearson correlation

service_salary_pearson <- cor(
  service_salary_data$years_of_service,
  service_salary_data$salary,
  method = "pearson"
)

service_salary_pearson

# Perform the Pearson correlation test

service_salary_pearson_test <- cor.test(
  service_salary_data$years_of_service,
  service_salary_data$salary,
  method = "pearson"
)

service_salary_pearson_test

# Calculate Spearman correlation

service_salary_spearman <- cor(
  service_salary_data$years_of_service,
  service_salary_data$salary,
  method = "spearman"
)

service_salary_spearman

service_salary_spearman_test <- cor.test(
  service_salary_data$years_of_service,
  service_salary_data$salary,
  method = "spearman",
  exact = FALSE
)

service_salary_spearman_test

# Create a scatter plot

library(ggplot2)

service_salary_plot <- ggplot(
  service_salary_data,
  aes(
    x = years_of_service,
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
    title = "Relationship Between Years of Service and Salary",
    subtitle = "Employee Analytics Project",
    x = "Years of Service",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

service_salary_plot

# Compare average salary across service groups

salary_by_service <- aggregate(
  salary ~ service_group,
  data = employee,
  FUN = mean
)

colnames(salary_by_service) <- c(
  "Service_Group",
  "Average_Salary"
)

salary_by_service$Average_Salary <- round(
  salary_by_service$Average_Salary,
  2
)

salary_by_service

median_salary_by_service <- aggregate(
  salary ~ service_group,
  data = employee,
  FUN = median
)

colnames(median_salary_by_service) <- c(
  "Service_Group",
  "Median_Salary"
)

median_salary_by_service

# Create a bar chart

salary_service_plot <- ggplot(
  salary_by_service,
  aes(
    x = reorder(Service_Group, Average_Salary),
    y = Average_Salary
  )
) +
  geom_col(
    fill = "#4682B4",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = format(
        round(Average_Salary, 0),
        big.mark = ",",
        scientific = FALSE
      )
    ),
    hjust = -0.2,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "Average Salary Across Years of Service Groups",
    subtitle = "Employee Analytics Project",
    x = "Years of Service",
    y = "Average Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

salary_service_plot

# Create a boxplot

salary_service_boxplot <- ggplot(
  employee,
  aes(
    x = service_group,
    y = salary,
    fill = service_group
  )
) +
  geom_boxplot(
    outlier.color = "red",
    outlier.size = 2
  ) +
  coord_flip() +
  labs(
    title = "Salary Distribution Across Service Groups",
    subtitle = "Comparison of Employee Salary Variation",
    x = "Years of Service",
    y = "Salary",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

salary_service_boxplot

# Save the visualizations

ggsave(
  "plots/years_of_service_vs_salary.png",
  plot = service_salary_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/average_salary_by_service_group.png",
  plot = salary_service_plot,
  width = 9,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/salary_distribution_by_service_group.png",
  plot = salary_service_boxplot,
  width = 9,
  height = 6,
  dpi = 300
)

# Export the results

write.csv(
  service_salary_summary,
  "output/service_salary_summary.csv",
  row.names = FALSE
)

write.csv(
  salary_by_service,
  "output/average_salary_by_service_group.csv",
  row.names = FALSE
)

correlation_test_summary <- data.frame(
  Method = c("Pearson", "Spearman"),
  Correlation = c(
    unname(service_salary_pearson_test$estimate),
    unname(service_salary_spearman_test$estimate)
  ),
  P_Value = c(
    service_salary_pearson_test$p.value,
    service_salary_spearman_test$p.value
  )
)

correlation_test_summary
# ============================================================
# Business Question 15
# Correlation Matrix
# ============================================================
# Select numerical variables

correlation_data <- employee[, c(
  "age",
  "salary",
  "years_of_service"
)]

head(correlation_data)
str(correlation_data)

# Check and prepare the data

colSums(is.na(correlation_data))
correlation_data <- na.omit(correlation_data)

nrow(correlation_data)

sapply(correlation_data, sd)

# Calculate the Pearson correlation matrix

pearson_matrix <- cor(
  correlation_data,
  method = "pearson"
)

round(pearson_matrix, 3)

# Calculate the Spearman correlation matrix

spearman_matrix <- cor(
  correlation_data,
  method = "spearman"
)

round(spearman_matrix, 3)

# Visualize the Pearson correlation matrix using a heatmap

install.packages("reshape2")

library(ggplot2)
library(reshape2)

pearson_df <- melt(pearson_matrix)

head(pearson_df)

correlation_heatmap <- ggplot(
  pearson_df,
  aes(
    x = Var1,
    y = Var2,
    fill = value
  )
) +
  geom_tile(
    color = "white",
    linewidth = 1
  ) +
  geom_text(
    aes(label = round(value, 2)),
    size = 5
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "yellow",
    high = "darkgreen",
    midpoint = 0.5,
    limits = c(0, 1)
  ) +
  labs(
    title = "Pearson Correlation Matrix",
    subtitle = "Relationships Among Employee Variables",
    x = "",
    y = "",
    fill = "Correlation",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1)
  )

correlation_heatmap

# Create a Spearman correlation heatmap

spearman_df <- melt(spearman_matrix)

spearman_heatmap <- ggplot(
  spearman_df,
  aes(
    x = Var1,
    y = Var2,
    fill = value
  )
) +
  geom_tile(
    color = "white",
    linewidth = 1
  ) +
  geom_text(
    aes(label = round(value, 2)),
    size = 5
  ) +
  scale_fill_gradient2(
    low = "#CD5C5C",
    mid = "white",
    high = "#2E8B57",
    midpoint = 0.5,
    limits = c(0, 1)
  ) +
  labs(
    title = "Spearman Correlation Matrix",
    subtitle = "Rank-Based Relationships Among Employee Variables",
    x = "",
    y = "",
    fill = "Correlation",
    caption = "Source: Employee Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1)
  )

spearman_heatmap

# Identify strong correlations

correlation_pairs <- as.data.frame(
  as.table(pearson_matrix)
)

colnames(correlation_pairs) <- c(
  "Variable_1",
  "Variable_2",
  "Correlation"
)

correlation_pairs <- correlation_pairs[
  as.character(correlation_pairs$Variable_1) <
    as.character(correlation_pairs$Variable_2),
]

correlation_pairs <- correlation_pairs[
  order(
    abs(correlation_pairs$Correlation),
    decreasing = TRUE
  ),
]

correlation_pairs

# Save the correlation heatmaps

ggsave(
  "plots/pearson_correlation_heatmap.png",
  plot = correlation_heatmap,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "plots/spearman_correlation_heatmap.png",
  plot = spearman_heatmap,
  width = 8,
  height = 6,
  dpi = 300
)

# Export the correlation matrices

write.csv(
  pearson_matrix,
  "output/pearson_correlation_matrix.csv"
)

write.csv(
  spearman_matrix,
  "output/spearman_correlation_matrix.csv"
)

write.csv(
  correlation_pairs,
  "output/correlation_pairs.csv",
  row.names = FALSE
)