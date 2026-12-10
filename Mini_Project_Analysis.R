
# =================================
# Applied R Mini Project
# Step 1: Environment Setup & Data Import
# =================================

# Load Required Libraries
library(readr)
library(psych)


# Import Numeric Dataset
numeric_data <- read_csv("Data/Student_Tech_Spending_Numeric.csv")
categorical_data <- read_csv("Data/Student_Career_Preferences_Categorical.csv")

# Import Categorical Dataset
# View the datasets
View(numeric_data)
View(categorical_data)

# Check column names
names(numeric_data)
names(categorical_data)

# Display the datasets
print(numeric_data)
print(categorical_data)
# Step 2: Merge Datasets

merged_data <- merge(
  numeric_data,
  categorical_data,
  by = "student_id"
)
# Check merged dataset

View(merged_data)
dim(merged_data)
names(merged_data)
head(merged_data)
# Step 3: Exploratory Data Analysis

# Descriptive Statistics

mean(merged_data$weekly_study_hours, na.rm = TRUE)
median(merged_data$weekly_study_hours, na.rm = TRUE)
var(merged_data$weekly_study_hours, na.rm = TRUE)
sd(merged_data$weekly_study_hours, na.rm = TRUE)
IQR(merged_data$weekly_study_hours, na.rm = TRUE)
range(merged_data$weekly_study_hours, na.rm = TRUE)

# Summary of all numeric variables
summary(merged_data)

# GPA
mean(merged_data$gpa, na.rm = TRUE)
median(merged_data$gpa, na.rm = TRUE)
var(merged_data$gpa, na.rm = TRUE)
sd(merged_data$gpa, na.rm = TRUE)
IQR(merged_data$gpa, na.rm = TRUE)
range(merged_data$gpa, na.rm = TRUE)


# Monthly Technology Spending
mean(merged_data$monthly_tech_spending_usd, na.rm = TRUE)
median(merged_data$monthly_tech_spending_usd, na.rm = TRUE)
var(merged_data$monthly_tech_spending_usd, na.rm = TRUE)
sd(merged_data$monthly_tech_spending_usd, na.rm = TRUE)
IQR(merged_data$monthly_tech_spending_usd, na.rm = TRUE)
range(merged_data$monthly_tech_spending_usd, na.rm = TRUE)


# Online Courses Completed
mean(merged_data$online_courses_completed, na.rm = TRUE)
median(merged_data$online_courses_completed, na.rm = TRUE)
var(merged_data$online_courses_completed, na.rm = TRUE)
sd(merged_data$online_courses_completed, na.rm = TRUE)
IQR(merged_data$online_courses_completed, na.rm = TRUE)
range(merged_data$online_courses_completed, na.rm = TRUE)


# Monthly Coffee Spending
mean(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)
median(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)
var(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)
sd(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)
IQR(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)
range(merged_data$monthly_coffee_spending_usd, na.rm = TRUE)

# Histograms

# Weekly Study Hours
hist(merged_data$weekly_study_hours,
     main = "Weekly Study Hours",
     xlab = "Study Hours")

# GPA
hist(merged_data$gpa,
     main = "GPA Distribution",
     xlab = "GPA")

# Monthly Technology Spending
hist(merged_data$monthly_tech_spending_usd,
     main = "Monthly Technology Spending",
     xlab = "Spending (USD)")

# Online Courses Completed
hist(merged_data$online_courses_completed,
     main = "Online Courses Completed",
     xlab = "Number of Courses")

# Monthly Coffee Spending
hist(merged_data$monthly_coffee_spending_usd,
     main = "Monthly Coffee Spending",
     xlab = "Spending (USD)")

# Boxplots

# Weekly Study Hours
boxplot(merged_data$weekly_study_hours,
        main = "Weekly Study Hours",
        ylab = "Study Hours")

# GPA
boxplot(merged_data$gpa,
        main = "GPA Distribution",
        ylab = "GPA")

# Monthly Technology Spending
boxplot(merged_data$monthly_tech_spending_usd,
        main = "Monthly Technology Spending",
        ylab = "Spending (USD)")

# Online Courses Completed
boxplot(merged_data$online_courses_completed,
        main = "Online Courses Completed",
        ylab = "Number of Courses")

# Monthly Coffee Spending
boxplot(merged_data$monthly_coffee_spending_usd,
        main = "Monthly Coffee Spending",
        ylab = "Spending (USD)")

# Categorical Bar Charts

# Preferred Career Track
barplot(table(merged_data$preferred_track),
        main = "Preferred Career Track",
        xlab = "Career Track")

# Primary Operating System
barplot(table(merged_data$primary_os),
        main = "Primary Operating System",
        xlab = "Operating System")

# Internship Completion
barplot(table(merged_data$internship_completed),
        main = "Internship Completion",
        xlab = "Internship Status")

# R Proficiency Level
barplot(table(merged_data$r_proficiency_level),
        main = "R Proficiency Level",
        xlab = "Proficiency Level")

# Employment Status
barplot(table(merged_data$employment_status),
        main = "Employment Status",
        xlab = "Employment Status")

# Hypothesis Testing

# Create Contingency Table
career_table <- xtabs(~ preferred_track + internship_completed,
                      data = merged_data)

# Display the table
career_table

# Row Proportions
prop.table(career_table, margin = 1)

# Column Proportions
prop.table(career_table, margin = 2)

# Chi-Square Test
chi_result <- chisq.test(career_table)

# Display the test results
chi_result

# Observed Frequencies
chi_result$observed

# Expected Frequencies
chi_result$expected

# Standardized Residuals
chi_result$residuals


# Calculate Cramer's V

n <- sum(career_table)

cramers_v <- sqrt(
  as.numeric(chi_result$statistic) /
    (n * (min(dim(career_table)) - 1))
)

cramers_v