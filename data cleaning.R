install.packages("janitor")


# Load necessary libraries
library(tidyverse)
library(janitor)


# Read the data
uqr_data <- read_csv("data/raw/UQR.csv")


# Standardize column names
uqr_data <- uqr_data %>% 
  clean_names() %>%
  mutate(
    institution_type = as.factor(institution_type),
    graduation_rate_propotion = graduation_rate_percent / 100,  # Convert percentage to proportion, useful for models
    employment_rate_propotion = employment_rate_percent / 100 
  ) %>%
  select(-graduation_rate_percent, -employment_rate_percent)


# Check column names
print(names(uqr_data))


# Check for missing values
missing_values <- sapply(uqr_data, function(x) sum(is.na(x)))
print("Missing values per column:")
print(missing_values)


# Check for duplicate rows
duplicate_rows <- uqr_data %>%
  janitor::get_dupes() %>%
  nrow()

if (duplicate_rows > 0) {
  print(paste("Warning:", duplicate_rows, "duplicate rows found"))
  # To view duplicates: View(janitor::get_dupes(uqr_data))
} else {
  print("No duplicate rows found")
}


# Data type validation
data_types <- sapply(uqr_data, class)
print("Data types by column:")
print(data_types)


# Check for unexpected values in categorical variables
if ("institution_type" %in% names(uqr_data)) {
  type_counts <- uqr_data %>%
    count(institution_type) %>%
    mutate(proportion = n/sum(n))
  
  print("Institution type distribution:")
  print(type_counts)
}


# Check for impossible values
impossible_values <- uqr_data %>%
  summarise(
    graduation_rate_bad = sum(graduation_rate_propotion < 0 | graduation_rate_propotion > 1, na.rm = TRUE),
    employment_rate_bad = sum(employment_rate_propotion < 0 | employment_rate_propotion > 1, na.rm = TRUE),
    student_faculty_ratio_bad = sum(student_faculty_ratio <= 0, na.rm = TRUE),
    tuition_fees_bad = sum(tuition_fees_usd <= 0, na.rm = TRUE)
  )

print("Count of impossible values:")
print(impossible_values)


# Check for consistency between related variables
consistency_checks <- uqr_data %>%
  mutate(
    grad_empl_diff = graduation_rate_propotion - employment_rate_propotion,
    unusual_diff = abs(grad_empl_diff) > 0.3  # Flag if difference > 30%
  ) %>%
  summarise(unusual_cases = sum(unusual_diff, na.rm = TRUE))

print("Cases with graduation vs employment rate difference > 30%:")
print(consistency_checks)


# Check for outliers using IQR method
outlier_check <- function(x) {
  qnt <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
  iqr <- IQR(x, na.rm = TRUE)
  lower <- qnt[1] - 1.5 * iqr
  upper <- qnt[2] + 1.5 * iqr
  sum(x < lower | x > upper, na.rm = TRUE)
}

outliers <- uqr_data %>%
  select(where(is.numeric)) %>%
  summarise(across(everything(), outlier_check))

print("Potential outliers by column (IQR method):")
print(outliers)

# Create object to save outputs
quality_report <- list(
  missing_values = missing_values,
  duplicates = duplicate_rows,
  data_types = data_types,
  numeric_ranges = numeric_checks,
  impossible_values = impossible_values,
  consistency_issues = consistency_checks,
  outliers = outliers
)


# Write to file
write_rds(quality_report, "outputs/reports/quality_checks_report.rds")
print(quality_report)


# Save cleaned data
write_csv(uqr_data, "data/processed/uqr_cleaned.csv")
