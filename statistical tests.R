# Script: 03_statistical_tests.R

# Load libraries
library(nortest)

# Normality tests for ranking score
shapiro_test <- shapiro.test(uqr_data$university_ranking_score)
ad_test <- ad.test(uqr_data$university_ranking_score)

# Save test results
normality_results <- data.frame(
  Test = c("Shapiro-Wilk", "Anderson-Darling"),
  Statistic = c(shapiro_test$statistic, ad_test$statistic),
  P_value = c(shapiro_test$p.value, ad_test$p.value)
)
write.csv(normality_results, "outputs/tables/normality_test_results.csv")

# Correlation tests between ranking score and other variables
cor_test_results <- list()
variables_to_test <- c("student_enrollment", "faculty_salary_avg", 
                       "research_funding_million_usd", "graduation_rate",
                       "student_faculty_ratio", "tuition_fees_usd",
                       "employment_rate")

for (var in variables_to_test) {
  test_result <- cor.test(uqr_data[[var]], uqr_data$university_ranking_score,
                          method = "pearson")
  cor_test_results[[var]] <- data.frame(
    Variable = var,
    Correlation = test_result$estimate,
    P_value = test_result$p.value,
    CI_lower = test_result$conf.int[1],
    CI_upper = test_result$conf.int[2]
  )
}

cor_test_df <- do.call(rbind, cor_test_results)
write.csv(cor_test_df, "outputs/tables/correlation_test_results.csv")