install.packages('patchwork')
install.packages('nortest')
library(patchwork)
library(nortest)

uqr_data <- read.csv('data/processed/uqr_cleaned.csv')

summary(uqr_data)

# Universities by Type
ggplot(uqr_data, aes(x = institution_type)) +
        geom_bar(width = 0.7) +
        labs(x = 'Institution Type', y = 'Count', title = 'Universities by Type')  

ggsave(path = 'outputs/figures',filename = 'universities_by_type.png')

# --------- Distribution of Student Enrollment --------- #

# Histogram Plot
ggplot(uqr_data, aes(x = student_enrollment)) +
  geom_histogram() +
  labs(x = 'Student Enrollment', y = 'Count', 
       title = 'Distribution of Student Enrollment', subtitle = 'Histogram Plot')

# Density Plot
ggplot(uqr_data, aes(x = student_enrollment)) +
  geom_density() +
  labs(x = 'Student Enrollment', y = 'Density', 
       title = 'Distribution of Student Enrollment', subtitle = 'Density Plot') 

# --------- Distribution of Average Faculty Salary --------- #

# Histogram Plot
ggplot(uqr_data, aes(x = faculty_salary_avg)) +
  geom_histogram() +
  labs(x = 'Average Faculty Salary', y = 'Count', 
       title = 'Distribution of Average Faculty Salary', subtitle = 'Histogram Plot')

# Density Plot
ggplot(uqr_data, aes(x = faculty_salary_avg)) +
  geom_density() +
  labs(x = 'Average Faculty Salary (USD)', y = 'Density', 
       title = 'Distribution of Average Faculty Salary', subtitle = 'Density Plot') 


# --------- Distribution of Research Funding (Million USD) --------- #

# Histogram Plot
ggplot(uqr_data, aes(x = research_funding_million_usd )) +
  geom_histogram() +
  labs(x = 'Research Funding (Million USD)', y = 'Count', 
       title = 'Distribution of Research Funding', subtitle = 'Histogram Plot')

# Density Plot
ggplot(uqr_data, aes(x = research_funding_million_usd )) +
  geom_density() +
  labs(x = 'Research Funding (Million USD)', y = 'Density', 
       title = 'Distribution of Research Funding', subtitle = 'Histogram Plot')


# ---------- Function to Plot Histogram -------------#
plot_histogram <- function(data, column, xlab, title, fill = "steelblue", color = "white") {
  ggplot(data, aes(x = .data[[column]])) +
    geom_histogram(fill = fill, color = color) +
    labs(
      x = xlab,
      y = "Count",
      title = paste("Distribution of", title),
    ) +
    theme_minimal()
}

# Histogram Plots
p1 <- plot_histogram(uqr_data, 'student_enrollment', 'Student Enrollment', 'Student Enrollment')
p2 <-plot_histogram(uqr_data, 'faculty_salary_avg', 'Average Faculty Salary (USD)', 'Average Faculty Salary')
p3 <-plot_histogram(uqr_data, 'research_funding_million_usd', 'Research Funding (Million USD)', 'Research Funding')
p4 <-plot_histogram(uqr_data, 'student_faculty_ratio', 'Student-Faculty Ratio', 'Student-Faculty Ratio')
p5 <-plot_histogram(uqr_data, 'tuition_fees_usd', 'Tuition Fees (USD)', 'Tuition Fees')
p6 <-plot_histogram(uqr_data, 'university_ranking_score', 'University Ranking Score', 'University Ranking Score')
p7 <-plot_histogram(uqr_data, 'graduation_rate_propotion', 'Graduation Rate Proportion', 'Graduation Rate')
p8 <-plot_histogram(uqr_data, 'employment_rate_propotion', 'Employment Rate Proportion', 'Employment Rate')

p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8 + plot_layout(nrow = 2, ncol = 4)  
ggsave(path = 'outputs/figures',filename = 'normality_test_histogram_plots.png')

# ---------- Function to Plot Density Plot -------------#

plot_density <- function(data, column, xlab, title, alpha = 0.7) {
  ggplot(data, aes(x = .data[[column]])) +
    # Use geom_density for density plots
    geom_density(alpha = alpha) +
    labs(
      x = xlab,
      y = "Density", # Y-axis label for density plots
      title = paste("Density Plot of", title)
    ) +
    theme_minimal()
}

# Density Plots
p1 <- plot_density(uqr_data, 'student_enrollment', 'Student Enrollment', 'Student Enrollment')
p2 <- plot_density(uqr_data, 'faculty_salary_avg', 'Average Faculty Salary (USD)', 'Average Faculty Salary')
p3 <- plot_density(uqr_data, 'research_funding_million_usd', 'Research Funding (Million USD)', 'Research Funding')
p4 <- plot_density(uqr_data, 'student_faculty_ratio', 'Student-Faculty Ratio', 'Student-Faculty Ratio')
p5 <- plot_density(uqr_data, 'tuition_fees_usd', 'Tuition Fees (USD)', 'Tuition Fees')
p6 <- plot_density(uqr_data, 'university_ranking_score', 'University Ranking Score', 'University Ranking Score')
p7 <- plot_density(uqr_data, 'graduation_rate_propotion', 'Graduation Rate Proportion', 'Graduation Rate')
p8 <- plot_density(uqr_data, 'employment_rate_propotion', 'Employment Rate Proportion', 'Employment Rate')

p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8 + plot_layout(nrow = 2, ncol = 4)
ggsave(path = 'outputs/figures',filename = 'density_plots.png')


# --------------- Q-Q Plot ----------------#

plot_qq <- function(data, column, title) {
  x <- data[[column]]
  x <- as.numeric(na.omit(x))
  
  theoretical_quantiles <- qnorm(ppoints(length(x)))
  
  qq_data <- data.frame(
    sample_quantiles = sort(x),
    theoretical_quantiles = theoretical_quantiles
  )

  q_sample <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  q_theoretical <- qnorm(c(0.25, 0.75))
  slope <- diff(q_sample) / diff(q_theoretical)
  intercept <- q_sample[1] - slope * q_theoretical[1]
  
  ggplot(qq_data, aes(x = theoretical_quantiles, y = sample_quantiles)) +
    geom_point(alpha = 0.4) +
    geom_abline(intercept = intercept, slope = slope, color = "red", linetype = "dashed") +
    labs(
      x = "Theoretical Quantiles (Normal)",
      y = "Sample Quantiles",
      title = paste("Q-Q Plot for", title)
    ) +
    theme_minimal()
}

qq_p1 <- plot_qq(uqr_data, 'student_enrollment', 'Student Enrollment')
qq_p2 <- plot_qq(uqr_data, 'faculty_salary_avg', 'Average Faculty Salary')
qq_p3 <- plot_qq(uqr_data, 'research_funding_million_usd', 'Research Funding')
qq_p4 <- plot_qq(uqr_data, 'student_faculty_ratio', 'Student-Faculty Ratio')
qq_p5 <- plot_qq(uqr_data, 'tuition_fees_usd', 'Tuition Fees')
qq_p6 <- plot_qq(uqr_data, 'university_ranking_score', 'University Ranking Score')
qq_p7 <- plot_qq(uqr_data, 'graduation_rate_propotion', 'Graduation Rate Proportion')
qq_p8 <- plot_qq(uqr_data, 'employment_rate_propotion', 'Employment Rate Proportion')

qq_p1 + qq_p2 + qq_p3 + qq_p4 + qq_p5 + qq_p6 + qq_p7 + qq_p8 + plot_layout(nrow = 2, ncol = 4)


# ----------------- Normality Tests using nortest package --------------------#
# https://cran.r-project.org/web/packages/nortest/nortest.pdf

x = uqr_data[['university_ranking_score']]
shapiro.test(x)

variables_to_test <- c(
  'student_enrollment',
  'faculty_salary_avg',
  'research_funding_million_usd',
  'student_faculty_ratio',
  'tuition_fees_usd',
  'university_ranking_score',
  'graduation_rate_propotion',
  'employment_rate_propotion'
)

shapiro_results_df <- data.frame(
  Variable = character(),
  W_Statistic = numeric(),
  P_Value = numeric(),
  stringsAsFactors = FALSE
)

for (var_name in variables_to_test) {
  x <- as.numeric(na.omit(uqr_data[[var_name]]))
    shapiro_result <- shapiro.test(x)
    shapiro_results_df <- rbind(shapiro_results_df, data.frame(
      Variable = var_name,
      W_Statistic = shapiro_result$statistic,
      P_Value = shapiro_result$p.value
    ))
  } 

output_file_name <- "shapiro_test_results.csv"
write.csv(shapiro_results_df, file = output_file_name, row.names = FALSE)
cat(paste("Shapiro-Wilk test results saved to '", output_file_name, "'\n", sep=""))
print(shapiro_results_df)

