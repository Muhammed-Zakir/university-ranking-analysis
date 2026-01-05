# Numerical vs. Categorical Variables
# Variables vs. Institution Type
ggplot(uqr_data, aes(x = institution_type, y = student_enrollment)) +
  geom_boxplot() +
  labs(x = 'Institution Type', y = 'Student Enrollment', title = 'Student Enrollment by Institute Type') +
  theme_minimal()

plot_boxplot_by_type <- function(data, y_column, y_label, plot_title){
  ggplot(data, aes(x = institution_type, y = .data[[y_column]], fill = institution_type)) +
    geom_boxplot(alpha = 0.7) +
    labs(
      x = 'Institution Type',
      y = y_label,
      title = plot_title
    ) +
    theme_minimal() +
    theme(legend.position = "none")
}

p1 <- plot_boxplot_by_type(uqr_data, 'student_enrollment', 'Student Enrollment', 'Student Enrollment')
p2 <- plot_boxplot_by_type(uqr_data, 'faculty_salary_avg', 'Average Faculty Salary (USD)', 'Average Faculty Salary')
p3 <- plot_boxplot_by_type(uqr_data, 'research_funding_million_usd', 'Research Funding (Million USD)', 'Research Funding')
p4 <- plot_boxplot_by_type(uqr_data, 'student_faculty_ratio', 'Student-Faculty Ratio', 'Student-Faculty Ratio')
p5 <- plot_boxplot_by_type(uqr_data, 'tuition_fees_usd', 'Tuition Fees (USD)', 'Tuition Fees')
p6 <- plot_boxplot_by_type(uqr_data, 'graduation_rate_propotion', 'Graduation Rate Proportion', 'Graduation Rate')
p7 <- plot_boxplot_by_type(uqr_data, 'employment_rate_propotion', 'Employment Rate Proportion', 'Employment Rate')
p8 <- plot_boxplot_by_type(uqr_data, 'university_ranking_score', 'University Ranking Score', 'University Ranking Score')

p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8 + plot_layout(nrow = 2, ncol = 4)
ggsave(path = 'outputs/figures',filename = 'box_pots_by_type.png')


# ------------------------ Scatter Plot --------------------------#

# Scatter plot uni_ranking_score and variables
plot_scatter <- function(data, x_column, x_label, plot_title){
  ggplot(data, aes(x = .data[[x_column]], y = university_ranking_score)) +
    geom_point() +
    geom_smooth(method = "lm", color = "darkred", se = TRUE) +
    labs(
      x = x_label,
      y = 'University Ranking Score',
      title = plot_title
    ) +
    theme_minimal()
}


p1 <- plot_scatter(uqr_data, 'faculty_salary_avg', 'Average Faculty Salary (USD)', 'Average Faculty Salary')
p2 <- plot_scatter(uqr_data, 'research_funding_million_usd', 'Research Funding (Million USD)', 'Research Funding')
p3 <- plot_scatter(uqr_data, 'graduation_rate_propotion', 'Graduation Rate Proportion', 'Graduation Rate')
p4 <- plot_scatter(uqr_data, 'employment_rate_propotion', 'Employment Rate Proportion', 'Employment Rate')
p5 <- plot_scatter(uqr_data, 'student_faculty_ratio', 'Student-Faculty Ratio', 'Student-Faculty Ratio')
p6 <- plot_scatter(uqr_data, 'tuition_fees_usd', 'Tuition Fees (USD)', 'Tuition Fees')
p7 <- plot_scatter(uqr_data, 'student_enrollment', 'Student Enrollment', 'Student Enrollment')
p1
p1 + p2 + p3 + p4 + p5 + p6 + p7 + plot_layout(nrow = 2, ncol = 4)


# ------------------------ Correlation Plot --------------------------#


numeric_cols <- sapply(uqr_data, is.numeric)
uqr_numeric_data <- uqr_data[, numeric_cols]

original_names <- colnames(uqr_numeric_data)
short_names <- c(
  "stdenr", # student_enrollment
  "facsal", # faculty_salary_avg
  "resfun", # research_funding_million_usd
  "stdfac", # student_faculty_ratio
  "tuitfe", # tuition_fees_usd
  "unirnk", # university_ranking_score
  "gradrt", # graduation_rate_propotion
  "emprt"   # employment_rate_propotion
)

name_mapping <- data.frame(
  Short_Code = short_names,
  Original_Column_Name = original_names,
  stringsAsFactors = FALSE
)
colnames(uqr_numeric_data) <- short_names

correlation_matrix <- cor(uqr_numeric_data)

corrplot(correlation_matrix, method = 'number',
         title = "Correlation Matrix (Abbreviated Variables)", addCoef.col ='black', number.cex = 0.8,
         mar = c(0,0,1,0))

corrplot(correlation_matrix, method = 'square', addCoef.col = 'black', tl.pos = 'd',
         cl.pos = 'n', col = COL2('BrBG'), type = 'lower', 
         title = "Correlation Matrix (Abbreviated Variables)", mar = c(0,0,1,0))

corrplot(correlation_matrix, method = 'square', order = 'FPC', type = 'lower', diag = FALSE, 
         title = "Correlation Matrix (Abbreviated Variables)", mar = c(0,0,1,0))
          
print("Column Name Mapping:")
print(name_mapping)
