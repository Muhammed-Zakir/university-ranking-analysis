install.packages('correlation')
library(correlation)

uqr_data <- read.csv('data/processed/uqr_cleaned.csv')

c1 <- cor_test(uqr_data, "university_ranking_score", "student_enrollment")
c2 <- cor_test(uqr_data, "university_ranking_score", "faculty_salary_avg")
c3 <- cor_test(uqr_data, "university_ranking_score", "research_funding_million_usd")
c4 <- cor_test(uqr_data, "university_ranking_score", "student_faculty_ratio")
c5 <- cor_test(uqr_data, "university_ranking_score", "tuition_fees_usd")
c6 <- cor_test(uqr_data, "university_ranking_score", "graduation_rate_propotion")
c7 <- cor_test(uqr_data, "university_ranking_score", "employment_rate_propotion")

c1 <- cor_test(uqr_data, "university_ranking_score", "student_enrollment", method="spearman")
c2 <- cor_test(uqr_data, "university_ranking_score", "faculty_salary_avg", method="spearman")
c3 <- cor_test(uqr_data, "university_ranking_score", "research_funding_million_usd", method="spearman")
c4 <- cor_test(uqr_data, "university_ranking_score", "student_faculty_ratio", method="spearman")
c5 <- cor_test(uqr_data, "university_ranking_score", "tuition_fees_usd")
c6 <- cor_test(uqr_data, "university_ranking_score", "graduation_rate_propotion")
c7 <- cor_test(uqr_data, "university_ranking_score", "employment_rate_propotion")

library(dplyr)

# Add a new column to each result to indicate the tested variable
c1$variable <- "student_enrollment"
c2$variable <- "faculty_salary_avg"
c3$variable <- "research_funding_million_usd"
c4$variable <- "student_faculty_ratio"
c5$variable <- "tuition_fees_usd"
c6$variable <- "graduation_rate_propotion"
c7$variable <- "employment_rate_propotion"

# Combine all into one table
cor_results_table <- bind_rows(c1, c2, c3, c4, c5, c6, c7)

# View the final table
print(cor_results_table)

library(see)

layers <- visualisation_recipe(c1, labs = list(x = "Univerity Ranking Score"))
layers
plot(layers)

plot(c1,
     show_text = "label",
     point = list(color = "#f44336"),
     text = list(fontface = "bold"),
     show_statistic = FALSE, show_ci = FALSE, stars = TRUE
)


library(ggplot2)

ggplot(
  data = uqr_data,
  mapping = aes(x = faculty_salary_avg, y = university_ranking_score)
) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(method = "lm", color = "darkred", se = TRUE) +
  labs(
    title = "Correlation Between Faculty Salary and University Ranking Score",
    x = "Average Faculty Salary (LKR)",
    y = "University Ranking Score"
  ) +
  theme_minimal()



cor.test(uqr_data, "university_ranking_score", "student_enrollment", method = "spearman")


