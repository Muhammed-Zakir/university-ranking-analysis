uqr_data <- read.csv('data/processed/uqr_cleaned.csv')

#-------------- SLR Model ---------------------#

slr_model <- lm(university_ranking_score ~ faculty_salary_avg, uqr_data)


#---------------- MLR model 1------------------#

mlr_model <- lm(university_ranking_score ~ faculty_salary_avg + research_funding_million_usd + 
                   graduation_rate_propotion + employment_rate_propotion + 
                    student_faculty_ratio, uqr_data)


#-----------------------------------

print(slr_model)
summary(slr_model)

print(mlr_model)
summary(mlr_model)


# -----------------------------------

qqnorm(slr_model$residuals)
qqline(slr_model$residuals)
shapiro.test(slr_model$residuals)
plot(slr_model$residuals)

qqnorm(mlr_model1$residuals)
qqline(mlr_model1$residuals)
shapiro.test(mlr_model1$residuals)
plot(mlr_model1$residuals)









