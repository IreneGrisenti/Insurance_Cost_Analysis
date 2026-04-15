# Build a regression model with charges as target

# Chosen predictors to test and motivation:
# smoker and chronic_condition will be included right from the beginning as 
# they showed the strongest signals in the group comparisons. 
# age and bmi will also be included in a second step as they carry relevant 
# information in deciding charges, they are continuous variables and will help 
# the model with a more nuanced prediction. Plus, demographic and physiological 
# factors are known to play an important role in insurance charges.
# A third step will include exercise_levels, risk_score and plan_type as 
# they also showed relevant influence in average 
# charges when comparing relevant subgroups.
# Finally, the descriptive analysis showed interesting synergies 
# (smoker x bmi and chronic_condition x age). For this reason they will 
# be included in the last model to explore their effect on the 
# quality of the predictions.


model_0 <- lm(
  charges ~ smoker, data = data_clean)

summary(model_0)

# The first model is more of a baseline to test how the strongest variable,
# smoker, contributes. The intercept is 8585.9. 
# Being a smoker is associated with an average increase of 7951.3 in charges, 
# compared to non-smokers.  
# The small p-value of the variable gives support to the 
# hypothesis that the relationship between charges and smoker is 
# statistically significant, meaning it is unlikely to be a result of random 
# chance. The large size of the coefficient suggests that this relationship 
# is also practically relevant.

# The model with only smoker as variable explains 46% of the variation in 
# the charges, confirming that it is a strong variable but that clearly 
# other factors (age, bmi, health history, etc.) need to be taken in 
# consideration to understand pricing.
# The residual standard error for this base model is 3373.


summary(data_clean)


model_1 <- lm(
  charges ~ smoker + chronic_condition, data = data_clean)

summary(model_1)

# The second model introduces chronic_condition as predictor
# and the intercept is 7585.1. 
# Compared to non-smokers, being a smoker is associated with an average 
# increase of 7711.2. While compared to customer without chronic condition, 
# the affected group's charges increases of 4290.6.
# 
# This model explains 62% of the variation in the charges while residual 
# is lowered at 2827 compared to the baseline, confirming that health history
# is a relevant variable for the model.


model_2 <- lm(
  charges ~ smoker + chronic_condition + age + bmi, data = data_clean)

summary(model_2)

# The third model includes age and bmi as predictors. 
# The intercept in this case is negative (-129.059), which is reasonable 
# mathematically even if it isn't physically meaningful as age = 0 and 
# bmi = 0 are possible. 
# This model predicts that, for smokers, charges increase of 7747.191, and for 
# customers affected by chronic conditions, the charges increase of 4100.990.
# It is interesting to note that when age increases of 1 year, the model 
# predicts that the charges will increase by 75.919. While when bmi increases 
# of 1 unit, the increase is 164.978. 
# These 4 predictors combined explain 70% of the variation in the 
# charges and lower further the residual at 2550.


model_3 <- lm(
  charges ~ smoker + chronic_condition +  age + bmi + 
    exercise_level + risk_score, data = data_clean)

summary(model_3)

# Model n.4 includes adds exercise_level and risk_score. 
# These variables showed in the previous analysis that they contribute to
# the increase or decrease of charges depending on the observed group.
# The intercept is -55.640. 
# For smokers, charges increase on average of 7399.309; 
# For a customer with chronic condition, charges increase of 3956.242. 
# For each added year, charges will increas by 70.986 and, 
# for each added bmi unit, charges will increas by 154.326. 
# The risk score makes charges rise 974.514 for each increased unit.
# 
# These 2 added variables lift R-squared slightly and the model can now 
# explain 73% of the variation, while the residual is at 2371. 
# The improvement from the previous model is small but useful as the residual
# error keep decreasing and R-squared increasing.


model_4 <- lm(
  charges ~ smoker + chronic_condition +  age + bmi + 
    exercise_level + risk_score + plan_type, 
  data = data_clean)

summary(model_4)

# The forth model includes also plan_type, so all the interesting variables 
# individuated in the exploration phase are used. 
# The improvement is small: the model now explains explains 74% of the variation 
# in the charges and residual 2314.


model_5 <- lm(
     charges ~ smoker + bmi + age + chronic_condition + exercise_level + risk_score + plan_type +
         smoker:bmi + chronic_condition:age, data = data_clean)

summary(model_5)

# Finally, the exploration phase showed synergies between bmi and smoker and 
# between age and chronic_condition. 
# These are included in the model and the improvement is marginal but interesting.
# For every bmi unit increase, smokers pay 187.07 on top of bmi effect 
# which is 128.20. 
# It suggests that the "penalty" for a high BMI is significantly worse if 
# the person also smokes.
# 
# For every added year, customers with chronic condition pay 42.59 on top 
# of age effect which is 59.053. 
# 
# The model explains 75% and the residual is reduced at 2283.


## Model comparison

model_comparison <- tibble(
  model = c(
    "Model 0: smoker",
    "Model 1: + chronic_condition",
    "Model 2: + age + bmi",
    "Model 3: + exercise_level + risk_score",
    "Model 4: + plan_type",
    "Model 5: + smoker:bmi + chronic_condition:age"
  ),
  r_squared = c(
    summary(model_0)$r.squared,
    summary(model_1)$r.squared,
    summary(model_2)$r.squared,
    summary(model_3)$r.squared,
    summary(model_4)$r.squared,
    summary(model_5)$r.squared
  ),
  adjusted_r_squared = c(
    summary(model_0)$adj.r.squared,
    summary(model_1)$adj.r.squared,
    summary(model_2)$adj.r.squared,
    summary(model_3)$adj.r.squared,
    summary(model_4)$adj.r.squared,
    summary(model_5)$adj.r.squared
  ),
  residual_se = c(
    summary(model_0)$sigma,
    summary(model_1)$sigma,
    summary(model_2)$sigma,
    summary(model_3)$sigma,
    summary(model_4)$sigma,
    summary(model_5)$sigma
  )
)
model_comparison


diagnostic <- function(data, model, model_name) {
  data %>%
    mutate(
      fitted_value = fitted(model),
      residual = resid(model),
      model = model_name)
}

model_1_diagnostics <- diagnostic(data_clean, model_1, "Model 1")

model_2_diagnostics <- diagnostic(data_clean, model_2, "Model 2")

model_4_diagnostics <- diagnostic(data_clean, model_4, "Model 4")

model_5_diagnostics <- diagnostic(data_clean, model_5, "Model 5")


# Residual plots
residual_comparison <- bind_rows(
  model_1_diagnostics, 
  model_2_diagnostics, 
  model_4_diagnostics, 
  model_5_diagnostics
  ) %>% 
  ggplot(aes(x = fitted_value, y = residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(
    yintercept = 0, 
    linetype = "dashed", 
    color = "red") +
  facet_wrap(~ model) +
  labs(
    title = "Residuals in different models",
    x = "Predicted charges",
    y = "Residuals"
  )
residual_comparison

# Model 1: the points form four distinct vertical lines because smoker 
# and chronic_condition are both categorical variables, so with only those 
# two predictors the model can only produce few distinct predicted values, 
# one for each combination of categories. Every customer who shares the same 
# profile gets the same prediction, regardless of their actual charges. 
# This is a clear sign that the model is too simple.
# From Model 2 onward, the introduction of continuous variables like 
# age and bmi breaks those columns apart into a cloud. 
# Models 4 and 5 come closest to the roughly circular, 
# symmetric cloud centered on zero which is the ideal shape 
# for the residual plots.
# In all four plots there are a few outliers indicating that there are 
# some customers whose charges the model struggles to predict accurately.


# Real vs predicted charges plots
real_predicted_comparison <- bind_rows(
  model_1_diagnostics, 
  model_2_diagnostics, 
  model_4_diagnostics, 
  model_5_diagnostics
  ) %>% 
  ggplot(aes(x = fitted_value, y = charges)) +
  geom_point(alpha = 0.6) +
  geom_abline(
    slope = 1, 
    intercept = 0, 
    linetype = "dashed", 
    color = "red") +
  facet_wrap(~ model) +
    labs(
      title = "Real chages vs guessed charges",
      x = "Real charges",
      y = "Predicted charges"
    )
real_predicted_comparison

# Most points are concentrated to the lower part of the diagonal, 
# which means that most customers have relatively low charges.
# In Model 1, the same column pattern reappears as the model can only 
# output a few predicted values, so points stack into vertical stripes. 
# From Model 2 onwards the cloud aligns much more neatly along the diagonal. 
# Models 4 and 5 show the tightest alignment, with the cloud narrowing around 
# the line especially in the middle range of charges. However, 
# all models show more scatter at higher charge values (upper-right area), 
# which means the model is less accurate for expensive cases. 


# qq plot for model 5
qq_plot_model_5 <- function() {
  qqnorm(resid(model_5))
  qqline(resid(model_5), col = "red")
}
qq_plot_model_5

# If the residuals followed a normal distribution would fall on the red line, 
# but the plot shows that the tails deviate, especially in the higher section 
# of the plot. This shows that the majority of the observations behaves 
# normally, while a smaller number of customers are predicted poorly.
# The model is still usable even if not perfect.


## Summary
# # Most important factors
# Smoking status and chronic condition are the two strongest predictors of 
# insurance charges. Smoking alone accounts for a substantial portion of 
# the variance (46% in the baseline model) and the presence of a chronic 
# condition adds significant explanatory power on top of it (62% in model 1). 
# These variables do not act in isolation: the interaction terms included in 
# the final model reveal that the cost penalty associated with a high BMI is 
# meaningfully amplified among smokers and that the age-related increase in 
# charges is steeper for customers with a chronic condition. Beyond these 
# primary drivers, exercise level, risk score and plan type also show a 
# measurable association with charges, contributing to a more complete 
# picture of cost variation across customers.
# 
# Conclusion
# Considering that the goal is to evaluate if a regression model could be used 
# as support for future pricing of similar customers,I opted for Model 5 as final 
# model because it is the model with the lowest prediction error which directly 
# translates to better estimates for new customers. 
#
# # Results
# The results are consistent with what would be expected from a real scenario: 
# customers who smoke, carry a chronic condition, are older, or have a 
# higher BMI are all associated with higher charges. The diagnostic plots 
# support this interpretation: the residuals are approximately normally 
# distributed for the majority of observations and the predicted vs. actual 
# charges plot shows that the model tracks the real values reasonably well 
# across most of the data range. Some difficulty remains in predicting 
# charges for high-cost customers, which is visible in the heavier tails 
# of the Q-Q plot and the increased scatter at higher charge values, 
# but the model performs reliably for the bulk of the observations.
# 
# # Limitations 
# The final model explains 75% of the variance in charges, meaning that 25% 
#   of the variation remains unaccounted for. This suggests that relevant 
# variables are missing from the dataset.
# 
# Linear regression assumes that relationships between predictors and the 
# outcome are linear, which may not correspond to reality across the full 
# range of the data.
# 
# The model was also built and evaluated on the same dataset without a 
# formal train-test split, so the reported R² may slightly overestimate 
# how well the model would perform on new, unseen data.

