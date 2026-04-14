# Build a regression model with charges as target

# Choosen predictors to test
    # - smoker
    # - chronic_condition
    # - age 
    # - bmi
    # - exercise levels
    # - risk score
    # - plan_type
    # - synergyes smoker:bmi + chronic_condition:age
# Motivate the choices


model_0 <- lm(
  charges ~ smoker, data = data_clean)

summary(model_0)

# When smoker is 0, the price is 8585.9
# When smoker is 1, the price according to the model increases of 7951.3 
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and smoker is not only random.
# Sambandet är tydligt.
# R-squared: the model explains 46% of the variation in the charges 
# Smoker is not the only explanation
# Residual 3373


model_1 <- lm(
  charges ~ smoker + chronic_condition, data = data_clean)

summary(model_1)

# When smoker and chriónic are 0, the price is 7585.1
# When smoker is 1, the price according to the model increases of 7711.2
# When chronic is 1, the price according to the model increases of 4290.6
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and smoker and chronic is not only random.
# Sambandet är tydligt.
# R-squared: the model explains 62% of the variation in the charges 
# Smoker and chronic are not the only explanations
# residual 2827

model_2 <- lm(
  charges ~ smoker + chronic_condition + age + bmi, data = data_clean)

summary(model_2)

# When variables are 0, the price is  -129.059???
# When smoker is 1, the price according to the model increases of 7747.191
# When chronic is 1, the price according to the model increases of 4100.990
# When age increases of 1, the model thinks the charges will increas by 75.919
# When bmi increases of 1, the model thinks the charges will increas by 164.978  
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and thvariables is not only random.
# Sambandet är tydligt.
# R-squared: the model explains 70% of the variation in the charges 
# these variables are not the only explanations
# residual 2550


model_3 <- lm(
  charges ~ smoker + chronic_condition +  age + bmi + 
    exercise_level + risk_score, data = data_clean)

summary(model_3)

# When variables are 0, the price is  -55.640???
# When smoker is 1, the price according to the model increases of 7399.309
# When chronic is 1, the price according to the model increases of 3956.242
# When age increases of 1, the model thinks the charges will increas by 70.986
# When bmi increases of 1, the model thinks the charges will increas by 154.326
# risk score - 974.514
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and thvariables is not only random.
# Sambandet är tydligt (except for exercise level).
# R-squared: the model explains 73% of the variation in the charges 
# these variables are not the only explanations
# residual 2371
# very small improvement from model 2


model_4 <- lm(
  charges ~ smoker + chronic_condition +  age + bmi + 
    exercise_level + risk_score + plan_type, 
  data = data_clean)

summary(model_4)

# When variables are 0, the price is  36.079
# When smoker is 1, the price according to the model increases of 7421.246 (increases compared to model 3)
# When chronic is 1, the price according to the model increases of 3809.106
# When age increases of 1, the model thinks the charges will increas by 69.533
# When bmi increases of 1, the model thinks the charges will increas by 158.854
# risk score - 964.424
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and thvariables is not only random.
# Sambandet är tydligt (except for exercise level).
# R-squared: the model explains 74% of the variation in the charges 
# these variables are not the only explanations
# residual 2314
# very small improvement from model 3

model_5 <- lm(
     charges ~ smoker + bmi + age + chronic_condition + exercise_level + risk_score + plan_type +
         smoker:bmi + chronic_condition:age, data = data_clean)

summary(model_5)

# When variables are 0, the price is  898.75 - big jump from model 4
# When smoker is 1, the price according to the model increases of 2333.55 (much lower)
# When chronic is 1, the price according to the model increases of 3842.25
# When age increases of 1, the model thinks the charges will increas by 69.19
# When bmi increases of 1, the model thinks the charges will increas by 128.20
# risk score - 957.76
# for every bmi unit increas, smokers pay 187.07 on top of bmi effect
# Super small p-value which gives statistical support ov the hypothsis that 
# the relationship between charges and thvariables is not only random.
# Sambandet är tydligt (except for exercise level).
# R-squared: the model explains 74% of the variation in the charges 
# these variables are not the only explanations
# residual 2314
# very small improvement from model 3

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



## ----


# More spridning towards the higher charges, so it seems like the modelmakes
# bigger mistakes when the charges are higher
# the
# it shows the model works fine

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

bind_rows(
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

bind_rows(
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

par(mfrow = c(1, 2))

qqnorm(resid(model_4), main = "Model 4")
qqline(resid(model_4), col = "red")

qqnorm(resid(model_5), main = "Model 5")
qqline(resid(model_5), col = "red")


# svansarna: punkterna avviker tydlight
# some extreme residuals pull which means it is not normally distributed?
# i residuali non hanno una distribuzione normale, soprattutto agli estremi

# usable but not perfect



# Interpret result:
# What variables seem to be most relevant
# Is the result reasonable
# What limits does the model have