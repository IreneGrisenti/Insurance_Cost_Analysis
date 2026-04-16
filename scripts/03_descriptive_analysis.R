# Introductory analysis

options(ggplot2.discrete.fill = \(...)  scale_fill_brewer(..., palette = "Set2"))
options(ggplot2.discrete.colour = \(...) scale_colour_brewer(..., palette = "Set2"))

### 1 Summary stats - general distribution
charges_stats <- data_clean %>%
  summarise(
    mean   = mean(charges),
    median = median(charges),
    sd     = sd(charges),
    min    = min(charges),
    max    = max(charges)
  )
print(charges_stats)

# 01 distribution of charges
charges_distr <- data_clean %>% 
  ggplot(aes(x = charges)) +
  geom_histogram(bins = 40, fill = "#8DA0CBFF", color = "white", linewidth = 0.2, alpha = 0.7) +
  labs(
    title = "Insurance charges are right-skewed with a high-cost tail",
    x = "Charges (USD)",
    y = "Count"
  )
charges_distr

# Insurance charges range from $1204 to $32.559 with a mean of $10.060 and a 
# median of $9124. 
# The distribution is right-skewed with the majority of customers clustered 
# around lower-to-mid cost values and a smaller group of high-cost customers
# that pulls the mean upward. 
# The high-cost tail suggests the presence of a subgroup driving large charges 
# that will be further investigated to spot what characterizes these customers.



### 2 Tables to compare groups and describe them

numeric_stat_summary <- function(data, group, stat) {
  data %>% 
    group_by({{group}}) %>% 
    summarise(
      n = n(),
      mean = round(mean({{stat}}, na.rm = TRUE), 2), 
      median = round(median({{stat}}, na.rm = TRUE), 2), 
      sd = round(sd({{stat}}, na.rm = TRUE), 2) 
    ) %>% 
    ungroup()
}

tbl_smoker <- numeric_stat_summary(data_clean, smoker, charges)
# Smokers pay nearly double non-smokers, making smoking
# the strongest differentiator of insurance costs in the dataset.
tbl_smoker

tbl_age <- numeric_stat_summary(data_clean, age_group, charges)
# Mean charges increase across life stages consistent with age-related 
# health deterioration.
tbl_age

tbl_sex <- numeric_stat_summary(data_clean, sex, charges)
# Mean charges are almost identical between females and males
# suggesting sex has no meaningful influence on insurance costs.
tbl_sex

tbl_region <- numeric_stat_summary(data_clean, region, charges)
# Regional differences are very low, indicating geography does not drive cost
# variation.
tbl_region

tbl_bmi_cat <- numeric_stat_summary(data_clean, bmi_category, charges)
# Charges increase steadily from underweight to obese, suggesting a consistent
# positive relationship between BMI and insurance costs.
tbl_bmi_cat

tbl_chronic <- numeric_stat_summary(data_clean, chronic_condition, charges)
# Customers with a chronic condition pay much more than those without,
# making it the second strongest signal after smoking.
tbl_chronic

tbl_plan <- numeric_stat_summary(data_clean, plan_type, charges)
# Charges increase from basic to premium, which likely reflects
# that higher-risk customers self-select into more comprehensive plans.
tbl_plan

tbl_exercise <- numeric_stat_summary(data_clean, exercise_level, charges)
# Mean charges decrease as exercise level increases, suggesting physical activity
# is associated with lower insurance costs.
tbl_exercise

tbl_risk <- numeric_stat_summary(data_clean, risk_group, charges)
# Higher risk scores are associated with higher charges, validating the composite
# variable as a meaningful signal of overall claims risk.
tbl_risk


### 3 Create plots + interpretation

# 02 Distribution of charges per smoker status
charges_distrib_smoker_var <- data_clean %>% 
  ggplot(aes(x = smoker, y = charges, fill = smoker)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.4) +
  theme(legend.position = "none") +
  labs(
    title = "Smokers face significantly higher charges",
    x = "Smoker status (0 = No, 1 = Yes)",
    y = "Charges (USD)"
   )
charges_distrib_smoker_var
# Smokers show a distinctly higher and more spread charge distribution, 
# with a median around $16.000 compared to roughly $8500 for non-smokers. 
# The violin shape for non-smokers is concentrated at lower values while smokers 
# show a wider, more uniform spread, confirming smoking as the dominant cost 
# driver in the dataset.


# 03 Distribution of charges per chronic condition status
charges_distr_chronic <- data_clean %>% 
  ggplot(aes(x = chronic_condition, y = charges, fill = chronic_condition)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.4) +
  scale_fill_manual(values = c("0" = "#8DA0CBFF", "1" = "#E78AC3FF")) +
  theme(legend.position = "none") +
  labs(
    title = "Chronic conditions are associated with higher charges",
    x = "Chronic condition status (0 = No, 1 = Yes)",
    y = "Charges (USD)"
   )
charges_distr_chronic
# Customers with chronic conditions have a median charge approximately $4000 
# higher than those without. The distribution for chronic condition patients 
# is shifted upward with less concentration at low values, 
# suggesting a consistent cost premium rather than a few extreme outliers
# driving the difference.


# 04 Avg charges per age_group
charges_age_group <- data_clean %>% 
  group_by(age_group) %>%
  summarise(mean = mean(charges), sd = sd(charges)) %>%
  ggplot(aes(x = age_group, y = mean, fill = age_group)) +
  geom_col() +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2) +
  scale_fill_brewer(palette = "Set2") +
  theme(legend.position = "none") +
  labs(
    title = "Insurance charges increase steadily with age",
    x = "Age groups",
    y = "Charges (USD)"
  )
charges_age_group
# Mean charges increase steadily from young adulthood to late adulthood. 
# The overlapping error bars indicate substantial within-group variation, 
# meaning age alone does not determine cost but the directional trend is clear
# and consistent.


# 05 Avg charges per bmi_category - bar chart with error bars
charges_bmi_group <- data_clean %>% 
  group_by(bmi_category) %>%
  summarise(mean = mean(charges), sd = sd(charges)) %>%
  ggplot(aes(x = bmi_category, y = mean, fill = bmi_category)) +
  geom_col() +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2) +
  scale_fill_manual(values = c("underweight" = "#E78AC3FF", "normal" = "#A6D854FF",  "overweight" = "#FFD92FFF", "obese" = "#B3B3B3FF")) +
  theme(legend.position = "none") +
  labs(
    title = "Insurance charges increase steadily with BMI",
    x = "BMI groups",
    y = "Charges (USD)"
  )
charges_bmi_group
# Charges rise steadily from underweight to obese. As with age, the wide error 
# bars indicate BMI interacts with other variables.


# 06 Charges distribution by risk score
charges_risk_score <- data_clean %>% 
  ggplot(aes(x = risk_group, y = charges, fill = risk_group)) +
  geom_boxplot(width = 0.4) +
  scale_fill_manual(values = c("no risk" = "#A6D854FF", "low risk" = "#FFD92FFF", "high risk" = "#FC8D62FF")) +
  theme(legend.position = "none") +
  labs(
    title = "Higher risk score is associated with higher charges",
    x = "Risk score",
    y = "Charges (USD)"
  )
charges_risk_score
# The high risk group shows both a higher median and a much wider interquartile 
# range than no risk and low risk groups. 
# This validates risk_score as a meaningful composite variable, 
# though the moderate separation between no risk and low risk suggests the 
# variable has stronger signal at the extremes.


# 07 BMI and charges have a stronger relationship for smokers
charges_bmi_smokers <- data_clean %>%
  ggplot(aes(x = bmi, y = charges, color = smoker)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position = "top") +
  labs(
    title = "BMI amplifies insurance charges more strongly for smokers",
    x ="BMI",
    y = "Charges",
    color = "Smoker status (0 = No, 1 = Yes)"
  ) 
charges_bmi_smokers
# The two regression lines diverge clearly: smokers show a steep positive 
# slope while non-smokers show a much flatter relationship.


# 08 Chronic conditions do not amplify BMI effect
charges_chronic_bmi <- data_clean %>%
  ggplot(aes(x = bmi, y = charges, color = chronic_condition, )) +
  geom_point(alpha = 0.4) +
  scale_color_manual(values = c("0" = "#A6D854FF", "1" = "#E78AC3FF")) +
  geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position = "top") +
  labs(
    title = "Chronic conditions raise baseline charges but don't amplify BMI effect",
    x ="BMI",
    y = "Charges",
    color = "Chronic condition status (0 = No, 1 = Yes)"
  ) 
charges_chronic_bmi
# Unlike the smoker version, the two regression lines for chronic condition 
# status run roughly parallel. This means chronic condition raises baseline 
# costs but does not amplify the BMI effect.

# 09 Chronic conditions amplify age effect
charges_age_chronic <- data_clean %>%
  ggplot(aes(x = age, y = charges, color = chronic_condition)) +
  geom_point(alpha = 0.4) +
  scale_color_manual(values = c("0" = "#8DA0CBFF", "1" = "#FFD92FFF")) +
  geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position = "top") +
  labs(
    title = "Age amplifies insurance charges more strongly for people with chronic conditions",
    x ="Age",
    y = "Charges",
    color = "Chronic condition (0 = No, 1 = Yes)"
  ) 
charges_age_chronic
# The two regression lines diverge clearly: customers with chronic conditions 
# show a steeper positive slope compared to the other group.


## Summary
# The summary tables reveal clear variation in insurance charges across several 
# groups, highlighting relevand variables to further investigate:
#   - Smoker status produces the largest difference in mean charges. Smokers pay 
# nearly double non-smokers making it the most important variable to investigate 
# further. Smoker status influences also the relationship between age and charges.
# - Customers with a chronic condition pay 52% more on average than those 
# without, establishing it as the second strongest signal. Chronic condition 
# status influences also the relationship between BMI and charges.
# - Age group and BMI category both show consistent patterns, where charges 
# increase steadily as age and BMI rise. 
# - Exercise level follows the opposite direction, with lower activity 
# associated with higher charges.
# - Plan type shows moderate differences. 
# - Sex and region show negligible variation across groups, with mean 
# differences of less than $500, suggesting these variables are unlikely to 
# contribute meaningfully to a regression model.
# Overall the descriptive analysis points to smoker status, chronic condition, 
# age and BMI as the primary drivers of insurance cost variation and these will 
# form the core predictors in the regression model in the following step.


## Saving plots
# ggsave("img/01_charges_distr.png", charges_distr, width = 8, height = 5)
# ggsave("img/02_charges_distrib_smoker_var.png", charges_distrib_smoker_var, width = 5, height = 5)
# ggsave("img/03_charges_distr_chronic.png", charge_distr_chronic, width = 5, height = 5)
# ggsave("img/04_charges_age_group.png", charges_age_group, width = 7, height = 5)
# ggsave("img/05_charges_bmi_group.png", charges_bmi_group, width = 7, height = 5)
# ggsave("img/06_charges_risk_score.png", charges_risk_score, width = 7, height = 5)
# ggsave("img/07_charges_bmi_smokers.png", charges_bmi_smokers, width = 7, height = 5)
# ggsave("img/08_charges_chronic_bmi.png", charges_chronic_bmi, width = 7, height = 5)
# ggsave("img/09_charges_age_chronic.png", charges_age_chronic, width = 7, height = 5)
