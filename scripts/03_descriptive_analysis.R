# Introductory analysis

options(ggplot2.discrete.fill = \(...)  scale_fill_brewer(..., palette = "Set2"))
options(ggplot2.discrete.colour = \(...) scale_colour_brewer(..., palette = "Set2"))

#1 Summary stats - general distribution
charges_stats <- data_clean %>%
  summarise(
    mean   = mean(charges),
    median = median(charges),
    sd     = sd(charges),
    min    = min(charges),
    max    = max(charges)
  )
print(charges_stats)

data_clean %>% 
  ggplot(aes(x = charges)) +
  geom_histogram(bins = 40, fill = "#8DA0CBFF", color = "white", linewidth = 0.2, alpha = 0.7) +
  labs(
    title = "How are charges distributed?",
    x = "Charges (USD)",
    y = "Count"
  )

# Insurance charges range from $1204 to $32.559 with a mean of $10.060 and a 
# median of $9124. 
# The distribution is right-skewed with the majority of customers clustered 
# around lower-to-mid cost values and a smaller group of high-cost customers
# that pulls the mean upward. 
# The high-cost tail suggests the presence of a subgroup driving large charges 
# that will be further investigated to spot what characterizes these customers.



#2 Tables - # summary tables that show aggregated statistics in a readable format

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

numeric_stat_summary(data_clean, smoker, charges)
# Smoker has the strongest signal because smokers pay almost double than non smokers

numeric_stat_summary(data_clean, age_group, charges)
# Follows expected pattern as the cost increases with age

numeric_stat_summary(data_clean, sex, charges)
# Little variation

numeric_stat_summary(data_clean, region, charges)
# Little variation

numeric_stat_summary(data_clean, bmi_category, charges)
# Follows expected patter

numeric_stat_summary(data_clean, chronic_condition, charges)
# Customers with chronic conditions have higher average charges

numeric_stat_summary(data_clean, plan_type, charges)
# People with chronic conditions pay more than others

numeric_stat_summary(data_clean, exercise_level, charges)
# The level of exercise is tied to the charges: low exercise means higher charges

numeric_stat_summary(data_clean, risk_group, charges)
# The risk level influences the charges

# Strong differences in smoker, chronic_condition, age_group, bmi_category
# Moderate differences in plan_type and exercise_level
# Weak differences in sex, region


#3 Create plots + interpretation

# Distribution of charges per smoker status
data_clean %>% 
  ggplot(aes(x = smoker, y = charges, fill = smoker)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.4) +
  theme(legend.position = "none") +
  labs(
    title = "Smokers face significantly higher insurance charges",
    x = "Smoker status (0 = No, 1 = Yes)",
    y = "Charges (USD)"
   ) # + 
  # ggsave("img/02_charge_dist_smoker_var.png")

# Distribution of charges per chronic condition status
data_clean %>% 
  ggplot(aes(x = chronic_condition, y = charges, fill = chronic_condition)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.4) +
  scale_fill_manual(values = c("0" = "#8DA0CBFF", "1" = "#E78AC3FF")) +
  theme(legend.position = "none") +
  labs(
    title = "Chronic conditions are associated with higher charges",
    x = "Chronic condition status (0 = No, 1 = Yes)",
    y = "Charges (USD)"
   ) # + 
  # ggsave("img/03_charge_dist_chronic_cond_var.png")

data_clean %>% 
  ggplot(aes(x = exercise_level, y = charges, fill = exercise_level)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.4) +
  theme(legend.position = "none") +
  labs(
    title = "Lower exercise level is associated with higher charges",
    x = "Exercise level",
    y = "Charges (USD)"
  )

# Avg charges per age_group - bar chart with error bars
data_clean %>% 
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

# Avg charges per bmi_category - bar chart with error bars
data_clean %>% 
  group_by(bmi_category) %>%
  summarise(mean = mean(charges), sd = sd(charges)) %>%
  ggplot(aes(x = bmi_category, y = mean, fill = bmi_category)) +
  geom_col() +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2) +
  scale_fill_manual(values = c("underweight" = "#E78AC3FF", "normal" = "#A6D854FF",  "overweight" = "#FFD92FFF", "obese" = "#B3B3B3FF")) +
  theme(legend.position = "none") +
  labs(
    title = "Insurance charges increase steadily with bmi",
    x = "BMI groups",
    y = "Charges (USD)"
  )

# Charges distribution by risk score
data_clean %>% 
  ggplot(aes(x = risk_group, y = charges, fill = risk_group)) +
  geom_boxplot(width = 0.4) +
  theme(legend.position = "none") +
  labs(
    title = "Relatively higher insurance charges with higher risk score",
    x = "Risk score",
    y = "Charges (USD)"
  )

# BMI and charges have a stronger relationship for smokers - scatterplot
data_clean %>%
  ggplot(aes(x = bmi, y = charges, color = smoker)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position = "top") +
  labs(
    title = "The BMI - charges relationship is tronger for smokers",
    x ="BMI",
    y = "Charges",
    color = "Smoker status (0 = No, 1 = Yes)"
  ) 

data_clean %>%
  ggplot(aes(x = bmi, y = charges, color = chronic_condition, )) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  theme(legend.position = "top") +
  labs(
    title = "Chronic conditions do not amplify BMI effect",
    x ="BMI",
    y = "Charges",
    color = "Chronic condition status (0 = No, 1 = Yes)"
  ) 

# Age group and BMI together affect charges - heatmap
data_clean %>%
  group_by(age_group, bmi_category) %>%
  summarise(mean_charges = mean(charges), .groups = "drop") %>%
  ggplot(aes(x = age_group, y = bmi_category, fill = mean_charges)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(
    title = "The BMI - charges relationship is tronger for smokers",
    x ="BMI",
    y = "Charges"
  )


### Check comments and text in each plot
### Add interpretations/summary
### Fill in quardo with results