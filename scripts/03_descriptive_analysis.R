# Introductory analysis

palette <- c("#151E3F", "#FF82A9", "#5899E2", "#5DA271", "#A9F0D1")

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
  geom_histogram(bins = 40, fill = "#5899E2", color = "white", linewidth = 0.2) +
  labs(
    title = "How are charges distributed?",
    x = "Charges (USD)",
    y = "Count"
  ) +
  ggsave("img/01_charge_dist.png")

# Insurance charges range from $1204 to $32.559 with a mean of $10.060 and a 
# median of $9124. 
# The distribution is right-skewed with the majority of customers clustered 
# around lower-to-mid cost values and a smaller group of high-cost customers
# that pulls the mean upward. 
# The high-cost tail suggests the presence of a subgroup driving large charges 
# that will be further investigated to spot what characterise these customers.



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
# The charges increase with the bmi category

numeric_stat_summary(data_clean, plan_type, charges)
# People with chronic conditions pay more than others


# Strong differences in smoker, chronic_condition, age_group, bmi_category
# Moderate differences in plan type
# Weak differences in sex, region


#3 Create plots + interpretation for each - at least 4 in order to understand

  # what variables seem interesting to look into: 
# smoker - boxplot
# chronic_condition - boxplot
# age_group - boxplot
# bmi_category - boxplot

  # are there clear differences among groups?
