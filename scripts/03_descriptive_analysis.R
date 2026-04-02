# Introductory analysis
data_stats <- read_csv("data/data_clean.csv")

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

data_stats %>% 
  ggplot(aes(x = charges)) +
  geom_histogram(bins = 40, fill = "#5899E2", color = "white", linewidth = 0.2) +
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
# that will be further investigated to spot what characterise these customers.



#2 Tables - # summary tables that show aggregated statistics in a readable format

aggregate(charges ~ age_group, data_stats, mean)
# show group differences numerically before you show them visually

# age_group, sex, region, bmi_category, plan_type, smoker, chronic_condition
# based on this, choosing the plots


#3 Create plots + interpretation for each - at least 4 in order to understand

  # what variables seem interesting to look into

  # are there clear differences among groups?
      # i can make scatterplots showing 2 variables and colour them with a third
      # boxplots
