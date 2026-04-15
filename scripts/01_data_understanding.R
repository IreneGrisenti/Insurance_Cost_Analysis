library(tidyverse)


# Load data
data_df <- read_csv("data/insurance_costs.csv")


# Check size and structure
# View(data_df)

dim(data_df) # 1100 x 14


# Description of the available variables
glimpse(data_df)

# customer_id - the id for each policyholder
# age - the age of the policyholder in years
# sex - the gender of the policyholder
# region - the geographical region where the policyholder lives
# bmi - body mass index of the policyholder
# children - the total number of children the policyholder has
# smoker - indicates whether the policyholder is a smoker or non-smoker 
# chronic_condition - whether the policyholder has any diagnosed chronic illnesses
# exercise_level - self-reported level of physical activity
# plan_type - the type of insurance plan chosen
# prior_accidents - number of prior accidents involving the policyholder
# prior_claims - number of insurance claims made by the policyholder before
# annual_checkups - whether the policyholder has undergone regular health checkups
# charges - the total cost charged for insurance


# Missing values overview
missing_summary <- data_df %>% 
  summarise(across(everything(), ~ sum(is.na(.)))) %>% 
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing") %>% 
  mutate(pct_missing = round(n_missing / nrow(data_df) * 100, 1)) %>% 
  filter(n_missing > 0)

print(missing_summary)

# bmi - 28 | 2,54%
# exercise_level - 22 | 2%
# annual_checkups - 20 | 1,81%


# Check inconsistency in the data
sapply(data_df, class)

# Features to turn into booleans:
  # sex
  # smoker
  # chronic_condition

numeric_summary <- summary(data_df[c("age", "bmi", "children", "prior_accidents", 
                  "prior_claims", "charges")])

print(numeric_summary)


cat_cols <- c("sex", "region", "smoker", "chronic_condition",
              "exercise_level", "plan_type")

checking_inconsistencies <- cat_cols %>%
  set_names() %>% # there is no argument, so it uses the vector's values as names
  map(~ sort(unique(data_df[[.x]])))

print(checking_inconsistencies) # values in region, smoker, plan_type are repeated due to mismatch in low/upper case


# Duplicates in the customer id?
sum(duplicated(data_df$customer_id))










