# Data cleaning
data_clean <- data_df

# Handle missing values
most_frequent_exercise_level <- names(sort(table(data_clean$exercise_level), decreasing = TRUE))[1]

data_clean <- data_clean %>% 
  mutate(
    bmi = replace_na(bmi, median(bmi, na.rm = TRUE)),
    annual_checkups = replace_na(annual_checkups, median(annual_checkups, na.rm = TRUE)),
    exercise_level = replace_na(exercise_level, most_frequent_exercise_level)
  )

colSums(is.na(data_clean))

# Clean categorical variables
data_clean <- data_clean %>% 
  mutate(
    region = str_trim(region),
    region = str_to_lower(region),
    smoker = str_trim(smoker),
    smoker = str_to_lower(smoker),
    plan_type = str_trim(plan_type),
    plan_type = str_to_lower(plan_type)
  )
    
checking_inconsistencies_data_clean <- cat_cols %>%
  set_names() %>%
  map(~ sort(unique(data_clean[[.x]])))

print(checking_inconsistencies_data_clean)

# Fix data types
data_clean <- data_clean %>% 
  mutate(
    smoker = if_else(smoker == "yes", 1, 0, missing = NA),
    chronic_condition = if_else(chronic_condition == "yes", 1, 0, missing = NA)
  )
################### This might not be the right way to convert into booleans
data_clean

# Evaluate if new variables are needed and why. Create the relevant variables:
  # BMI categories
  # risk level variable
  # age groups
  # Combine variables if needed
data_clean <- data_clean %>% 
  mutate(
    age_group = case_when(
      age >= 60 ~ "late adulthood",
      age >= 40 ~ "middle adulthood",
      age >= 18 ~ "young adulthood",
      .default = NA_character_
    ),
    .after = "age"   ################### this is not working properly
  ) %>% 
  mutate(
    bmi_category = case_when(
      bmi < 18.5 ~ "underweight",
      bmi < 25   ~ "normal",
      bmi < 30   ~ "overweight",
      bmi >= 30  ~ "obese",
      .default   = NA_character_
    ),  
    .after = bmi
  ) %>% 
  mutate(
    risk_score = prior_accidents + prior_claims,
    .after = prior_claims
  )
    
  data_clean
  