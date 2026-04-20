# Data cleaning
data_clean <- data_df

# Clean categorical variables
data_clean <- data_clean %>% 
  mutate(
    customer_id = str_trim(customer_id),
    customer_id = str_to_upper(customer_id),
    region = str_trim(region),
    region = str_to_lower(region),
    smoker = str_trim(smoker),
    smoker = str_to_lower(smoker),
    plan_type = str_trim(plan_type),
    plan_type = str_to_lower(plan_type)
  )

cat_cols <- c("sex", "region", "smoker", "chronic_condition",
              "exercise_level", "plan_type")

checking_inconsistencies_data_clean <- cat_cols %>%
  set_names() %>%
  map(~ sort(unique(data_clean[[.x]])))

print(checking_inconsistencies_data_clean)

# Handle missing values
most_frequent_exercise_level <- names(sort(table(data_clean$exercise_level), decreasing = TRUE))[1]

data_clean <- data_clean %>% 
  mutate(
    bmi = replace_na(bmi, median(bmi, na.rm = TRUE)),
    annual_checkups = replace_na(annual_checkups, median(annual_checkups, na.rm = TRUE)),
    exercise_level = replace_na(exercise_level, most_frequent_exercise_level)
  )

colSums(is.na(data_clean))

# Fix data types
data_clean <- data_clean %>% 
  mutate(
    smoker = as.factor(if_else(smoker == "yes", 1, 0, missing = NA)),
    chronic_condition = as.factor(if_else(chronic_condition == "yes", 1, 0, missing = NA)),
    sex = as.factor(sex),
    region = as.factor(region),
    exercise_level = factor(exercise_level,
                               levels = c("low", "medium", "high"),
                               ordered = TRUE),
    plan_type = factor(plan_type,
                       levels = c("basic", "standard", "premium"),
                       ordered = TRUE),
    age = as.integer(age),
    annual_checkups = as.integer(annual_checkups),
    children = as.integer(children),
    prior_accidents = as.integer(prior_accidents),
    prior_claims = as.integer(prior_claims)
  )
data_clean

# Binary variables like smoker and chronic_condition are encoded as booleans
# rather than categorical since they have only two states. 
# The rest of the categorical variables are converted to factors so R treats 
# them as categorical rather than arbitrary strings. 
# Numeric variables containing int are explicitly cast to integers as 
# fractional values are meaningless in these cases.



# Evaluate if new variables are needed and why. Create the relevant variables:
data_clean <- data_clean %>% 
  mutate(
    age_group = case_when(
      age >= 60 ~ "late adulthood",
      age >= 40 ~ "middle adulthood",
      age >= 18 ~ "young adulthood",
      .default = NA_character_
    ),
    age_group = factor(age_group,
                          levels = c("young adulthood", "middle adulthood", "late adulthood"),
                          ordered = TRUE),
    .after = "age"
  ) %>% 
  mutate(
    bmi_category = case_when(
      bmi <= 18.5 ~ "underweight",
      bmi <= 25   ~ "normal",
      bmi < 30   ~ "overweight",
      bmi >= 30  ~ "obese",
      .default   = NA_character_
    ),
    bmi_category = factor(bmi_category,
                             levels = c("underweight", "normal", "overweight", "obese"),
                             ordered = TRUE),
    .after = bmi
  ) %>% 
  mutate(
    risk_score = prior_accidents + prior_claims
  ) %>% 
  mutate(
    risk_group = case_when(
    risk_score == 0 ~ "no risk",
    risk_score == 1 ~ "low risk",
    risk_score >= 2 ~ "high risk",
    .default   = NA_character_
  ),
  risk_group = factor(risk_group,
                        levels = c("no risk", "low risk", "high risk"),
                        ordered = TRUE),
  .after = prior_claims
)

# Three new variables were created to improve interpretability and capture 
# non-linear patterns:
  # - bmi_category groups continuous BMI values into clinically established 
  # categories (underweight, normal, overweight, obese), making the relationship 
  # between body weight and insurance costs easier to interpret and visualise
  # - age_group similarly discretises age into meaningful life stages 
  # (young adulthood, middle adulthood, late adulthood), since the relationship 
  # between age and health costs is unlikely to be perfectly linear and grouping 
  # helps reveal step-changes in risk
  # - risk_score combines prior_accidents and prior_claims into a single composite 
  # variable representing a customer's overall claims history, under the assumption 
  # that both signals reflect the same underlying dimension of behavioural/health risk.

# write_csv(data_clean, "data/data_clean.csv", col_names = TRUE)