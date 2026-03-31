library(tidyverse)


# Load data
data_df <- read_csv("data/insurance_costs.csv")


# Check size and structure
View(data_df)

dim(data_df) # 1100 x 14

str(data_df)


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
colSums(is.na(data_df))

# bmi - 28
# exercise_level - 22
# annual_checkups - 20


# Check inconsistency in the data
sapply(data_df, class)

# Features to turn into booleans:
  # sex
  # smoker
  # chronic_condition


unique(data_df$region) # some values are repeated due to mismatch in low/upper case

unique(data_df$exercise_level)

unique(data_df$plan_type) # some values are repeated due to mismatch in low/upper case


# Duplicates in the customer id?
sum(duplicated(data_df$customer_id))












