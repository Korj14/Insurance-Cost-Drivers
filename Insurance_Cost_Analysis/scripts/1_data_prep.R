
# load, clean, transform
# ==============================================================================

# 1. libraries

library(tidyverse)  # DS tools
library(skimr)      # console summaries

# 2. data

raw_data <- read_csv("data/insurance.csv")
cat("rows loaded:", nrow(raw_data), "\n")

# 3. cleaning

# duplicates
clean_df <- raw_data %>% 
  distinct() 
cat("rows after removing duplicates:", nrow(clean_df), "\n")

# missing values
missing_count <- sum(is.na(clean_df))
cat("total missing values found:", missing_count, "\n")


# 4. feature engineering

processed_df <- clean_df %>%
  # modify existing columns
  # all transformations in mutate fn applied sequentially
  mutate(
    # conv to categorical data for ggplot2
    sex = as.factor(sex),
    smoker = as.factor(smoker),
    region = as.factor(region),
    
    # create bmi classes
    # for vis later
    bmi_class = case_when(
      bmi < 18.5 ~ "Underweight",
      bmi >= 18.5 & bmi < 25 ~ "Normal",
      bmi >= 25 & bmi < 30 ~ "Overweight",
      bmi >= 30 ~ "Obese"
    ),
    # order logically not alphabetically
    bmi_class = factor(bmi_class, levels = c("Underweight", "Normal", "Overweight", "Obese"))
  )

# 5. exp

# columns run down, data values across
glimpse(processed_df)

# better than summary()
skim(processed_df)

# 6. save
write_csv(processed_df, "data/insurance_cleaned.csv")