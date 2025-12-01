# test hypothesis and calculate CI using a random sample (n=150)
# ==============================================================================

# 1. sampling

library(tidyverse)

df_population <- read_csv("data/insurance_cleaned.csv")

set.seed(42)

sample_data <- df_population %>%
  sample_n(size = 150)

cat("--- Sampling Analysis ---\n")
cat("sample size (n):", nrow(sample_data), "\n")


# 2. hyp testing on sample

# rerun t-test on sample data
sample_t_test <- t.test(charges ~ smoker, data = sample_data, var.equal = FALSE)

cat("\n--- T-Test Results using Sample Data (n=150) ---\n")
print(sample_t_test)

# P-value still very small, confirming the significance of smoking even with limited data
# CI is wider.

# 3. CI for pop mean
# try estimate the true population mean charge using only the sample data

# 1. calc sample statistics
sample_n <- nrow(sample_data)
sample_mean_charges <- mean(sample_data$charges)
sample_sd_charges <- sd(sample_data$charges)

# 2. get critical t-value for 95% CI (alpha=0.05)
# df = n - 1 = 149
t_critical <- qt(p = 0.975, df = sample_n - 1) 

# 3. calc Margin of Error (ME)
standard_error <- sample_sd_charges / sqrt(sample_n)
margin_of_error <- t_critical * standard_error

# 4. calc final CI
lower_bound <- sample_mean_charges - margin_of_error
upper_bound <- sample_mean_charges + margin_of_error

cat("\n--- 95% CI for population Mean Charges (using sample) ---\n")
cat("Sample Mean (x̄):", round(sample_mean_charges, 2), "\n")
cat("Margin of Error (ME):", round(margin_of_error, 2), "\n")
cat("95% CI: [ $", round(lower_bound, 2), " to $", round(upper_bound, 2), " ]\n")

# 5. Check against known population mean
population_mean <- mean(df_population$charges)
cat("True Population Mean (for comparison): $", round(population_mean, 2), "\n")

# if CI [lower, upper] successfully includes the True Population Mean, the inference
# was successful.