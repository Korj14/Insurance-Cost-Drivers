# models
# ==============================================================================

# 1. libs/packs
if(!require(fitdistrplus)) install.packages("fitdistrplus") # distribution fitting
if(!require(broom)) install.packages("broom")               # tidy model outputs

library(tidyverse)
library(fitdistrplus)
library(broom)

df <- read_csv("data/insurance_cleaned.csv")

# 2. prob distributions
# A. fit normal dist to BMI (biometric data like BMI usually follows normal
# use Maximum Likelihood Estimation (MLE) to find the best Mean and SD
fit_bmi <- fitdist(df$bmi, "norm")
print("--- BMI normal distribution parameters ---")
print(fit_bmi$estimate) # prints estimated mean and SD

# B. Q-Q plot -- visual proof for BMI normality
# if points lie on the straight line, the data is normal
plot_qq_bmi <- ggplot(df, aes(sample = bmi)) +
  stat_qq(color = "#3366CC", alpha = 0.6) + # data points
  stat_qq_line(color = "red", size = 1) + # line = perfectly distributed
  labs(
    title = "Q-Q Plot: Is BMI Normally Distributed?",
    subtitle = "Points close to red line indicate normality",
    x = "Theoretical Quantiles (expected Z-scores)",
    y = "Sample Quantiles (BMI)"
  ) +
  theme_minimal()

ggsave("plots/05_qq_plot_bmi.png", plot = plot_qq_bmi, width = 6, height = 6)


# 3. statistical inference
# A. hyp testing (Two-Sample t-test)
# research question: do smokers pay significantly more than non-smokers?
# H0: Mean Charges (Smoker) = Mean Charges (Non-Smoker)
# H1: Mean Charges (Smoker) != Mean Charges (Non-Smoker)

# from violin plot, we know spread (variance) of nonsmokers is hi and smokers is low

# var.equal = FALSE bc standard t-test combines the variances of the two groups
# (smoker non-smoker) to get a better estimate of the common variance. but if 
# variances are unequal, pooling them introduces a systematic error, making the
# test unreliable.

t_test_result <- t.test(charges ~ smoker, data = df, var.equal = FALSE)

print("--- Hypothesis Test Results (Smoker vs Non-Smoker) ---")
print(t_test_result)
print("t = 32 is v. large ---> means r very far apart")
print("p value very small, less than alpha (0.05), so reject H0")
print("CI: 95% confident that smokers pay between $22,190 and $25,028 more per year")
print("smokers pay 3.8x more")


# B. CLT simulation
# We know 'Charges' is highly skewed
# CLT: sample means will be normal regardless of population shape (if pop. n >30)

set.seed(123) # reproducibility
sample_means <- c() # empty vector

# take 1000 random samples of size n=50
for (i in 1:1000) {
  sample <- sample(df$charges, size = 50, replace = TRUE)
  sample_means <- c(sample_means, mean(sample))
}
# vector contains 1,000 different average charges, which is the sampling
# distribution of the mean

# convert to data frame for plotting
clt_df <- data.frame(means = sample_means)

# plot sampling distribution
plot_clt <- ggplot(clt_df, aes(x = means)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "lightgreen", color = "white") +
  geom_density(color = "darkgreen", size = 1) +
  labs(
    title = "Demonstration of CLT",
    subtitle = "Distribution of 1,000 Sample Means (n=50) from skewed 'Charges' data. Normality here means we are allowed to use t-test and linear regression",
    x = "Sample Mean of Charges ($)",
    y = "Density"
  ) +
  theme_minimal()

ggsave("plots/06_clt_simulation.png", plot = plot_clt, width = 8, height = 6)


# 4. regression analysis
# A. multiple linear regression model

# Predict charges as a function of age, bmi, ...
model <- lm(charges ~ age + bmi + children + smoker + region, data = df)

print("--- Regression Model Summary ---")
summary(model)

print("model can overestimate by 11,000, underestimate by 30,000")
print("median -1000: model biased to overpredict")
print("for every 1 year increase in age, charges increase by 257.")
print("for every 1 unit increase in BMI, charges increase by 339.")
print("for every additional child in family, charges increase by 474.")
print("being a smoker adds 24,000 to charges, independent of bmi or age")
print("regions comparison is to northeast baseline")
print("residual std error: actual charge within 6,062 of model's prediction")

print("predictor variables in (age, bmi,...) collectively explain 75% of the
      variability in medical charges")
print("nearly identical to multiple R-squared = variables are all valuable factors")
print("tests the null hypothesis that all of the coefficients are zero (i.e. the model 
      useless). The p-value is zero so reject this hypothesis")

# B. diagnostic plots (assumptions check)

png("plots/07_regression_diagnostics.png", width = 1000, height = 1000)
par(mfrow = c(2, 2)) # split view into 2x2 grid

# when plot() applied to fitted linear model, auto generates the 4 standard diagnostic plots in sequence:
# 1. Residuals vs Fitted (Linearity & Homoscedasticity)
# 2. Normal Q-Q (Normality of Residuals)
# 3. Scale-Location
# 4. Residuals vs Leverage
plot(model)

par(mfrow = c(1, 1)) # Reset view
dev.off()

print("1. ")
print("2. centre of plot is straight, deviates on right tail:
      assumption is generally acceptable, but less accurate for predicting extreme costs.")
print("3. line slopes upwards, visually confirms Heteroscedasticity
      the model's error size systematically increases as the predicted charge increases")
cat("4.
-- points outside red line are ppl whose combo of factors
      (e.g. very high BMI + smoker) is pulling the entire regression line toward them
-- hi residual: model made a large error when predicting that observation's charge
      moderate leverage: its combo of age and BMI is common.
      this outlier is not highly influential on the slope of the regression line")

cat("P-values and R-Squared above")