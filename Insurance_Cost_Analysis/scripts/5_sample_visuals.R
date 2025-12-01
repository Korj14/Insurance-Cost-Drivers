# plots using only the random sample (for comparison)
# ==============================================================================

# 1. sampling

# vis packs
if(!require(ggpubr)) install.packages("ggpubr")
if(!require(corrplot)) install.packages("corrplot")
if(!require(ggExtra)) install.packages("ggExtra")

library(tidyverse)
library(ggpubr)    
library(corrplot)  
library(ggExtra)   

df_population <- read_csv("data/insurance_cleaned.csv")

set.seed(42)

df_sample <- df_population %>%
  sample_n(size = 150) %>%
  mutate(
    # refactorize just for consistency
    smoker = as.factor(smoker),
    bmi_class = factor(bmi_class, levels = c("Underweight", "Normal", "Overweight", "Obese"))
  )

cat("--- Generating Sample Plots (n=150) ---\n")

# 2. univariate analysis for Sample Distribution ---------------------------------

# A. Density Plot with Mean Line (Charges)
plot_dist_sample <- ggplot(df_sample, aes(x = charges)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = "orange", color = "white", alpha = 0.6) +
  geom_density(alpha = 0.3, fill = "orange") +
  geom_vline(aes(xintercept = mean(charges)), color = "red", linetype = "dashed", linewidth = 1) +
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE)) + 
  scale_x_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Sample Distribution of Charges (n=150)",
    subtitle = paste("Sample Mean:", scales::dollar(mean(df_sample$charges))),
    x = "Charges ($)",      
    y = "Density (Prob)"    
  ) +
  theme_minimal()

ggsave("plots/01_distribution_charges_SAMPLE.png", plot = plot_dist_sample, width = 8, height = 6)


# 3. bivariate analysis for Sample Group Comparison ------------------------------

# B. Violin Plot (Charges vs Smoker)
plot_violin_sample <- ggplot(df_sample, aes(x = smoker, y = charges, fill = smoker)) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Sample: Impact of Smoking on Charges (n=150)", 
    subtitle = "Visually compare spread to the population plot (Fig 2)",
    y = "Charges ($)", 
    x = "Smoker Status"
  ) +
  theme_pubr() 

ggsave("plots/02_violin_smoker_SAMPLE.png", plot = plot_violin_sample, width = 8, height = 6)


# 4. multivariate and joint probability (Sample Relations) -----------------------

# C. Marginal Plot (BMI vs Charges)
p_sample <- ggplot(df_sample, aes(x = bmi, y = charges, color = smoker)) +
  geom_point(alpha = 0.8) + # Increased alpha since fewer points
  scale_color_manual(values = c("#00AFBB", "#E7B800")) +
  scale_y_continuous(labels = scales::dollar_format()) +
  theme_minimal() + 
  theme(legend.position = "bottom") +
  labs(
    title = "Sample: Joint Distribution BMI vs Charges (n=150)",
    x = "Body Mass Index (BMI)",
    y = "Charges ($)"
  )

# add marginal histograms to the sides
plot_marginal_sample <- ggMarginal(p_sample, type = "density", groupColour = TRUE, groupFill = TRUE)

png("plots/03_marginal_bmi_charges_SAMPLE.png", width = 800, height = 600)
grid::grid.draw(plot_marginal_sample)
dev.off()

cat("check sample plots in pltos folder")