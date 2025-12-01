# EDA and joint probability
# ==============================================================================

# 1. vis packages

if(!require(ggpubr)) install.packages("ggpubr")
if(!require(corrplot)) install.packages("corrplot")
if(!require(ggExtra)) install.packages("ggExtra")
if(!require(viridis)) install.packages("viridis") 
if(!require(scales)) install.packages("scales")

library(tidyverse)
library(ggpubr)    # publication-ready plots
library(corrplot)  # heatmaps
library(ggExtra)   # marginal plots
library(viridis)
library(scales)    # axes formatting

# 2. load

df <- read_csv("data/insurance_cleaned.csv") %>%
  mutate(
    sex = as.factor(sex),
    smoker = as.factor(smoker),
    region = as.factor(region),
    bmi_class = factor(bmi_class, levels = c("Underweight", "Normal", "Overweight", "Obese"))
  )

# 3. univariate analysis

# the density value represents the relative likelihood of a specific observation occurring
# higher density value -> charges around that point are more tightly packed

# density plot with mean line (charges)
plot_dist <- ggplot(df, aes(x = charges)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "lightblue", color = "white") +
  geom_density(alpha = 0.2, fill = "#FF6666") +
  geom_vline(aes(xintercept = mean(charges)), color = "red", linetype = "dashed", linewidth = 1) +
  annotate("text", x = 40000, y = 0.00004, label = paste("Skewness:", round(moments::skewness(df$charges), 2))) +
  
  # formatting axes - scientific notation on y-axis and added units to labels
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE)) + 
  scale_x_continuous(labels = scales::dollar_format()) +
  
  labs(
    title = "Distribution of Insurance Charges",
    subtitle = "Right-skewed distribution indicating non-normality",
    x = "Charges ($)",  
    y = "Density (Prob)"
  ) +
  theme_minimal()

# save
ggsave("plots/01_distribution_charges.png", plot = plot_dist, width = 8, height = 6)


# 4. bivariate analysis

# B. violin plot (charges vs smoker)
# both the raw data distribution (violin) and the summary statistics (boxplot)
plot_violin <- ggplot(df, aes(x = smoker, y = charges, fill = smoker)) +
  # violin extends to min and max values, opacity of geom
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_fill_viridis(discrete = TRUE) +
  scale_y_continuous(labels = scales::dollar_format()) + # dollar format here as well for consistency
  labs(
    title = "Impact of Smoking on Medical Charges", 
    subtitle = "Violin plot showing density; Boxplot showing quartiles",
    y = "Charges ($)", 
    x = "Smoker Status"
  ) +
  theme_pubr() 

ggsave("plots/02_violin_smoker.png", plot = plot_violin, width = 8, height = 6)
print(plot_violin)


# 5. multivariate and joint probability

# C. marginal Plot (bmi vs charges) (while simultaneously displaying the individual distributions of those variables)
# make core scatter plot
p <- ggplot(df, aes(x = bmi, y = charges, color = smoker)) +
  geom_point(alpha = 0.6) +
  scale_color_manual(values = c("#00AFBB", "#E7B800")) +
  scale_y_continuous(labels = scales::dollar_format()) +
  theme_minimal() + 
  theme(legend.position = "bottom") +
  labs(
    title = "Joint Distribution: BMI vs Charges",
    x = "Body Mass Index (BMI)",
    y = "Charges ($)"
  )

# add marginal histograms to the sides
# type = "density" -- smooth density curves instead of histogram or boxplot
# TRUE -- to follow color scheme from base plot p
plot_marginal <- ggMarginal(p, type = "density", groupColour = TRUE, groupFill = TRUE)

# save
png("plots/03_marginal_bmi_charges.png", width = 800, height = 600)
grid::grid.draw(plot_marginal)
dev.off()

# 6. correlation heatmap
# only numeric columns needed for matrix
numeric_df <- df %>% select(age, bmi, children, charges)
# cor() calculates Pearson correlation coefficient (r) for every unique pair of columns
cor_matrix <- cor(numeric_df)

# save
png("plots/04_correlation_heatmap.png", width = 800, height = 800)

# draw matrix
corrplot(cor_matrix, method = "color", 
         type = "upper", # correlation is symmetric
         order = "hclust", 
         addCoef.col = "black", 
         tl.col = "black", tl.srt = 45, 
         col = colorRampPalette(c("blue", "white", "red"))(200),
         title = "Correlation Matrix of Insurance Variables", 
         mar = c(0,0,2,0))

# close the plot
dev.off()

cat("done\n")