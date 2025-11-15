install.packages(c("dplyr", "tidyr", "ggplot2"))
library(ggplot2)
melanoma_data <- read.csv("C:/Users/lod19/iCloudDrive/Desktop/Studies & Professiona/Msc/8) Statistics/melanoma.csv")
str(melanoma_data)
summary(melanoma_data)



# Histogram with density plot overlay
# Calculate median survival time
# Histogram faceted by Sex
# Histogram colored by Patient Status
# Calculate key statistics
mean_time <- mean(melanoma_data$time)
sd_time <- sd(melanoma_data$time)

# Calculate median survival time
median_time <- median(melanoma_data$time)

# Histogram for Patient Status with Median Line
ggplot(melanoma_data, aes(x = time, fill = factor(status))) +
  geom_histogram(binwidth = 100, color = "white", alpha = 0.8, position = "identity") +
  geom_vline(aes(xintercept = median_time), color = "red", linetype = "dashed", size = 1) + 
  annotate("text", x = median_time + 150, y = 12, label = paste("Median:", round(median_time)), color = "black") +
  scale_fill_manual(values = c("#f8766d", "#00ba38", "#619cff"), labels = c("Died from Melanoma", "Alive", "Died from Other Causes")) +
  labs(title = "Distribution of Survival Time by Patient Status", x = "Survival Time (days)", y = "Count", fill = "Patient Status") +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text = element_text(color = "#333333"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom", 
    legend.title = element_text(face = "bold")
  ) +
  ylim(0, 16)

# Histogram with density plot overlay
# Calculate median survival time
median_time <- median(melanoma_data$time)



ggplot(melanoma_data, aes(x = factor(sex), y = time, fill = factor(sex))) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("#ffcc99", "#66b3ff"), labels = c("Female", "Male")) +
  labs(title = "Survival Time by Sex", x = "Sex", y = "Survival Time (days)") +
  theme_minimal()


ggplot(melanoma_data, aes(x = factor(sex), y = thickness, fill = factor(sex))) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("#ffcc99", "#66b3ff"), labels = c("Female", "Male")) +
  labs(title = "Tumor Thickness by Sex", x = "Sex", y = "Tumour Thickness (mm)") +
  theme_minimal()



# Load necessary library
library(ggplot2)

# Function to create aesthetically pleasing QQ-plot
create_qq_plot <- function(data, variable, var_label) {
  ggplot(data, aes(sample = !!sym(variable))) +
    stat_qq(color = "#69b3a2", size = 2) +  # Use a visually appealing color for the points
    stat_qq_line(color = "red", linetype = "dashed", size = 1) +  # Add a red dashed line for the QQ reference
    labs(title = paste("QQ-Plot of", var_label),
         x = "Theoretical Quantiles",
         y = "Sample Quantiles") +
    theme_minimal(base_size = 15) +  # Use a minimal theme for a clean look
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "#333333")
    )
}

# Generate QQ-plots for Time, Thickness, and Age
qq_plot_time <- create_qq_plot(melanoma_data, "time", "Survival Time")
qq_plot_thickness <- create_qq_plot(melanoma_data, "thickness", "Tumor Thickness")
qq_plot_age <- create_qq_plot(melanoma_data, "age", "Age")

# Print the plots
print(qq_plot_time)
print(qq_plot_thickness)
print(qq_plot_age)



