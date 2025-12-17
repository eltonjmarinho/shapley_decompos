#' View: Generate Reports and Visualizations
#' 
#' Creates visualizations and summary reports for Ex-Ante IOp analysis

library(tidyverse)
library(ggplot2)
library(gridExtra)
library(knitr)

# --- Load Data and Results ---

data_teste <- readRDS("outputs/data_with_predictions.RDS")
results_iop <- readRDS("outputs/iop_results.RDS")
tree_model <- readRDS("outputs/ctree_model.RDS")

# --- 1. Plot Decision Tree ---

print("Generating tree visualization...")

png("outputs/tree_visualization.png", width = 1200, height = 800)

plot(tree_model, 
     main = "Conditional Inference Tree - Ex-Ante IOp Analysis (Brazil)", 
     gp = gpar(fontsize = 10))

dev.off()

print("Tree visualization saved!")

# --- 2. Income Distribution by Circumstances ---

print("Generating income distribution plots...")

# By Sex
p_sex <- ggplot(data_teste, aes(x = Sex, y = income_hour_adj, fill = Sex)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Income Distribution by Sex",
       x = "Sex",
       y = "Adjusted Hourly Income") +
  theme_minimal() +
  theme(legend.position = "none")

# By Ethnicity
p_ethnicity <- ggplot(data_teste, aes(x = Ethnicity, y = income_hour_adj, fill = Ethnicity)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Income Distribution by Ethnicity",
       x = "Ethnicity",
       y = "Adjusted Hourly Income") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# By Father's Education
p_f_educ <- ggplot(data_teste, aes(x = F_Educ, y = income_hour_adj, fill = F_Educ)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Income Distribution by Father's Education",
       x = "Father's Education Level",
       y = "Adjusted Hourly Income") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# By Mother's Education
p_m_educ <- ggplot(data_teste, aes(x = M_Educ, y = income_hour_adj, fill = M_Educ)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Income Distribution by Mother's Education",
       x = "Mother's Education Level",
       y = "Adjusted Hourly Income") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# Combine plots
png("outputs/income_distributions.png", width = 1200, height = 800)
gridExtra::grid.arrange(p_sex, p_ethnicity, p_f_educ, p_m_educ, nrow = 2, ncol = 2)
dev.off()

print("Income distribution plots saved!")

# --- 3. IOP Results Summary Table ---

print("Generating summary statistics...")

# Summary by circumstances
summary_circumstances <- data_teste %>%
  group_by(Sex, Ethnicity, F_Educ, M_Educ) %>%
  summarise(
    n = n(),
    mean_income = mean(income_hour_adj, na.rm = TRUE),
    median_income = median(income_hour_adj, na.rm = TRUE),
    sd_income = sd(income_hour_adj, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  filter(n > 0)  # Remove empty groups

write.csv(summary_circumstances, "outputs/summary_by_circumstances.csv", row.names = FALSE)

print("Summary statistics saved!")

# --- 4. Descriptive Statistics Table ---

descriptive_stats <- data.frame(
  Variable = c("Age", "Income (hourly)", "Income (adjusted hourly)"),
  Mean = c(
    round(mean(data_teste$age, na.rm = TRUE), 2),
    round(mean(data_teste$income_hour, na.rm = TRUE), 2),
    round(mean(data_teste$income_hour_adj, na.rm = TRUE), 2)
  ),
  Median = c(
    round(median(data_teste$age, na.rm = TRUE), 2),
    round(median(data_teste$income_hour, na.rm = TRUE), 2),
    round(median(data_teste$income_hour_adj, na.rm = TRUE), 2)
  ),
  SD = c(
    round(sd(data_teste$age, na.rm = TRUE), 2),
    round(sd(data_teste$income_hour, na.rm = TRUE), 2),
    round(sd(data_teste$income_hour_adj, na.rm = TRUE), 2)
  ),
  Min = c(
    round(min(data_teste$age, na.rm = TRUE), 2),
    round(min(data_teste$income_hour, na.rm = TRUE), 2),
    round(min(data_teste$income_hour_adj, na.rm = TRUE), 2)
  ),
  Max = c(
    round(max(data_teste$age, na.rm = TRUE), 2),
    round(max(data_teste$income_hour, na.rm = TRUE), 2),
    round(max(data_teste$income_hour_adj, na.rm = TRUE), 2)
  )
)

write.csv(descriptive_stats, "outputs/descriptive_statistics.csv", row.names = FALSE)

print("Descriptive statistics table saved!")

# --- 5. IOP Results Summary ---

print("IOP Results Summary:")
print(results_iop)

write.csv(results_iop, "outputs/iop_summary.csv", row.names = FALSE)

print("\n===== ALL VISUALIZATIONS GENERATED SUCCESSFULLY =====")
print("Output files saved in: outputs/")
