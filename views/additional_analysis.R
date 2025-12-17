#' View: Interactive Visualizations
#' 
#' Additional visualization and analysis outputs

library(tidyverse)
library(ggplot2)

# --- Load Data ---

data_teste <- readRDS("outputs/data_with_predictions.RDS")
results_regional <- readRDS("outputs/regional_iop_results.RDS")

# --- 1. Regional Analysis Visualization ---

if (nrow(results_regional) > 0) {
  print("Generating regional analysis plots...")
  
  # Gini by region
  p_gini_regional <- ggplot(results_regional, aes(x = reorder(region, -gini), y = gini, fill = region)) +
    geom_col(alpha = 0.7) +
    labs(title = "Gini Index by Region",
         x = "Region (UF)",
         y = "Gini Index") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
  
  # MLD by region
  p_mld_regional <- ggplot(results_regional, aes(x = reorder(region, -mld), y = mld, fill = region)) +
    geom_col(alpha = 0.7) +
    labs(title = "MLD Index by Region",
         x = "Region (UF)",
         y = "Mean Log Deviation") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
  
  # Save regional plots
  png("outputs/regional_analysis.png", width = 1200, height = 500)
  gridExtra::grid.arrange(p_gini_regional, p_mld_regional, nrow = 1, ncol = 2)
  dev.off()
  
  print("Regional analysis plots saved!")
}

# --- 2. Inequality by Circumstances ---

print("Generating inequality decomposition analysis...")

# Calculate inequality measures by each circumstance
inequality_by_sex <- data_teste %>%
  group_by(Sex) %>%
  summarise(
    Circumstance = "Sex",
    Category = Sex,
    n = n(),
    gini = gini.wtd(income_hour_adj, weights),
    mld = mld.wtd(income_hour_adj, weights),
    share_pop = n() / nrow(data_teste),
    mean_income = mean(income_hour_adj),
    .groups = 'drop'
  ) %>%
  select(-Sex)

inequality_by_ethnicity <- data_teste %>%
  group_by(Ethnicity) %>%
  summarise(
    Circumstance = "Ethnicity",
    Category = Ethnicity,
    n = n(),
    gini = gini.wtd(income_hour_adj, weights),
    mld = mld.wtd(income_hour_adj, weights),
    share_pop = n() / nrow(data_teste),
    mean_income = mean(income_hour_adj),
    .groups = 'drop'
  ) %>%
  select(-Ethnicity)

inequality_by_f_educ <- data_teste %>%
  group_by(F_Educ) %>%
  summarise(
    Circumstance = "Father's Education",
    Category = F_Educ,
    n = n(),
    gini = gini.wtd(income_hour_adj, weights),
    mld = mld.wtd(income_hour_adj, weights),
    share_pop = n() / nrow(data_teste),
    mean_income = mean(income_hour_adj),
    .groups = 'drop'
  ) %>%
  select(-F_Educ)

inequality_by_m_educ <- data_teste %>%
  group_by(M_Educ) %>%
  summarise(
    Circumstance = "Mother's Education",
    Category = M_Educ,
    n = n(),
    gini = gini.wtd(income_hour_adj, weights),
    mld = mld.wtd(income_hour_adj, weights),
    share_pop = n() / nrow(data_teste),
    mean_income = mean(income_hour_adj),
    .groups = 'drop'
  ) %>%
  select(-M_Educ)

# Combine all
inequality_summary <- rbind(
  inequality_by_sex,
  inequality_by_ethnicity,
  inequality_by_f_educ,
  inequality_by_m_educ
)

write.csv(inequality_summary, "outputs/inequality_by_circumstances.csv", row.names = FALSE)

print("Inequality decomposition saved!")

# --- 3. Type Distribution (from CTree) ---

if ("types" %in% names(data_teste)) {
  print("Generating type distribution analysis...")
  
  type_dist <- data_teste %>%
    group_by(types) %>%
    summarise(
      n = n(),
      share = n() / nrow(data_teste),
      mean_income = mean(income_hour_adj),
      sd_income = sd(income_hour_adj),
      .groups = 'drop'
    ) %>%
    arrange(desc(mean_income))
  
  write.csv(type_dist, "outputs/type_distribution.csv", row.names = FALSE)
  
  # Plot type distribution
  p_types <- ggplot(type_dist, aes(x = factor(types), y = share, fill = factor(types))) +
    geom_col(alpha = 0.7) +
    labs(title = "Population Share by Type (Terminal Nodes)",
         x = "Type",
         y = "Share of Population") +
    theme_minimal() +
    theme(legend.position = "none")
  
  png("outputs/type_distribution.png", width = 800, height = 600)
  print(p_types)
  dev.off()
  
  print("Type distribution analysis saved!")
}

print("\n===== ADDITIONAL VISUALIZATIONS COMPLETED =====")
