#' Controller: Regional Ex-Ante IOp Analysis
#' 
#' Performs Ex-Ante IOp analysis by geographic regions (UF)

source("models/data_preparation.R")
source("models/functions_exante.R")

# --- Load Processed Data ---

data_path <- "outputs/data_with_predictions.RDS"
data_teste <- readRDS(data_path)

# --- Analyze by Region (UF) ---

print("===== REGIONAL EX-ANTE IOP ANALYSIS =====")

# Get list of unique regions
regions <- unique(data_teste$UF)
regions <- regions[!is.na(regions)]

results_regional <- data.frame()

for (region in regions) {
  
  print(paste0("Analyzing region: ", region))
  
  # Filter data for the region
  region_data <- data_teste %>% filter(UF == region)
  
  if (nrow(region_data) > 0) {
    # Calculate metrics for the region
    region_metrics <- region_data %>%
      summarise(
        region = region,
        n_obs = n(),
        gini = gini.wtd(income_hour_adj, weights),
        mld = mld.wtd(income_hour_adj, weights),
        mean_income = weighted.mean(income_hour_adj, weights),
        median_income = median(income_hour_adj),
        std_income = sd(income_hour_adj)
      )
    
    results_regional <- rbind(results_regional, region_metrics)
  }
}

# --- Display and Save Results ---

print(results_regional)

# Save regional results
saveRDS(results_regional, "outputs/regional_iop_results.RDS")
write.csv(results_regional, "outputs/regional_iop_results.csv", row.names = FALSE)

print("Regional analysis completed!")
