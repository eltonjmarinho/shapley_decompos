# Shapley Decomposition Analysis
# Purpose: Perform Shapley value decomposition for IOp components
# Author: Modified for MVC Structure

# Load required functions
source("models/functions_exante.R")
source("models/functions_expost.R")
source("models/functions_shapley.R")

# --- Shapley Analysis ---

perform_shapley_analysis <- function(data, model, circumstances, 
                                    method = "ctree", ntree = 5, 
                                    mincri = 0.5, minbu = 100,
                                    resample = 0.7) {
  
  print("=" %+% "Initiating Shapley Decomposition Analysis" %+% "=")
  
  # Ensure data has weights
  if (!("weights" %in% names(data))) {
    data$weights <- 1
  }
  
  # Run Shapley decomposition
  shapley_results <- shapley(
    data = data,
    model = model,
    vars = circumstances,
    type = method,
    ntree = ntree,
    wts = "weights",
    mincri = mincri,
    minbu = minbu,
    resample = resample,
    depname = "income_hour_adj",
    rel.ineq = TRUE
  )
  
  return(shapley_results)
}

## use centralized `format_shapley_results()` available in `models/functions_shapley.R`

# Function to concatenate strings with +
`%+%` <- function(x, y) {
  paste0(x, y)
}
