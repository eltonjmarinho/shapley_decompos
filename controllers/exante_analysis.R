#' Controller: Ex-Ante IOp Analysis
#' 
#' Main controller that orchestrates the analysis workflow
#' Loads data, prepares it, trains models, and generates results

# Do not clear the global environment here to keep flags passed by run_analysis.R

# --- Load Required Packages and Functions ---

# Packages
library(tidyverse)
library(haven)
library(dineq)
library(vroom)
library(expss)
library(caret)
library(partykit)
library(gtsummary)
library(gt)

# Source model functions
source("models/data_preparation.R")
source("models/functions_exante.R")

# --- Load and Prepare Data ---

# Define data file path (adjust as needed)
data_path <- "data/PNAD2014.RDS"

# Load raw data
pnad_data <- load_data(data_path)

# Prepare data
data <- prepare_exante_data(pnad_data)

# Create test dataset
data_teste <- create_test_dataset(data)

# --- Model Specification ---

model <- income_hour_adj ~ Sex + Ethnicity + F_Educ + M_Educ + UF

# --- CONDITIONAL TREE (CTree) ---

print("===== CONDITIONAL TREE ANALYSIS =====")

set.seed(2)

# Cross-validation setup
cv5 <- trainControl(method = "cv", number = 5, verboseIter = FALSE)

# Grid for tuning
grid_tr <- expand.grid(mincriterion = 0.95)

# Tune the tree
tune_ctree <- tune_tree(model = model, 
                        cv = cv5, 
                        grid = grid_tr,
                        data = data_teste)

# Get the tree
tree <- get_tree(model = model, 
                 data = data_teste,
                 mincri = tune_ctree[["mincriterion"]])

# Predict terminal nodes
data_teste$types <- predict(tree, type = "node")

# Calculate weighted means by types
data_teste <- data_teste %>%
  group_by(types) %>%
  mutate(y_tilde = weighted.mean(income_hour_adj, weights)) %>%
  ungroup()

# Calculate IOp metrics
iop_ctree <- data_teste %>%
  reframe(
    model = "Conditional Tree",
    n_types = length(unique(types)),
    gini = gini.wtd(y_tilde, weights),
    mld = mld.wtd(y_tilde, weights),
    rmse = as.numeric(tune_ctree[["RMSE"]])
  )

print(iop_ctree)

# --- CONDITIONAL FOREST (CForest) ---

print("===== CONDITIONAL FOREST ANALYSIS =====")

set.seed(3)

# Cross-validation setup
cv3 <- trainControl(method = "cv", number = 3, verboseIter = FALSE)

# Grid for tuning
grid_forest <- expand.grid(mtry = seq(1, 5, 1))

# Tune the forest
tune_forest_result <- tune_forest(model = model,
                                  data = data_teste,
                                  cv = cv3,
                                  grid = grid_forest,
                                  ntree = 50,
                                  mincri = 0)

# Get the forest
forest <- get_forest(model = model,
                     data = data_teste,
                     ntree = 5,
                     mtry = tune_forest_result[["mtry"]],
                     mincri = 0)

# Predict income using random forest
data_teste$index <- sample(1:10, dim(data_teste)[1], replace = TRUE)
data_teste$y_tilde_rf <- NA

for (ind in 1:10) {
  data_teste$y_tilde_rf[data_teste$index == ind] <- 
    predict(forest, newdata = data_teste[data_teste$index == ind, ])
  print(paste0("Random Forest prediction: ", ind, " of 10 folds."))
}

# Calculate IOp metrics for Random Forest
iop_forest <- data_teste %>%
  reframe(
    model = "Conditional Forest",
    n_types = NA,
    gini = gini.wtd(y_tilde_rf, weights),
    mld = mld.wtd(y_tilde_rf, weights),
    rmse = as.numeric(tune_forest_result[["RMSE"]])
  )

print(iop_forest)

# --- Combine Results ---

results_iop <- rbind(iop_ctree, iop_forest)

print("===== SUMMARY OF EX-ANTE IOP RESULTS =====")
print(results_iop)

# --- Overall Inequality Metrics ---

gini_overall <- gini.wtd(data_teste$income_hour_adj, data_teste$weights)
mld_overall <- mean(log(mean(data_teste$income_hour_adj) / data_teste$income_hour_adj))

print(paste0("Overall Gini: ", round(gini_overall, 4)))
print(paste0("Overall MLD: ", round(mld_overall, 4)))

# --- Save Results ---

# Save IOP results
saveRDS(results_iop, "outputs/iop_results.RDS")
write.csv(results_iop, "outputs/iop_results.csv", row.names = FALSE)

# Save processed data with predictions
saveRDS(data_teste, "outputs/data_with_predictions.RDS")

# Save models
saveRDS(tree, "outputs/ctree_model.RDS")
saveRDS(forest, "outputs/cforest_model.RDS")

print("Analysis completed! Results saved to outputs/")
