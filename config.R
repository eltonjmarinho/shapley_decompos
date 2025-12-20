#' Configuration File for Ex-Ante IOp Analysis
#' 
#' Define project-wide settings and parameters

# ============================================
# DATA SETTINGS
# ============================================

# Path to raw data file
DATA_PATH <- "data/PNAD2014.RDS"

# ============================================
# MODEL PARAMETERS
# ============================================

# Random seed for reproducibility
SEED <- 2

# --- Conditional Tree Parameters ---

# Cross-validation folds for CTree
CV_FOLDS_CTREE <- 5

# CTree mincriterion values to test
CTREE_MINCRITERION <- 0.95

# Minimum bucket size (minimum observations in terminal nodes)
CTREE_MINBUCKET <- 50

# --- Conditional Forest Parameters ---

# Cross-validation folds for CForest
CV_FOLDS_CFOREST <- 3

# Number of trees in forest
CFOREST_NTREE <- 5

# Number of random features to consider at each split
CFOREST_MTRY_GRID <- seq(1, 5, 1)

# Minimum bucket size for forest
CFOREST_MINBUCKET <- 10

# Number of folds for out-of-bag forest predictions
FOREST_PREDICTION_FOLDS <- 10

# ============================================
# OUTPUT SETTINGS
# ============================================

# Directory for output files
OUTPUT_DIR <- "outputs"

# Create output directory if it doesn't exist
if (!dir.exists(OUTPUT_DIR)) {
  dir.create(OUTPUT_DIR, showWarnings = FALSE)
}

# ============================================
# VISUALIZATION SETTINGS
# ============================================

# Figure width and height (in pixels)
FIGURE_WIDTH <- 1200
FIGURE_HEIGHT <- 800

# Tree plot font size
TREE_FONT_SIZE <- 10

# ============================================
# DATA QUALITY THRESHOLDS
# ============================================

# Minimum income threshold (filter out extreme values)
MIN_INCOME <- 0
MAX_INCOME <- 99999999

# Minimum age for analysis
MIN_AGE <- 14

# ============================================
# ANALYSIS VARIABLES
# ============================================

# Circumstances variables (exogenous factors)
CIRCUMSTANCES <- c("Sex", "Ethnicity", "F_Educ", "M_Educ", "UF")

# Model formula for Ex-Ante IOp
MODEL_FORMULA <- "income_hour_adj ~ Sex + Ethnicity + F_Educ + M_Educ + UF"

# Enable Shapley decomposition by default? Set to FALSE to skip heavy computation
RUN_SHAPLEY <- TRUE

# ============================================
# SHAPLEY PARAMETERS (can be tuned for performance)
# ============================================
# Number of bootstrap trees/iterations for Shapley (reduce for testing)
SHAPLEY_NTREES <- 5
# Minimum criterion for ctree used in Shapley
SHAPLEY_MINCRI <- 0.5
# Minimum bucket size for ctree used in Shapley
SHAPLEY_MINBU <- 100
# Resample fraction (bagging) used in Shapley
SHAPLEY_RESAMPLE <- 0.7

# Control automatic installation of missing packages (set TRUE to allow)
AUTO_INSTALL_PACKAGES <- FALSE

# Parallel execution options
# Set to TRUE to register a parallel backend (doParallel)
ENABLE_PARALLEL <- FALSE
# Number of cores to use (NULL = detectCores() - 1)
PARALLEL_CORES <- NULL

# ============================================
# REGIONAL ANALYSIS SETTINGS
# ============================================

# Perform regional analysis (by state/UF)
PERFORM_REGIONAL_ANALYSIS <- TRUE

# ============================================
# FUNCTION: Load Configuration
# ============================================

load_configuration <- function() {
  #' Load and validate configuration parameters
  #'
  #' @return Invisible TRUE if all checks pass
  
  print("Configuration loaded successfully!")
  print(paste0("  Data file: ", DATA_PATH))
  print(paste0("  Output directory: ", OUTPUT_DIR))
  print(paste0("  CTree folds: ", CV_FOLDS_CTREE))
  print(paste0("  CForest folds: ", CV_FOLDS_CFOREST))
  print(paste0("  CForest trees: ", CFOREST_NTREE))
  
  # Check if data file exists
  if (!file.exists(DATA_PATH)) {
    warning(paste0("Warning: Data file not found at ", DATA_PATH))
  }
  
  return(invisible(TRUE))
}

# Auto-load configuration when sourced
load_configuration()
