#' Setup Script - Install Required Packages
#' 
#' Run this script once to install all required R packages

packages <- c(
  # Core packages
  "tidyverse",
  "haven",
  "vroom",
  "expss",
  "gridExtra",
  "ggplot2",
  "scales",
  "RColorBrewer",
  "stringr",
  "data.table",
  
  # Ex-Ante IOp (CTree and CForest methods)
  "dineq",
  "caret",
  "partykit",
  "party",
  "gtsummary",
  "gt",
  "lattice",
  "latticeExtra",
  "multcomp",
  
  # Shapley Decomposition (Ex-Post analysis)
  "trtf",
  "tram",
  "trafotree",
  "coin",
  "inum",
  "ATR",
  "memisc",
  "mlt",
  "modi",
  "resample",
  "gtools",
  # Parallel / utilities
  "doParallel",
  "foreach"
)

print("Installing required packages...")

for (pkg in packages) {
  if (!suppressWarnings(require(pkg, character.only = TRUE))) {
    message(paste0("Installing ", pkg, "..."))
    install.packages(pkg, dependencies = TRUE)
    if (!suppressWarnings(require(pkg, character.only = TRUE))) {
      warning(paste0("Package ", pkg, " could not be loaded after installation."))
    } else {
      message(paste0("✓ Installed and loaded: ", pkg))
    }
  } else {
    message(paste0("✓ Already installed: ", pkg))
  }
}

print("All packages installed successfully!")
