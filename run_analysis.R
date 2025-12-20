#' Main Entry Point: Ex-Ante IOp Analysis with Optional Shapley Decomposition
#' 
#' This script orchestrates the complete ex-ante IOp analysis workflow
#' with optional Shapley decomposition for detailed component contribution analysis
#' Run this file to execute the entire analysis from data loading to visualization

print("")
print("========================================")
print("EX-ANTE IOp ANALYSIS - PNAD 2014 BRASIL")
print("========================================")
print(paste0("Started at: ", Sys.time()))
print("")

# Load central configuration (if exists)
# Preserve any user-defined values in the current environment (e.g., set in console)
preserve_vars <- c("RUN_SHAPLEY","SHAPLEY_NTREES","SHAPLEY_MINCRI",
                   "SHAPLEY_MINBU","SHAPLEY_RESAMPLE","AUTO_INSTALL_PACKAGES",
                   "ENABLE_PARALLEL","PARALLEL_CORES")
preserved <- list()
for (v in preserve_vars) {
  if (exists(v, envir = .GlobalEnv)) preserved[[v]] <- get(v, envir = .GlobalEnv)
}
if (file.exists("config.R")) {
  source("config.R")
} else {
  # Fallback defaults if config.R missing
  if (!exists("RUN_SHAPLEY")) RUN_SHAPLEY <- FALSE
  if (!exists("SHAPLEY_NTREES")) SHAPLEY_NTREES <- 5
  if (!exists("SHAPLEY_MINCRI")) SHAPLEY_MINCRI <- 0.5
  if (!exists("SHAPLEY_MINBU")) SHAPLEY_MINBU <- 100
  if (!exists("SHAPLEY_RESAMPLE")) SHAPLEY_RESAMPLE <- 0.7
}
# Restore preserved user variables (console overrides config)
for (v in names(preserved)) assign(v, preserved[[v]], envir = .GlobalEnv)

# Snapshot RUN_SHAPLEY flag early to avoid later environment clears
run_shapley_flag <- isTRUE(get0("RUN_SHAPLEY", envir = .GlobalEnv, inherits = TRUE, ifnotfound = FALSE))
run_exante_flag <- TRUE
print(paste0("RUN_SHAPLEY flag (effective, initial): ", run_shapley_flag))

# Interactive choice: 1=Ex-ante, 2=Shapley, 3=Both
choice <- readline(prompt = "Selecione o que deseja rodar: 1=Ex-ante (padrao), 2=Shapley, 3=Ambos [1]: ")
choice <- trimws(choice)
if (choice == "") choice <- "1"
if (choice == "1") {
  run_exante_flag <- TRUE
  run_shapley_flag <- FALSE
} else if (choice == "2") {
  run_exante_flag <- FALSE
  run_shapley_flag <- TRUE
} else if (choice == "3") {
  run_exante_flag <- TRUE
  run_shapley_flag <- TRUE
} else {
  warning("Opcao invalida. Mantendo padrao: Ex-ante somente.")
  run_exante_flag <- TRUE
  run_shapley_flag <- FALSE
}
print(paste0("RUN_SHAPLEY flag (apos escolha): ", run_shapley_flag))

# --- Package management helper ---
ensure_packages <- function(pkgs, auto_install = FALSE) {
  missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing_pkgs) > 0) {
    message("Missing packages: ", paste(missing_pkgs, collapse = ", "))
    if (isTRUE(auto_install)) {
      install.packages(missing_pkgs, dependencies = TRUE)
    } else {
      stop(paste0("Missing R packages: ", paste(missing_pkgs, collapse = ", "), ".\nSet AUTO_INSTALL_PACKAGES <- TRUE in config.R to install automatically."))
    }
  }
  invisible(TRUE)
}

# --- Ensure core packages used by the project are available ---
core_pkgs <- c(
  "tidyverse","haven","dineq","vroom","expss","caret","partykit",
  "gtsummary","gt","ggplot2","gridExtra","resample","gtools",
  "data.table","stringr","trtf","tram","lattice","latticeExtra",
  "multcomp","modi","doParallel","foreach","memisc","ATR"
)
ensure_packages(core_pkgs, auto_install = AUTO_INSTALL_PACKAGES)

# --- Optional parallel backend ---
if (exists("ENABLE_PARALLEL") && isTRUE(ENABLE_PARALLEL)) {
  # register doParallel with specified cores or detect
  cores <- if (is.null(PARALLEL_CORES)) max(1, parallel::detectCores() - 1) else PARALLEL_CORES
  if (!"doParallel" %in% rownames(installed.packages())) {
    if (isTRUE(AUTO_INSTALL_PACKAGES)) install.packages("doParallel", dependencies = TRUE) else stop("Package 'doParallel' required for parallel execution. Set AUTO_INSTALL_PACKAGES <- TRUE to install automatically.")
  }
  library(doParallel)
  registerDoParallel(cores = cores)
  message(paste0("Registered parallel backend with ", cores, " cores."))
}

# --- Check if data exists ---

if (!file.exists("data/PNAD2014.RDS")) {
  print("✗ Error: Data file not found!")
  print("")
  print("PNAD2014.RDS is required to run this analysis.")
  print("")
  print("To download data, run:")
  print("  source('download_data.R')")
  print("")
  print("Or for guided setup:")
  print("  source('00_init.R')")
  print("")
  stop("Analysis cannot proceed without data")
}

print("✓ Data file found")
print("")

if (isTRUE(run_exante_flag)) {
  # --- Step 1: Main Ex-Ante Analysis ---
  print("STEP 1: Running main ex-ante IOp analysis...")
  print("This may take several minutes...")
  tryCatch({
    source("controllers/exante_analysis.R")
    print("✓ Main analysis completed successfully!")
  }, error = function(e) {
    print(paste0("✗ Error in main analysis: ", e$message))
    stop("Analysis failed at Step 1")
  })
  print("")
  # --- Step 2: Regional Analysis ---
  print("STEP 2: Running regional analysis...")
  tryCatch({
    source("controllers/regional_analysis.R")
    print("✓ Regional analysis completed successfully!")
  }, error = function(e) {
    print(paste0("✗ Error in regional analysis: ", e$message))
    warning("Regional analysis failed, continuing...")
  })
  print("")
  # --- Step 3: Generate Reports and Visualizations ---
  print("STEP 3: Generating reports and visualizations...")
  tryCatch({
    source("views/generate_reports.R")
    print("✓ Reports generated successfully!")
  }, error = function(e) {
    print(paste0("✗ Error generating reports: ", e$message))
    warning("Report generation failed, continuing...")
  })
  print("")
  # --- Step 4: Additional Analysis ---
  print("STEP 4: Running additional analysis...")
  tryCatch({
    source("views/additional_analysis.R")
    print("✓ Additional analysis completed successfully!")
  }, error = function(e) {
    print(paste0("✗ Error in additional analysis: ", e$message))
    warning("Additional analysis failed")
  })
  print("")
} else {
  print("Pulando etapas Ex-ante (escolha do usuario).")
  print("")
}

# --- Step 5: Shapley Decomposition (Optional) ---

# Guard against missing flag when scripts are sourced independently
print(paste0("RUN_SHAPLEY flag (effective): ", run_shapley_flag))

if (isTRUE(run_shapley_flag)) {
  print("STEP 5: Running Shapley decomposition analysis...")
  print("This may take a LONG time (hours) depending on ntree parameter...")
  
  tryCatch({
    source("controllers/shapley_analysis.R")
    
    # Load data for Shapley: prefer already-processed predictions if available
    if (file.exists("outputs/data_with_predictions.RDS")) {
      data_shapley <- readRDS("outputs/data_with_predictions.RDS")
    } else {
      data_shapley <- load_data(DATA_PATH)
      data_shapley <- prepare_exante_data(data_shapley)
      data_shapley <- create_test_dataset(data_shapley)
    }
    if (!"income_hour_adj" %in% names(data_shapley)) {
      stop("income_hour_adj ausente apos preparacao; verifique create_test_dataset")
    }
    
    print(paste0("Running Shapley with ", SHAPLEY_NTREES, " trees..."))
    
    # Define model (use same naming as prepared data)
    mod <- income_hour_adj ~ factor(Sex) + factor(Ethnicity) + 
                 factor(F_Educ) + factor(M_Educ)
    
    circumstances <- c("Sex", "Ethnicity", "F_Educ", "M_Educ")
    
    # Run analysis
    shapley_results <- perform_shapley_analysis(
      data = data_shapley,
      model = mod,
      circumstances = circumstances,
      method = "ctree",
      ntree = SHAPLEY_NTREES,
      mincri = SHAPLEY_MINCRI,
      minbu = SHAPLEY_MINBU,
      resample = SHAPLEY_RESAMPLE
    )
    
    print("✓ Shapley decomposition completed successfully!")
    
    # Macroregional Shapley relative values for table/plot
    macro_from_uf <- function(uf) {
      if (is.na(uf)) return(NA_character_)
      if (uf %in% c(11,12,13,14,15,16,17)) return("Norte")
      if (uf %in% c(21,22,23,24,25,26,27,28,29)) return("Nordeste")
      if (uf %in% c(31,32,33,35)) return("Sudeste")
      if (uf %in% c(41,42,43)) return("Sul")
      if (uf %in% c(50,51,52,53)) return("Centro-Oeste")
      return(NA_character_)
    }
    data_shapley$macro_region <- vapply(data_shapley$UF, macro_from_uf, character(1))
    reg_rel_list <- list()
    regions <- sort(unique(data_shapley$macro_region))
    for (r in regions) {
      if (is.na(r)) next
      data_reg <- subset(data_shapley, macro_region == r)
      if (nrow(data_reg) < 50) next
      reg_res <- tryCatch({
        perform_shapley_analysis(
          data = data_reg,
          model = mod,
          circumstances = circumstances,
          method = "ctree",
          ntree = SHAPLEY_NTREES,
          mincri = SHAPLEY_MINCRI,
          minbu = SHAPLEY_MINBU,
          resample = SHAPLEY_RESAMPLE
        )
      }, error = function(e) {
        message(paste0("Shapley macro região ", r, " falhou: ", e$message))
        return(NULL)
      })
      if (is.null(reg_res)) next
      reg_rel <- as.data.frame(reg_res$rel_shapval)
      colnames(reg_rel) <- c("Circumstance", "Relative_Percent")
      reg_rel$Relative_Percent <- as.numeric(reg_rel$Relative_Percent)
      reg_rel$region <- r
      reg_rel_list[[as.character(r)]] <- reg_rel
    }
    reg_rel_df <- dplyr::bind_rows(reg_rel_list)
    if (nrow(reg_rel_df) > 0) {
      readr::write_csv(reg_rel_df, file.path("outputs", "shapley_relative_values_macro.csv"))
    }

    # Generate Shapley visualizations and reports
    source("views/shapley_visualization.R")
    generate_shapley_report(data_shapley, shapley_results, regional_rel_df = if (exists("reg_rel_df")) reg_rel_df else NULL)
    
  }, error = function(e) {
    print(paste0("✗ Error in Shapley analysis: ", e$message))
    warning("Shapley decomposition failed, but ex-ante analysis is complete")
  })
  
  print("")
}

# --- Completion Summary ---

print("========================================")
print("ANALYSIS COMPLETE!")
print("========================================")
print("")
print("Output files have been saved to: outputs/")
print("")
if (isTRUE(run_exante_flag)) {
  print("Key results files:")
  print("  • iop_results.csv - Main IOp metrics")
  print("  • regional_iop_results.csv - Regional breakdown")
  print("  • summary_by_circumstances.csv - Income by circumstances")
  print("  • descriptive_statistics.csv - Overall statistics")
  print("")
  print("Visualization files:")
  print("  • tree_visualization.png - Decision tree structure")
  print("  • income_distributions.png - Income by circumstances")
  print("  • regional_analysis.png - Regional comparison")
  print("  • type_distribution.png - Terminal node distribution")
}

if (isTRUE(run_shapley_flag)) {
  print("")
  print("Shapley decomposition files:")
  print("  • shapley_decomposition_results.csv - Shapley values")
  print("  • shapley_absolute_values.csv - Absolute contributions")
  print("  • shapley_relative_values.csv - Relative contributions (%)")
  print("  • shapley_max_scaled.csv - Max-scaled importance")
  print("  • shapley_values_plot.png - Shapley decomposition chart")
  print("  • shapley_comparison_plot.png - Absolute vs relative comparison")
}

print("")
print(paste0("Completed at: ", Sys.time()))
print("")
print("For detailed documentation, see README.md")

