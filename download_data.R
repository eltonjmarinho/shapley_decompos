#' Data Download and Preparation Script
#' 
#' Author: Gemini (adapted for MVC pipeline)
#' Date: 12/2025
#' Project: Ex-Ante IOp Analysis - PNAD 2014
#' 
#' This script downloads PNAD 2014 data from IBGE and saves it as RDS
#' Run this ONCE to prepare the data, then run_analysis.R will work

print("═════════════════════════════════════════════════════")
print("PNAD 2014 DATA DOWNLOAD AND PREPARATION")
print("═════════════════════════════════════════════════════")
print("")
print("Note: Fixed-width format parsing may show warnings.")
print("These are normal and do not affect data quality.")
print("")

# --- Load Required Packages ---

required_packages <- c("tidyverse", "vroom", "haven")

print("Loading packages...")
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    print(paste0("✗ Error: Package '", pkg, "' not found."))
    print("Please run: source('setup_packages.R')")
    stop("Missing required packages")
  }
}
print("✓ All packages loaded")

# --- Download PNAD 2014 Data from IBGE ---

print("")
print("Downloading PNAD 2014 data from IBGE...")
print("(This may take a few minutes on first run)")

# Create temp files
temp_data <- tempfile()
temp_dict <- tempfile()

# Download data archive
tryCatch({
  print("  → Downloading data archive...")
  download.file(
    "https://ftp.ibge.gov.br/Trabalho_e_Rendimento/Pesquisa_Nacional_por_Amostra_de_Domicilios_anual/microdados/2014/Dados_20170323.zip",
    temp_data,
    mode = "wb",
    quiet = TRUE
  )
  print("  ✓ Data archive downloaded")
}, error = function(e) {
  stop("Failed to download data archive. Check internet connection.")
})

# Download dictionary archive
tryCatch({
  print("  → Downloading dictionary archive...")
  download.file(
    "https://ftp.ibge.gov.br/Trabalho_e_Rendimento/Pesquisa_Nacional_por_Amostra_de_Domicilios_anual/microdados/2014/Leitura_em_R_20170323.zip",
    temp_dict,
    mode = "wb",
    quiet = TRUE
  )
  print("  ✓ Dictionary archive downloaded")
}, error = function(e) {
  stop("Failed to download dictionary archive. Check internet connection.")
})

# --- Load Dictionaries ---

print("")
print("Loading data dictionaries...")

tryCatch({
  load(unz(temp_dict, unzip(temp_dict, list = TRUE)$Name[1]))
  print("✓ Dictionaries loaded")
}, error = function(e) {
  stop("Failed to load dictionaries from archive")
})

# --- Read Household Data (Domicílios) ---

print("")
print("Reading household data...")

tryCatch({
  dicdom2014$fim <- dicdom2014$inicio + dicdom2014$tamanho - 1
  pnad2014DOM <- suppressWarnings(vroom_fwf(
    unz(temp_data, unzip(temp_data, list = TRUE)$Name[1]),
    fwf_positions(
      start = dicdom2014$inicio,
      end = dicdom2014$fim,
      col_names = dicdom2014$cod
    ),
    show_col_types = FALSE
  ))
  print(paste0("✓ Household data loaded (", nrow(pnad2014DOM), " records)"))
}, error = function(e) {
  stop(paste0("Failed to read household data: ", e$message))
})

# --- Read Person Data (Pessoas) ---

print("Reading person data...")

tryCatch({
  dicpes2014$fim <- dicpes2014$inicio + dicpes2014$tamanho - 1
  pnad2014PES <- suppressWarnings(vroom_fwf(
    unz(temp_data, unzip(temp_data, list = TRUE)$Name[2]),
    fwf_positions(
      start = dicpes2014$inicio,
      end = dicpes2014$fim,
      col_names = dicpes2014$cod
    ),
    show_col_types = FALSE
  ))
  print(paste0("✓ Person data loaded (", nrow(pnad2014PES), " records)"))
}, error = function(e) {
  stop(paste0("Failed to read person data: ", e$message))
})

# --- Merge Datasets ---

print("")
print("Merging household and person data...")

tryCatch({
  PNAD2014 <- left_join(
    pnad2014DOM,
    pnad2014PES,
    by = c("V0101", "UF", "V0102", "V0103")
  )
  print(paste0("✓ Data merged (", nrow(PNAD2014), " final records)"))
}, error = function(e) {
  stop(paste0("Failed to merge datasets: ", e$message))
})

# --- Save as RDS ---

print("")
print("Saving data...")

# Create data directory if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", showWarnings = FALSE)
  print("  → Created data/ directory")
}

tryCatch({
  saveRDS(PNAD2014, "data/PNAD2014.RDS")
  print("✓ Data saved to data/PNAD2014.RDS")
}, error = function(e) {
  stop(paste0("Failed to save data: ", e$message))
})

# --- Clean Up ---

print("")
print("Cleaning temporary files...")
unlink(temp_data)
unlink(temp_dict)
print("✓ Temporary files removed")

# --- Summary ---

print("")
print("═════════════════════════════════════════════════════")
print("✓ DATA PREPARATION COMPLETED!")
print("═════════════════════════════════════════════════════")
print("")
print("You can now run: source('run_analysis.R')")
print("")