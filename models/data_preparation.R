#' Data Cleaning and Preparation Functions
#' 
#' Functions for cleaning and preparing PNAD 2014 data for Ex-Ante IOp analysis

library(tidyverse)
library(dineq)
library(expss)

# Function to load data ----

load_data <- function(file_path) {
  #' Load PNAD 2014 data from RDS file
  #' 
  #' @param file_path Path to the RDS file
  #' @return Data frame with raw data
  
  data <- readRDS(file_path)
  print(paste0("Data loaded successfully. Dimensions: ", nrow(data), " rows x ", ncol(data), " columns"))
  return(data)
}

# Function to clean and prepare data ----

prepare_exante_data <- function(data) {
  #' Clean and prepare data for Ex-Ante IOp analysis
  #'
  #' @param data Raw PNAD 2014 data frame
  #' @return Cleaned and prepared data frame
  
  data <- data %>%
    mutate(
      # 1. Sexo (V0302)
      Sex = case_when(
        V0302 == "2" ~ "Mas",
        V0302 == "4" ~ "Fem",
        TRUE ~ NA_character_
      ),
      
      # 2. Cor/Raça (V0404)
      Ethnicity = case_when(
        V0404 == "2" ~ "Bra",
        V0404 == "4" ~ "Pre",
        V0404 == "8" ~ "Par",
        V0404 == "10" ~ "Sem declaração",
        TRUE ~ NA_character_
      ),
      
      # 3. Escolaridade do Pai (V32012)
      F_Educ = case_when(
        V32012 %in% c("01", "12") ~ "SI",
        V32012 == "02" & V32013 == "1" ~ "FI",
        V32012 == "02" & V32013 == "2" ~ "SI",
        V32012 == "03" & V32013 == "1" ~ "FC",
        V32012 == "03" & V32013 == "2" ~ "FI",
        V32012 %in% c("04", "07", "05") & V32013 == "1" ~ "FC",
        V32012 %in% c("04", "07", "05") & V32013 == "2" ~ "FI",
        V32012 %in% c("06", "08") & V32013 == "1" ~ "MC",
        V32012 %in% c("06", "08") & V32013 == "2" ~ "MI",
        V32012 == "09" & V32013 == "1" ~ "SC",
        V32012 == "09" & V32013 == "2" ~ "MC",
        V32012 == "10" ~ "SC",
        TRUE ~ NA_character_
      ),
      
      # 4. Escolaridade da Mãe (V32026)
      M_Educ = case_when(
        V32026 %in% c("01", "12") ~ "SI",
        V32026 == "02" & V32027 == "1" ~ "FI",
        V32026 == "02" & V32027 == "2" ~ "SI",
        V32026 == "03" & V32027 == "1" ~ "FC",
        V32026 == "03" & V32027 == "2" ~ "FI",
        V32026 %in% c("04", "07", "05") & V32027 == "1" ~ "FC",
        V32026 %in% c("04", "07", "05") & V32027 == "2" ~ "FI",
        V32026 %in% c("06", "08") & V32027 == "1" ~ "MC",
        V32026 %in% c("06", "08") & V32027 == "2" ~ "MI",
        V32026 == "09" & V32027 == "1" ~ "SC",
        V32026 == "09" & V32027 == "2" ~ "MC",
        V32026 == "10" ~ "SC",
        TRUE ~ NA_character_
      ),
      
      # 5. Ocupação do Pai (V32021)
      F_Occup = case_when(
        V32021 == "1" ~ "Empregado", V32021 == "2" ~ "Trabalhador doméstico",
        V32021 == "3" ~ "Conta própria", V32021 == "4" ~ "Empregador",
        V32021 == "5" ~ "Trabalhador não remunerado (família)", V32021 == "6" ~ "Outro não remunerado",
        V32021 == "7" ~ "Produção para autoconsumo", V32021 == "8" ~ "Construção para próprio uso",
        V32021 == "9" ~ "Não sabe", TRUE ~ NA_character_
      ),
      
      # 6. Ocupação da Mãe (V32035)
      M_Occup = case_when(
        V32035 == "1" ~ "Empregada", V32035 == "2" ~ "Trabalhadora doméstica",
        V32035 == "3" ~ "Conta própria", V32035 == "4" ~ "Empregadora",
        V32035 == "5" ~ "Trabalhadora não remunerada (família)", V32035 == "6" ~ "Outra não remunerada",
        V32035 == "7" ~ "Produção para autoconsumo", V32035 == "8" ~ "Construção para próprio uso",
        V32035 == "9" ~ "Não sabe", TRUE ~ NA_character_
      ),
      
      # Conversão de variáveis numéricas
      income = as.numeric(V4718),
      weights = as.numeric(V4729),
      age = as.numeric(V8005)
    )
  
  data$UF <- as.numeric(data$UF)
  
  # Convertendo variáveis para fator
  educ_levels <- c("SI", "FI", "FC", "MI", "MC", "SC")
  cols_to_factor_simple <- c("Sex", "Ethnicity", "F_Occup", "M_Occup")
  
  data <- data %>%
    mutate(
      across(all_of(cols_to_factor_simple), as.factor),
      across(c("F_Educ", "M_Educ"), ~ factor(.x, levels = educ_levels, ordered = TRUE))
    )
  
  print("Data prepared successfully!")
  return(data)
}

# Function to filter and create test dataset ----

create_test_dataset <- function(data) {
  #' Filter and create test dataset for analysis
  #'
  #' @param data Cleaned data frame
  #' @return Filtered test dataset
  
  data_teste <- subset(data, 
                       income > 0 & 
                       income < 99999999 & 
                       age >= 14 &
                       !is.na(Sex) &
                       !is.na(Ethnicity) &
                       !is.na(F_Educ) &
                       !is.na(M_Educ))
  
  # Criar variável de salário/hora
  data_teste <- data_teste %>%
    mutate(
      V9058 = as.numeric(V9058),
      income_hour = income / (V9058 * 4.5)
    )
  
  # Ajuste de Renda por Idade
  data_teste <- data_teste %>%
    mutate(log_income_hour = log(income_hour))
  
  modelo_ajuste <- lm(log_income_hour ~ age + I(age^2), data = data_teste)
  
  data_teste <- data_teste %>%
    mutate(
      residual = resid(modelo_ajuste),
      intercepto = coef(modelo_ajuste)[1],
      income_hour_adj = exp(intercepto + residual)
    )
  
  print(paste0("Test dataset created successfully. Size: ", nrow(data_teste), " rows"))
  return(data_teste)
}
