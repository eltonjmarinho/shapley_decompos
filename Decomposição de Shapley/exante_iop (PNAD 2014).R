#         Author: Pedro Salas Rojo and Paolo Brunori
#         Date: 07/2023
#         Name of project: Estimate Ex-ante IOp with Trees and Random Forests

rm(list = ls(all.names = TRUE))

# --- Pacotes Necessários ---
# Certifique-se de que todos os pacotes estão instalados (ex: install.packages("vroom"))
library(tidyverse)
library(haven)
library(dineq)
library(vroom)
library(expss)
library(caret)
library(partykit)
library(gtsummary)
library(gt)


# --- Funções Personalizadas ---
# Carregando o arquivo com as funções de análise de árvore e random forest.
source("controles/functions_exante.R")


# --- Lendo a Base de Dados ---
PNAD2014 <- readRDS("PNAD2014.RDS")

# --- Preparação e Limpeza dos Dados ---
data <- PNAD2014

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
    # ATENÇÃO: Esta lógica usa a variável V32013, verifique se ela existe no seu dataframe.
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
    # ATENÇÃO: Esta lógica usa a variável V32027, verifique se ela existe no seu dataframe.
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

# Convertendo variáveis para fator ANTES de modelar
educ_levels <- c("SI", "FI", "FC", "MI", "MC", "SC")

cols_to_factor_simple <- c("Sex", "Ethnicity", "F_Occup", "M_Occup")

data <- data %>%
     mutate(
       across(all_of(cols_to_factor_simple), as.factor),
       across(c("F_Educ", "M_Educ"), ~ factor(.x, levels = educ_levels, ordered = TRUE))
     )

fre(data$F_Educ)
# --- Filtrando e Criando a Base de Teste ---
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


# --- Ajuste de Renda por Idade ---
data_teste <- data_teste %>%
  mutate(log_income_hour = log(income_hour))

modelo_ajuste <- lm(log_income_hour ~ age + I(age^2), data = data_teste)

data_teste <- data_teste %>%
  mutate(
    residual = resid(modelo_ajuste),
    intercepto = coef(modelo_ajuste)[1],
    income_hour_adj = exp(intercepto + residual)
  )
summary(data_teste$income_hour_adj)
# Write the model including all circumstances of interest
model <- income_hour_adj ~ Sex + Ethnicity + F_Educ + M_Educ

# CTree ----
# Set seed for replicability
set.seed(2)

# Set cross-validation method and number of folds. See package "caret" for
# details
cv5 <- trainControl(method = "cv", number = 5, 
                    verboseIter = FALSE)        

# Define grid of (1-alpha) used to tune the algorithm. See package "caret" for
# details
grid_tr <- expand.grid(mincriterion = 0.95)

# Tune the algorithm with the cross validation and grid defined above


#summary(data_teste$income)

tune <- tune_tree(model = model, 
                  cv = cv5, 
                  grid = grid_tr,
                  data = data_teste)

tune_mincrit <- tune[["mincriterion"]]
tune_rmse <- tune[["RMSE"]]
tune_results <- tune[["results"]]

# Run tree
# Compute tree with the mincriterion selected in the tuning. 
# We need to detach the package "party".

tree <- get_tree(model = model, 
                 data = data_teste,
                 mincri = tune_mincrit
                 )

# Predict types (terminal nodes)
data_teste$types <- predict(tree, type="node")

# Plot tree.
plot_tree(tree, data = data_teste, dep = "income_hour_adj", 
          wts = "weights", norm = TRUE, font = 7, main = "Árvore de inferência condicional  - Brasil")

# Results ctree
# Use terminal nodes to estimate the weighted average by types
data_teste <- data_teste %>%
  group_by(types) %>%
  mutate(y_tilde = weighted.mean(income_hour_adj, weights)) %>%
  ungroup()

# Obtain absolute IOp with Gini and MLD, as well as the number of types and the RMSE
iop <- data_teste %>%
  summarise(name = "Ctree",
            types = length(unique(types)),
            gini = gini.wtd(y_tilde, weights),
            mld = mld.wtd(y_tilde, weights),
            RMSE = as.numeric(tune_rmse))

iop



# CForest ----

# Set seed for replicability
set.seed(3)

# Set cross-validation method and number of folds
cv3 <- trainControl(method = "cv", number = 3, 
                    verboseIter = FALSE)      

# Define grid of "mtry" used to tune the algorithm
grid_tr <- expand.grid(mtry = seq(1, 5, 1))

# Tune the algorithm with the cross validation and grid defined above.
# A better tuning implies a higher grid and number of trees, but it takes more time!
tune <- tune_forest(model = model,
                    data = data_teste,
                    cv = cv3,
                    grid = grid_tr,
                    ntree = 50,
                    mincri = 0)

tune_mtry <- tune[["mtry"]]
tune_rmse <- tune[["RMSE"]]
tune_results <- tune[["results"]]

# Run random forest
# Compute the random forest with the mtry selected in the tuning.
forest <- get_forest(model = model,
                     data = data_teste,
                     ntree = 5,
                     mtry = tune[["mtry"]],
                     mincri = 0)

# Predict income, use indexes to make it faster.
data_teste$index<-sample(1:10, dim(data_teste)[1], replace = TRUE)

data_teste$y_tilde_rf_exante <- NA

for (ind in 1:10){
  data_teste$y_tilde_rf_exante[data_teste$index==ind]<-predict(forest, newdata=data_teste[data_teste$index==ind,])
  print(paste0("Random Forest prediction: ", ind," of ", 10, " folds."))
}

# Results from Random Forest. Note that in Random Forest we do not generate types
iop2 <- data_teste %>%
  summarise(name = "Random Forest",
            types = "No Types",
            gini = gini.wtd(y_tilde_rf_exante, weights),
            mld = mld.wtd(y_tilde_rf_exante, weights),
            RMSE = as.numeric(tune_rmse))

results <- rbind(iop, iop2)

# IOp results from Ctree and Random Forest
results

# --- Estatísticas Descritivas Solicitadas ---
print("--- Estatísticas Descritivas ---")

# Gênero (Sex)
print("Contagem por Gênero:")
print(table(data_teste$Sex))

# Etnia (Ethnicity)
print("Contagem por Etnia:")
print(table(data_teste$Ethnicity))


# --- Resultados Finais ---
print(results)

install.packages("ineq")
library(ineq)

gini_income <- Gini(data_teste$income_hour_adj, na.rm = TRUE)
gini_income

# Remover valores ausentes
y <- na.omit(data_teste$income_hour_adj)

# Calcular média
mean_y <- mean(y)

# Calcular MLD
MLD <- mean(log(mean_y / y))

MLD

regras_terminais <- partykit:::.list.rules.party(tree)
print(tree)
