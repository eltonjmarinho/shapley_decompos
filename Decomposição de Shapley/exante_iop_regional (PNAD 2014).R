# 1. Definindo os vetores de códigos de UF (iguais ao R base)
ufs_norte <- c(11, 12, 13, 14, 15, 16, 17)
ufs_nordeste <- c(21, 22, 23, 24, 25, 26, 27, 28, 29)
ufs_sudeste <- c(31, 32, 33, 35)
ufs_sul <- c(41, 42, 43)
ufs_centro_oeste <- c(50, 51, 52, 53)

# 2. Criando os subsets

data_norte <- data_teste %>% filter(UF %in% ufs_norte)
data_nordeste <- data_teste %>% filter(UF %in% ufs_nordeste)
data_sudeste <- data_teste %>% filter(UF %in% ufs_sudeste)
data_sul <- data_teste %>% filter(UF %in% ufs_sul)
data_centro_oeste <- data_teste %>% filter(UF %in% ufs_centro_oeste)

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




tune <- tune_tree(model = model, 
                  cv = cv5, 
                  grid = grid_tr,
                  data = data_sul)

tune_mincrit <- tune[["mincriterion"]]
tune_rmse <- tune[["RMSE"]]
tune_results <- tune[["results"]]

# Run tree
# Compute tree with the mincriterion selected in the tuning. 
# We need to detach the package "party".

tree <- get_tree(model = model, 
                 data = data_sul,
                 mincri = tune_mincrit)

# Predict types (terminal nodes)
data_sul$types <- predict(tree, type="node")

# Plot tree.
plot_tree(tree, data = data_sul, dep = "income_hour_adj", 
          wts = "weights", norm = TRUE, font = 7, main = "Árvore de inferência condicional  - Sul")

# Results ctree
# Use terminal nodes to estimate the weighted average by types
data_sul <- data_sul %>%
  group_by(types) %>%
  mutate(y_tilde = weighted.mean(income_hour_adj, weights)) %>%
  ungroup()

# Obtain absolute IOp with Gini and MLD, as well as the number of types and the RMSE
iop <- data_sul %>%
  summarise(name = "Ctree",
            types = length(unique(types)),
            gini = gini.wtd(y_tilde, weights),
            mld = mld.wtd(y_tilde, weights),
            RMSE = as.numeric(tune_rmse))

iop


print(tree)
# CForest ----

# Set seed for replicability
set.seed(3)

# Set cross-validation method and number of folds
cv3 <- trainControl(method = "cv", number = 3, 
                    verboseIter = FALSE)      

# Define grid of "mtry" used to tune the algorithm
grid_tr <- expand.grid(mtry = seq(1, 4, 1))

# Tune the algorithm with the cross validation and grid defined above.
# A better tuning implies a higher grid and number of trees, but it takes more time!
tune <- tune_forest(model = model,
                    data = data_sul,
                    cv = cv3,
                    grid = grid_tr,
                    ntree = 5,
                    mincri = 0)

tune_mtry <- tune[["mtry"]]
tune_rmse <- tune[["RMSE"]]
tune_results <- tune[["results"]]

# Run random forest
# Compute the random forest with the mtry selected in the tuning.
forest <- get_forest(model = model,
                     data = data_sul,
                     ntree = 5,
                     mtry = tune[["mtry"]],
                     mincri = 0)

# Predict income, use indexes to make it faster.
data_sul$index<-sample(1:10, dim(data_sul)[1], replace = TRUE)

data_sul$y_tilde_rf_exante <- NA

for (ind in 1:10){
  data_sul$y_tilde_rf_exante[data_sul$index==ind]<-predict(forest, newdata=data_sul[data_sul$index==ind,])
  print(paste0("Random Forest prediction: ", ind," of ", 10, " folds."))
}

# Results from Random Forest. Note that in Random Forest we do not generate types
iop2 <- data_sul %>%
  summarise(name = "Random Forest",
            types = "No Types",
            gini = gini.wtd(y_tilde_rf_exante, weights),
            mld = mld.wtd(y_tilde_rf_exante, weights),
            RMSE = as.numeric(tune_rmse))

results <- rbind(iop, iop2)
results

gini_regioes <- data.frame(
  regiao = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste", "Brasil"),
  gini = c(
    Gini(data_norte$income_hour_adj, na.rm = TRUE),
    Gini(data_nordeste$income_hour_adj, na.rm = TRUE),
    Gini(data_sul$income_hour_adj, na.rm = TRUE),
    Gini(data_sul$income_hour_adj, na.rm = TRUE),
    Gini(data_nordeste$income_hour_adj, na.rm = TRUE),
    Gini(data_teste$income_hour_adj, na.rm = TRUE)
  )
)

print(gini_regioes)


# Função MLD
mld_calc <- function(x) {
  log(mean(x)) - mean(log(x))
}

# Calculando para todas as regiões e Brasil
mld_regioes <- data.frame(
  regiao = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste", "Brasil"),
  mld = c(
    mld_calc(data_norte$income_hour_adj),
    mld_calc(data_nordeste$income_hour_adj),
    mld_calc(data_sudeste$income_hour_adj),
    mld_calc(data_sul$income_hour_adj),
    mld_calc(data_centro_oeste$income_hour_adj),
    mld_calc(data_teste$income_hour_adj)
  )
)

# Arredondar para facilitar leitura
mld_regioes$mld <- round(mld_regioes$mld, 4)

print(mld_regioes)


summary_regioes <- data.frame(
  regiao = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"),
  min = c(
    min(data_norte$income_hour_adj, na.rm = TRUE),
    min(data_nordeste$income_hour_adj, na.rm = TRUE),
    min(data_sudeste$income_hour_adj, na.rm = TRUE),
    min(data_sul$income_hour_adj, na.rm = TRUE),
    min(data_centro_oeste$income_hour_adj, na.rm = TRUE)
  ),
  q1 = c(
    quantile(data_norte$income_hour_adj, 0.25, na.rm = TRUE),
    quantile(data_nordeste$income_hour_adj, 0.25, na.rm = TRUE),
    quantile(data_sudeste$income_hour_adj, 0.25, na.rm = TRUE),
    quantile(data_sul$income_hour_adj, 0.25, na.rm = TRUE),
    quantile(data_centro_oeste$income_hour_adj, 0.25, na.rm = TRUE)
  ),
  median = c(
    median(data_norte$income_hour_adj, na.rm = TRUE),
    median(data_nordeste$income_hour_adj, na.rm = TRUE),
    median(data_sudeste$income_hour_adj, na.rm = TRUE),
    median(data_sul$income_hour_adj, na.rm = TRUE),
    median(data_centro_oeste$income_hour_adj, na.rm = TRUE)
  ),
  mean = c(
    mean(data_norte$income_hour_adj, na.rm = TRUE),
    mean(data_nordeste$income_hour_adj, na.rm = TRUE),
    mean(data_sudeste$income_hour_adj, na.rm = TRUE),
    mean(data_sul$income_hour_adj, na.rm = TRUE),
    mean(data_centro_oeste$income_hour_adj, na.rm = TRUE)
  ),
  q3 = c(
    quantile(data_norte$income_hour_adj, 0.75, na.rm = TRUE),
    quantile(data_nordeste$income_hour_adj, 0.75, na.rm = TRUE),
    quantile(data_sudeste$income_hour_adj, 0.75, na.rm = TRUE),
    quantile(data_sul$income_hour_adj, 0.75, na.rm = TRUE),
    quantile(data_centro_oeste$income_hour_adj, 0.75, na.rm = TRUE)
  ),
  max = c(
    max(data_norte$income_hour_adj, na.rm = TRUE),
    max(data_nordeste$income_hour_adj, na.rm = TRUE),
    max(data_sudeste$income_hour_adj, na.rm = TRUE),
    max(data_sul$income_hour_adj, na.rm = TRUE),
    max(data_centro_oeste$income_hour_adj, na.rm = TRUE)
  )
)

print(summary_regioes)

regras_terminais <- partykit:::.list.rules.party(tree)
regras_terminais
print(tree)

