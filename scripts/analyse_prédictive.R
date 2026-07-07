
# Charger les packages
library(readr)
library(dplyr)
library(caret)
library(randomForest)

# Importer les données nettoyées
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Préparation des données ---
# Sélection des variables explicatives (numériques) et de la variable cible
data_model <- cacao_departements_clean %>%
  select(rendement_reel, age_verger, densite_ha, pluie_mm, humidite_pct, temp_c, ph, dist_foret_m, pertes_pct) %>%
  filter(if_all(everything(), ~ !is.na(.) & is.finite(.)))  # enlever NA/Inf

# --- Séparation en train/test ---
set.seed(123)
train_index <- createDataPartition(data_model$rendement_reel, p = 0.7, list = FALSE)
train_data <- data_model[train_index, ]
test_data <- data_model[-train_index, ]

# --- Modèle prédictif : Random Forest ---
rf_model <- randomForest(rendement_reel ~ ., data = train_data, ntree = 500, importance = TRUE)

# Prédictions sur le jeu de test
predictions <- predict(rf_model, newdata = test_data)

# --- Évaluation du modèle ---
rmse <- sqrt(mean((test_data$rendement_reel - predictions)^2))
r2 <- cor(test_data$rendement_reel, predictions)^2

eval_results <- data.frame(
  RMSE = rmse,
  R2 = r2
)

# Importance des variables
var_importance <- importance(rf_model)
var_importance_df <- data.frame(Variable = rownames(var_importance), Importance = var_importance[,1])

# --- Sauvegarde des résultats ---
write_csv(eval_results, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/predictive_model_performance.csv")
write_csv(var_importance_df, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/predictive_model_variable_importance.csv")
write_csv(data.frame(Observed = test_data$rendement_reel, Predicted = predictions),
          "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/predictive_model_predictions.csv")
