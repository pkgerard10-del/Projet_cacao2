# Charger les packages
library(readr)
library(dplyr)

# Importer les données nettoyées
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Sélection des variables numériques ---
num_vars <- cacao_departements_clean %>%
  select(where(is.numeric))

# --- Suppression des lignes avec NA ou Inf ---
num_vars_clean <- num_vars %>%
  filter(if_all(everything(), ~ !is.na(.) & is.finite(.)))

# --- Matrice de corrélation ---
cor_matrix <- cor(num_vars_clean, use = "complete.obs")
write.csv(cor_matrix, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/matrice_correlation.csv", row.names = TRUE)

# --- Analyse en Composantes Principales (ACP) ---
pca_result <- prcomp(num_vars_clean, scale. = TRUE)

# Résumé de l’ACP
pca_summary <- summary(pca_result)

# Sauvegarde des résultats ACP
variance_expliquee <- data.frame(pca_summary$importance)
write.csv(variance_expliquee, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/acp_variance_expliquee.csv", row.names = TRUE)

scores <- as.data.frame(pca_result$x)
write.csv(scores, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/acp_scores.csv", row.names = TRUE)

loadings <- as.data.frame(pca_result$rotation)
write.csv(loadings, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/acp_loadings.csv", row.names = TRUE)
