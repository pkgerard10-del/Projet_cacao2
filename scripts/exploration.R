
# Charger les packages utiles

library(readr)
library(dplyr)
library(ggplot2)
library(skimr)

# Importer les fichiers
departements_ref <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference.csv")
cacao_departements <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements.csv")

# --- Exploration de base ---
# Aperçu des premières lignes

head(departements_ref)
head(cacao_departements)

# Dimensions des tables
dim(departements_ref)
dim(cacao_departements)

# Structure des colonnes
str(departements_ref)
str(cacao_departements)

# Résumé statistique
summary(departements_ref)
summary(cacao_departements)

# Exploration plus détaillée
skim(departements_ref)
skim(cacao_departements)

# --- Vérification des valeurs manquantes ---
colSums(is.na(departements_ref))
colSums(is.na(cacao_departements))

# --- Exemple de jointure (si une colonne commune existe, ex: 'departement') ---
data_join <- cacao_departements %>%
  left_join(departements_ref, by = "departement")

# --- Visualisation rapide ---

# Histogramme du rendement réel

ggplot(cacao_departements, aes(x = rendement_reel_kg_ha)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(title = "Distribution du rendement réel de cacao (kg/ha)",
       x = "Rendement réel (kg/ha)", y = "Fréquence")

# Boxplot du rendement réel par département

ggplot(cacao_departements, aes(x = departement, y = rendement_reel_kg_ha)) +
  geom_boxplot(fill = "green") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Rendement réel de cacao par département",
       x = "Département", y = "Rendement réel (kg/ha)")
