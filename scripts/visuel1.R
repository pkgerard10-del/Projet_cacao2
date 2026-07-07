
# Charger les packages
library(readr)
library(dplyr)
library(ggplot2)

# Importer les données nettoyées
departements_ref_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference_clean.csv")
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Histogramme du rendement réel ---
p1 <- ggplot(cacao_departements_clean, aes(x = rendement_reel)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(title = "Distribution du rendement réel de cacao",
       x = "Rendement réel (kg/ha)", y = "Fréquence")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/histogramme_rendement_reel.png", p1, width = 8, height = 6)

# --- Boxplot du rendement réel par département ---
p2 <- ggplot(cacao_departements_clean, aes(x = dept, y = rendement_reel)) +
  geom_boxplot(fill = "orange") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Rendement réel par département",
       x = "Département", y = "Rendement réel (kg/ha)")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/boxplot_rendement_par_dept.png", p2, width = 10, height = 6)

# --- Relation entre pluviométrie et rendement ---
p3 <- ggplot(cacao_departements_clean, aes(x = pluie_mm, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Relation entre pluviométrie et rendement réel",
       x = "Pluviométrie annuelle (mm)", y = "Rendement réel (kg/ha)")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_pluie_rendement.png", p3, width = 8, height = 6)

# --- Relation entre âge du verger et rendement ---
p4 <- ggplot(cacao_departements_clean, aes(x = age_verger, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Relation entre âge du verger et rendement réel",
       x = "Âge du verger (années)", y = "Rendement réel (kg/ha)")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_age_rendement.png", p4, width = 8, height = 6)

# --- Rendement moyen par région ---
rendement_region <- cacao_departements_clean %>%
  group_by(region) %>%
  summarise(rendement_moy = mean(rendement_reel, na.rm = TRUE))

p5 <- ggplot(rendement_region, aes(x = reorder(region, rendement_moy), y = rendement_moy)) +
  geom_col(fill = "skyblue") +
  coord_flip() +
  labs(title = "Rendement moyen par région",
       x = "Région", y = "Rendement moyen (kg/ha)")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/barplot_rendement_par_region.png", p5, width = 10, height = 6)
