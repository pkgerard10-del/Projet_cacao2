
library(tidyverse)
library(caret)
library(randomForest)
library(factoextra)

# --- Création du dossier outputs si nécessaire ---
if(!dir.exists("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs")){
  dir.create("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs")
}

# --- Chargement des données ---
cacao_data <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# 1. Impact du niveau d'ombrage
ombrage_analysis <- cacao_data %>%
  group_by(ombrage) %>%
  summarise(
    nombre_parcelles = n(),
    pourriture_moyenne = mean(pourriture_pct, na.rm = TRUE),
    swollen_shoot_infestation = mean(swollen_pct, na.rm = TRUE),
    rendement_reel_moyen = mean(rendement_reel, na.rm = TRUE)
  )
write_csv(ombrage_analysis, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/ombrage_analysis.csv")

# 2. Relation pluie vs pertes
p_pluie <- ggplot(cacao_data, aes(x = pluie_mm, y = pertes_pct, color = risque_global)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linetype = "dashed") +
  scale_color_viridis_d(option = "plasma") +
  labs(title = "Impact de la Pluviométrie sur le Taux de Pertes",
       subtitle = "Analyse croisée avec le niveau de risque global",
       x = "Pluviométrie (mm)", y = "Pertes (%)", color = "Risque Global") +
  theme_minimal()
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_pluie_pertes.png", p_pluie, width = 8, height = 6)

# 3. Impact des mirides (capsides) sur le rendement
p_mirides <- ggplot(cacao_data, aes(x = mirides_par_arbre, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Impact des mirides (capsides) sur le rendement",
       x = "Nombre de mirides par arbre", y = "Rendement réel (kg/ha)") +
  theme_minimal()
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_mirides_rendement.png", p_mirides, width = 8, height = 6)

# 4. Impact des cochenilles sur le rendement
p_cochenilles <- ggplot(cacao_data, aes(x = cochenilles_par_arbre, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "brown") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Impact des cochenilles sur le rendement",
       x = "Nombre de cochenilles par arbre", y = "Rendement réel (kg/ha)") +
  theme_minimal()
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_cochenilles_rendement.png", p_cochenilles, width = 8, height = 6)

# 5. Impact des foreurs de cabosses sur le rendement
p_foreurs <- ggplot(cacao_data, aes(x = foreurs_cabosses, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Impact des foreurs de cabosses sur le rendement",
       x = "Nombre de foreurs de cabosses", y = "Rendement réel (kg/ha)") +
  theme_minimal()
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_foreurs_rendement.png", p_foreurs, width = 8, height = 6)

# 6. Rendement selon pratiques phytosanitaires
rendement_phytosanitaire <- cacao_data %>%
  group_by(pratique_phytosanitaire) %>%
  summarise(rendement_moy = mean(rendement_reel, na.rm = TRUE),
            pertes_moy = mean(pertes_pct, na.rm = TRUE))
write_csv(rendement_phytosanitaire, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/rendement_phytosanitaire.csv")

p_phytosanitaire <- ggplot(rendement_phytosanitaire,
                           aes(x = pratique_phytosanitaire, y = rendement_moy, fill = pratique_phytosanitaire)) +
  geom_col() +
  labs(title = "Rendement moyen selon pratiques phytosanitaires",
       x = "Pratique phytosanitaire", y = "Rendement moyen (kg/ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/barplot_phytosanitaire.png", p_phytosanitaire, width = 10, height = 6)

# 7. Carte des pertes
p_map_pertes <- ggplot(cacao_data, aes(x = lon, y = lat, color = pertes_pct)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_color_gradient(low = "yellow", high = "red") +
  labs(title = "Carte des pertes sanitaires", x = "Longitude", y = "Latitude")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/map_pertes.png", p_map_pertes, width = 10, height = 8)
