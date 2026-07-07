
# Charger les packages

library(readr)
library(dplyr)

# Importer les données nettoyées

departements_ref_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference_clean.csv")
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Analyse descriptive departements_ref ---

desc_departements <- departements_ref_clean %>%
  summarise(
    nb_departements = n(),
    nb_regions = n_distinct(region),
    latitude_min = min(lat_chef_lieu, na.rm = TRUE),
    latitude_max = max(lat_chef_lieu, na.rm = TRUE),
    longitude_min = min(lon_chef_lieu, na.rm = TRUE),
    longitude_max = max(lon_chef_lieu, na.rm = TRUE),
    rayon_moyen = mean(rayon_km, na.rm = TRUE)
  )

# --- Analyse descriptive cacao_departements ---

desc_cacao <- cacao_departements_clean %>%
  summarise(
    nb_parcelles = n(),
    nb_departements = n_distinct(dept),
    rendement_moy = mean(rendement_reel, na.rm = TRUE),
    rendement_mediane = median(rendement_reel, na.rm = TRUE),
    rendement_min = min(rendement_reel, na.rm = TRUE),
    rendement_max = max(rendement_reel, na.rm = TRUE),
    pertes_moy = mean(pertes_pct, na.rm = TRUE)
  )

# --- Rendement moyen par département ---

rendement_par_dept <- cacao_departements_clean %>%
  group_by(dept) %>%
  summarise(rendement_moy = mean(rendement_reel, na.rm = TRUE)) %>%
  arrange(desc(rendement_moy))

# --- Sauvegarde des résultats dans outputs ---

write_csv(desc_departements, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/desc_departements.csv")
write_csv(desc_cacao, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/desc_cacao.csv")
write_csv(rendement_par_dept, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/rendement_par_dept.csv")
