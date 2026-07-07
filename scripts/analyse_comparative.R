
# Charger les packages

library(readr)
library(dplyr)

# Importer les données nettoyées

departements_ref_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference_clean.csv")
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Comparaison rendement potentiel vs rendement réel ---

comparaison_rendement <- cacao_departements_clean %>%
  summarise(
    rendement_potentiel_moy = mean(rendement_potentiel, na.rm = TRUE),
    rendement_reel_moy = mean(rendement_reel, na.rm = TRUE),
    ecart_moy = rendement_potentiel_moy - rendement_reel_moy
  )

# --- Comparaison par département ---

comparaison_par_dept <- cacao_departements_clean %>%
  group_by(dept) %>%
  summarise(
    rendement_potentiel_moy = mean(rendement_potentiel, na.rm = TRUE),
    rendement_reel_moy = mean(rendement_reel, na.rm = TRUE),
    pertes_moy = mean(pertes_pct, na.rm = TRUE),
    ecart_moy = rendement_potentiel_moy - rendement_reel_moy
  ) %>%
  arrange(desc(rendement_reel_moy))

# --- Comparaison par région ---

comparaison_par_region <- cacao_departements_clean %>%
  group_by(region) %>%
  summarise(
    rendement_potentiel_moy = mean(rendement_potentiel, na.rm = TRUE),
    rendement_reel_moy = mean(rendement_reel, na.rm = TRUE),
    pertes_moy = mean(pertes_pct, na.rm = TRUE),
    ecart_moy = rendement_potentiel_moy - rendement_reel_moy
  ) %>%
  arrange(desc(rendement_reel_moy))

# --- Sauvegarde des résultats ---

write_csv(comparaison_rendement, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/comparaison_rendement_global.csv")
write_csv(comparaison_par_dept, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/comparaison_par_dept.csv")
write_csv(comparaison_par_region, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/comparaison_par_region.csv")
