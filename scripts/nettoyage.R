
# Charger les packages

library(readr)
library(dplyr)
library(stringr)

# Importer les données brutes

departements_ref <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference.csv")
cacao_departements <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements.csv")

# --- Nettoyage + renommage de departements_ref ---

departements_ref_clean <- departements_ref %>%
  distinct() %>%  # supprimer doublons
  rename_with(~tolower(.) %>% str_replace_all(" ", "_")) %>%  # noms cohérents
  mutate(across(where(is.character), str_trim)) %>%  # enlever espaces inutiles
  rename(
    dept = departement,
    region = region_administrative,
    lat_chef_lieu = latitude_chef_lieu,
    lon_chef_lieu = longitude_chef_lieu,
    rayon_km = rayon_zone_km
  )

# --- Nettoyage + renommage de cacao_departements ---

cacao_departements_clean <- cacao_departements %>%
  distinct() %>%
  rename_with(~tolower(.) %>% str_replace_all(" ", "_")) %>%
  mutate(across(where(is.character), str_trim)) %>%
  mutate(
    rendement_potentiel_kg_ha = as.numeric(rendement_potentiel_kg_ha),
    rendement_reel_kg_ha = as.numeric(rendement_reel_kg_ha),
    pertes_estimees_pct = as.numeric(pertes_estimees_pct)
  ) %>%
  
  # Renommage manuel pour plus de clarté
  
  rename(
    id = id_parcelle,
    date = date_observation,
    campagne = campagne_agricole,
    dept = departement,
    region = region_administrative,
    lat = latitude,
    lon = longitude,
    alt_m = altitude_m,
    variete = variete_cacao,
    age_verger = age_verger_annees,
    densite_ha = densite_plantation_pieds_ha,
    ombrage = systeme_ombrage,
    pluie_mm = pluviometrie_annuelle_mm,
    humidite_pct = humidite_relative_moy_pct,
    temp_c = temperature_moy_c,
    ph = ph_sol,
    dist_foret_m = distance_foret_m,
    fourmis = fourmis_mutualistes_presentes,
    cochenilles_par_arbre = densite_cochenilles_par_arbre,
    mirides_par_arbre = densite_mirides_par_arbre,
    foreurs_cabosses = foreurs_cabosses_presence,
    pourriture_pct = pourriture_brune_severite_pct,
    swollen_pct = swollen_shoot_incidence_pct,
    rendement_potentiel = rendement_potentiel_kg_ha,
    rendement_reel = rendement_reel_kg_ha,
    pertes_pct = pertes_estimees_pct,
    risque_global = niveau_risque_global
  )

# --- Sauvegarde des données nettoyées ---

write_csv(departements_ref_clean, "C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference_clean.csv")
write_csv(cacao_departements_clean, "C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")
