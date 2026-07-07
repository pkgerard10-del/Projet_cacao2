
# --- Chargement des données géographiques ---
dept_ref <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/departements_reference_clean.csv")

# --- Jointure et filtrage des zones prioritaires ---
zones_critiques <- cacao_data %>%
  filter(risque_global == "Critique" | swollen_shoot_statut == "Infecté") %>%
  group_by(dept, region) %>%
  summarise(
    Cas_Critiques = n(),
    Pertes_Max = max(pertes_pct, na.rm = TRUE),
    Cochenilles_Moyennes = mean(cochenilles_par_arbre, na.rm = TRUE)
  ) %>%
  inner_join(dept_ref, by = "dept") %>%
  rename(lon = lon_chef_lieu, lat = lat_chef_lieu) %>%   # <-- correction ici
  arrange(desc(Cas_Critiques)) %>%
  head(5)

print("Top 5 des départements prioritaires pour intervention :")
print(zones_critiques)

# --- Sauvegarde du tableau ---
write_csv(zones_critiques, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/zones_critiques.csv")

# --- Visualisation cartographique des zones critiques ---
p_zones <- ggplot(zones_critiques, aes(x = lon, y = lat, size = Cas_Critiques, color = Pertes_Max)) +
  geom_point(alpha = 0.8) +
  scale_color_gradient(low = "yellow", high = "red") +
  labs(title = "Top 5 départements prioritaires pour intervention sanitaire",
       x = "Longitude", y = "Latitude", size = "Cas critiques", color = "Pertes max (%)") +
  theme_minimal()

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/map_zones_critiques.png", p_zones, width = 10, height = 8)
