
# --- Profil de performance par variété ---
variete_profil <- cacao_data %>%
  group_by(variete) %>%
  summarise(
    Nombre_Vergers = n(),
    Age_Moyen_Verger = mean(age_verger, na.rm = TRUE),
    Cochenilles_Par_Arbre = mean(cochenilles_par_arbre, na.rm = TRUE),
    Mirides_Par_Arbre = mean(mirides_par_arbre, na.rm = TRUE),
    Taux_Swollen_Shoot = mean(swollen_pct, na.rm = TRUE),
    Rendement_Reel = mean(rendement_reel, na.rm = TRUE)
  )

print("Profil de performance par variété :")
print(variete_profil)

# Sauvegarde du tableau
write_csv(variete_profil, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/variete_profil.csv")

# --- Visualisation du rendement par variété ---
p_rendement_variete <- ggplot(variete_profil, aes(x = variete, y = Rendement_Reel, fill = variete)) +
  geom_col() +
  labs(title = "Rendement moyen par variété",
       x = "Variété", y = "Rendement réel (kg/ha)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/barplot_rendement_variete.png", p_rendement_variete, width = 10, height = 6)

# --- Heatmap des indicateurs par variété ---
library(reshape2)
variete_melt <- melt(variete_profil, id.vars = "variete")

p_heatmap_variete <- ggplot(variete_melt, aes(x = variable, y = variete, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "yellow", high = "red") +
  labs(title = "Heatmap des indicateurs sanitaires et agronomiques par variété",
       x = "Indicateur", y = "Variété") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/heatmap_variete.png", p_heatmap_variete, width = 12, height = 8)
