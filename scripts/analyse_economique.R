
# --- Comparaison des rendements et pertes selon la pratique phytosanitaire ---
phyto_perf <- cacao_data %>%
  group_by(pratique_phytosanitaire) %>%
  summarise(
    Vergers = n(),
    Rendement_Potentiel_Moyen = mean(rendement_potentiel, na.rm = TRUE),
    Rendement_Reel_Moyen = mean(rendement_reel, na.rm = TRUE),
    Pertes_Moyennes_Pct = mean(pertes_pct, na.rm = TRUE),
    Ecart_Rendement = Rendement_Potentiel_Moyen - Rendement_Reel_Moyen
  ) %>%
  arrange(Pertes_Moyennes_Pct)

print("Performance par pratique phytosanitaire :")
print(phyto_perf)

# Sauvegarde du tableau comparatif
write_csv(phyto_perf, "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/phyto_perf.csv")

# --- Visualisation des pertes par pratique ---
p_box_phyto <- ggplot(cacao_data, aes(x = pratique_phytosanitaire, y = pertes_pct, fill = pratique_phytosanitaire)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red") +
  labs(
    title = "Distribution des Pertes (%) selon la Pratique Phytosanitaire",
    x = "Pratique Phytosanitaire",
    y = "Pertes (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/boxplot_pertes_phyto.png", p_box_phyto, width = 10, height = 6)

# --- Visualisation de l’écart de rendement ---
p_bar_ecart <- ggplot(phyto_perf, aes(x = pratique_phytosanitaire, y = Ecart_Rendement, fill = pratique_phytosanitaire)) +
  geom_col() +
  labs(
    title = "Écart entre rendement potentiel et réel selon la pratique phytosanitaire",
    x = "Pratique phytosanitaire",
    y = "Écart de rendement (kg/ha)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/barplot_ecart_rendement.png", p_bar_ecart, width = 10, height = 6)
