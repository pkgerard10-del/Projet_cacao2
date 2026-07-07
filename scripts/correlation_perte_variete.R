
# --- Corrélation entre variétés et pertes ---

# Pertes moyennes par variété
pertes_variete <- cacao_data %>%
  group_by(variete) %>%
  summarise(Pertes_Moyennes = mean(pertes_pct, na.rm = TRUE))

print("Pertes moyennes par variété :")
print(pertes_variete)

# Test ANOVA
anova_pertes <- aov(pertes_pct ~ variete, data = cacao_data)
summary(anova_pertes)

# Analyse post-hoc Tukey HSD
tukey_res <- TukeyHSD(anova_pertes)
print("Résultats du test post-hoc Tukey HSD :")
print(tukey_res)

# Sauvegarde des résultats Tukey
sink("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/tukey_variete_pertes.txt")
print(tukey_res)
sink()

# Visualisation des pertes par variété
p_pertes_variete <- ggplot(cacao_data, aes(x = variete, y = pertes_pct, fill = variete)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red") +
  labs(title = "Distribution des pertes (%) par variété",
       x = "Variété", y = "Pertes (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/boxplot_pertes_variete.png", p_pertes_variete, width = 10, height = 6)



# --- Visualisation graphique des résultats Tukey HSD ---
tukey_res <- TukeyHSD(anova_pertes)

# Plot des intervalles de confiance
png("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/tukey_plot_variete_pertes.png", width = 1000, height = 800)
plot(tukey_res, las = 1, col = "blue")
dev.off()
