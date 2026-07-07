
# Charger les packages
library(readr)
library(dplyr)
library(ggplot2)
library(reshape2)
library(cluster)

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

# --- Scatter pluviométrie vs rendement ---
p3 <- ggplot(cacao_departements_clean, aes(x = pluie_mm, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Relation entre pluviométrie et rendement réel",
       x = "Pluviométrie annuelle (mm)", y = "Rendement réel (kg/ha)")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_pluie_rendement.png", p3, width = 8, height = 6)

# --- Scatter âge du verger vs rendement ---
p4 <- ggplot(cacao_departements_clean, aes(x = age_verger, y = rendement_reel)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Relation entre âge du verger et rendement réel",
       x = "Âge du verger (années)", y = "Rendement réel (kg/ha)")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/scatter_age_rendement.png", p4, width = 8, height = 6)

# --- Barplot rendement moyen par région ---
rendement_region <- cacao_departements_clean %>%
  group_by(region) %>%
  summarise(rendement_moy = mean(rendement_reel, na.rm = TRUE))
p5 <- ggplot(rendement_region, aes(x = reorder(region, rendement_moy), y = rendement_moy)) +
  geom_col(fill = "skyblue") +
  coord_flip() +
  labs(title = "Rendement moyen par région",
       x = "Région", y = "Rendement moyen (kg/ha)")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/barplot_rendement_par_region.png", p5, width = 10, height = 6)

# --- Heatmap des corrélations ---
num_vars <- cacao_departements_clean %>% select(where(is.numeric))
cor_matrix <- cor(num_vars, use = "complete.obs")
cor_melt <- melt(cor_matrix)
p_heatmap <- ggplot(cor_melt, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "red", high = "blue", mid = "white", midpoint = 0) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Heatmap des corrélations", x = "", y = "")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/heatmap_correlation.png", p_heatmap, width = 10, height = 8)

# --- Biplot ACP ---
pca_result <- prcomp(num_vars %>% filter(if_all(everything(), ~ !is.na(.) & is.finite(.))), scale. = TRUE)
scores <- as.data.frame(pca_result$x)
loadings <- as.data.frame(pca_result$rotation)
p_biplot <- ggplot(scores, aes(x = PC1, y = PC2)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_segment(data = loadings, aes(x = 0, y = 0, xend = PC1*5, yend = PC2*5),
               arrow = arrow(length = unit(0.2, "inches")), color = "red") +
  geom_text(data = loadings, aes(x = PC1*5, y = PC2*5, label = rownames(loadings)),
            color = "red", vjust = 1.5) +
  labs(title = "Biplot ACP", x = "PC1", y = "PC2")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/biplot_acp.png", p_biplot, width = 10, height = 8)

# --- Carte géographique des rendements ---
p_map <- ggplot(cacao_departements_clean, aes(x = lon, y = lat, color = rendement_reel)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_gradient(low = "yellow", high = "darkgreen") +
  labs(title = "Carte des rendements de cacao", x = "Longitude", y = "Latitude")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/map_rendement.png", p_map, width = 10, height = 8)

# --- Classification hiérarchique (CAH) ---
# Moyennes par département
dept_means <- cacao_departements_clean %>%
  group_by(dept) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

# Distance et clustering
dist_matrix <- dist(dept_means %>% select(-dept))
hc <- hclust(dist_matrix, method = "ward.D2")

# Sauvegarde du dendrogramme
png("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/dendrogramme_cah.png", width = 800, height = 600)
plot(hc, labels = dept_means$dept, main = "Classification hiérarchique des départements")
dev.off()
