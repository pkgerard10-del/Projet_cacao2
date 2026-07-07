
# Charger les packages
library(readr)
library(dplyr)
library(ggplot2)

# Importer les données nettoyées
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Sélection des variables numériques ---
num_vars <- cacao_departements_clean %>%
  select(where(is.numeric)) %>%
  filter(if_all(everything(), ~ !is.na(.) & is.finite(.)))  # enlever NA/Inf

# --- ACP ---
pca_result <- prcomp(num_vars, scale. = TRUE)

# --- Cercle de corrélation ---
loadings <- as.data.frame(pca_result$rotation[,1:2])  # coordonnées des variables sur PC1 et PC2
loadings$var <- rownames(loadings)

# Cercle unité
circle <- data.frame(x = cos(seq(0, 2*pi, length.out = 100)),
                     y = sin(seq(0, 2*pi, length.out = 100)))

p_corr <- ggplot() +
  geom_path(data = circle, aes(x = x, y = y), color = "gray") +
  geom_segment(data = loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "inches")), color = "blue") +
  geom_text(data = loadings, aes(x = PC1, y = PC2, label = var),
            color = "red", vjust = -0.5) +
  labs(title = "Cercle de corrélation ACP",
       x = "PC1", y = "PC2") +
  coord_fixed()

# Sauvegarde du cercle de corrélation
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/cercle_correlation_acp.png",
       p_corr, width = 8, height = 8)
