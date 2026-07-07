
# Installer si nécessaire
# install.packages("FactoMineR")
# install.packages("factoextra")

library(readr)
library(dplyr)
library(FactoMineR)
library(factoextra)

# Importer les données nettoyées
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Sélection des variables numériques ---
num_vars <- cacao_departements_clean %>%
  select(where(is.numeric)) %>%
  filter(if_all(everything(), ~ !is.na(.) & is.finite(.)))  # enlever NA/Inf

# --- ACP avec FactoMineR ---
res_pca <- PCA(num_vars, scale.unit = TRUE, graph = FALSE)

# --- Cercle de corrélation ---
p_corr <- fviz_pca_var(res_pca,
                       col.var = "contrib", # couleur selon contribution
                       gradient.cols = c("blue", "yellow", "red"),
                       repel = TRUE) + 
  labs(title = "Cercle de corrélation ACP")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/cercle_correlation_acp.png",
       p_corr, width = 8, height = 8)

# --- Biplot élégant (individus + variables) ---
p_biplot <- fviz_pca_biplot(res_pca,
                            repel = TRUE,
                            col.var = "red", # variables en rouge
                            col.ind = "steelblue", # individus en bleu
                            alpha.ind = 0.5) +
  labs(title = "Biplot ACP - individus et variables")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/biplot_acp.png",
       p_biplot, width = 10, height = 8)

# --- Scree plot (variance expliquée par composante) ---
p_scree <- fviz_eig(res_pca, addlabels = TRUE, barfill = "skyblue", barcolor = "black") +
  labs(title = "Variance expliquée par composante")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/screeplot_acp.png",
       p_scree, width = 8, height = 6)
