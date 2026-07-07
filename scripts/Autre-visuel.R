library(readr)
library(dplyr)
library(FactoMineR)
library(factoextra)

# Importer les données
cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- Préparation des données ---
num_vars <- cacao_departements_clean %>%
  select(dept, where(is.numeric)) %>%
  filter(if_all(where(is.numeric), ~ !is.na(.) & is.finite(.)))

# --- ACP sur toutes les observations (Option A) ---
res_pca <- PCA(num_vars %>% select(-dept), scale.unit = TRUE, graph = FALSE)

# Cercle de corrélation
p_corr <- fviz_pca_var(res_pca,
                       col.var = "contrib",
                       gradient.cols = c("blue", "yellow", "red"),
                       repel = TRUE) +
  labs(title = "Cercle de corrélation ACP")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/cercle_correlation_acp.png",
       p_corr, width = 8, height = 8)

# Biplot coloré par département (sans labels répétés)
p_biplot_dept <- fviz_pca_ind(res_pca,
                              geom.ind = "point",
                              col.ind = num_vars$dept,
                              palette = "jco",
                              addEllipses = TRUE, ellipse.type = "convex",
                              repel = TRUE,
                              label = "none") +
  labs(title = "Biplot ACP coloré par département")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/biplot_acp_par_dept.png",
       p_biplot_dept, width = 12, height = 8)

# --- ACP sur moyennes par département (Option B) ---
num_vars_mean <- cacao_departements_clean %>%
  group_by(dept) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

res_pca_mean <- PCA(num_vars_mean %>% select(-dept), scale.unit = TRUE, graph = FALSE)

# Biplot avec labels uniques (un point par département)
p_biplot_mean <- fviz_pca_ind(res_pca_mean,
                              geom.ind = "point",
                              col.ind = "steelblue",
                              repel = TRUE,
                              label = "all") +
  labs(title = "Biplot ACP (moyennes par département)")
ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/biplot_acp_moyennes_dept.png",
       p_biplot_mean, width = 12, height = 8)

# --- CAH sur scores ACP (Option B recommandé) ---
dist_matrix <- dist(res_pca_mean$ind$coord)
hc <- hclust(dist_matrix, method = "ward.D2")

# Remplacer les labels par les noms des départements
hc$labels <- num_vars_mean$dept

# Dendrogramme avec labels des départements
p_cah <- fviz_dend(hc, k = 4,
                   rect = TRUE,
                   rect_border = "jco",
                   rect_fill = TRUE,
                   show_labels = TRUE) + 
  labs(title = "Dendrogramme CAH sur scores ACP (moyennes par département)")

ggsave("C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/dendrogramme_cah_acp.png",
       p_cah, width = 10, height = 8)
