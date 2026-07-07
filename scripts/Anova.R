
# Charger les packages

library(readr)
library(dplyr)

# Importer les données nettoyées

cacao_departements_clean <- read_csv("C:/Users/administrateur local/Desktop/Projet_cacao2/data/cacao_CI_departements_clean.csv")

# --- ANOVA : Rendement réel par département ---

anova_dept <- aov(rendement_reel ~ dept, data = cacao_departements_clean)
summary_dept <- summary(anova_dept)

# Test de séparation des moyennes (Tukey HSD)

tukey_dept <- TukeyHSD(anova_dept)

# --- ANOVA : Rendement réel par région ---

anova_region <- aov(rendement_reel ~ region, data = cacao_departements_clean)
summary_region <- summary(anova_region)

# Test de séparation des moyennes (Tukey HSD)

tukey_region <- TukeyHSD(anova_region)

# --- ANOVA : Pertes par département ---

anova_pertes <- aov(pertes_pct ~ dept, data = cacao_departements_clean)
summary_pertes <- summary(anova_pertes)

# Test de séparation des moyennes (Tukey HSD)

tukey_pertes <- TukeyHSD(anova_pertes)

# --- Sauvegarde des résultats dans outputs ---

# Convertir les résultats Tukey en data.frame pour export

save_tukey <- function(tukey_result) {
  do.call(rbind, tukey_result) %>% as.data.frame()
}

write_csv(as.data.frame(summary_dept[[1]]), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/anova_rendement_par_dept.csv")
write_csv(save_tukey(tukey_dept), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/tukey_rendement_par_dept.csv")

write_csv(as.data.frame(summary_region[[1]]), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/anova_rendement_par_region.csv")
write_csv(save_tukey(tukey_region), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/tukey_rendement_par_region.csv")

write_csv(as.data.frame(summary_pertes[[1]]), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/anova_pertes_par_dept.csv")
write_csv(save_tukey(tukey_pertes), "C:/Users/administrateur local/Desktop/Projet_cacao2/outputs/tukey_pertes_par_dept.csv")
