# ============================================================================
# SCRIPT CORRIGÉ : MATRICE DE CONFUSION POUR LES MODÈLES PRÉDICTIFS
# Projet: Analyse Prédictive E-commerce
# ============================================================================

# ============================================================================
# PARTIE 1: CHARGEMENT DES BIBLIOTHÈQUES
# ============================================================================
library(tidyverse)
library(caret)
library(scales)
library(randomForest)

# ============================================================================
# PARTIE 2: CHEMIN DE TRAVAIL ET DONNÉES
# ============================================================================
setwd("C:/Users/MSI/PFA")

# Vérifier si le fichier existe
if(!file.exists("donnees_preparees_deeplearning.csv")){
  stop("❌ Le fichier 'donnees_preparees_deeplearning.csv' est introuvable.")
}

# Charger les données
ts_data_clean <- read.csv("donnees_preparees_deeplearning.csv")
cat("✓ Données chargées:", nrow(ts_data_clean), "lignes\n")

# Colonnes utilisées pour le modèle
features_cols <- c("day_of_week", "day_of_month", "month", "quarter",
                   "is_weekend", "revenue_lag1", "revenue_lag7", 
                   "revenue_lag30", "revenue_ma7", "revenue_ma30",
                   "orders_lag1", "orders_lag7")

# Vérifier que toutes les colonnes existent
required_cols <- c("total_revenue", features_cols)
missing_cols <- setdiff(required_cols, colnames(ts_data_clean))
if(length(missing_cols) > 0){
  stop(paste("❌ Colonnes manquantes :", paste(missing_cols, collapse = ", ")))
}

# Préparer les données
model_data <- ts_data_clean[, required_cols]

# Split train/test (80/20)
train_size <- floor(0.8 * nrow(model_data))
train_data <- model_data[1:train_size, ]
test_data <- model_data[(train_size + 1):nrow(model_data), ]
cat("✓ Train:", nrow(train_data), "| Test:", nrow(test_data), "\n\n")

# ============================================================================
# PARTIE 3: ENTRAÎNEMENT DES MODÈLES
# ============================================================================
cat("Entraînement Régression Linéaire...\n")
lm_model <- lm(total_revenue ~ ., data = train_data)
lm_pred <- predict(lm_model, newdata = test_data)

cat("Entraînement Random Forest...\n")
rf_model <- randomForest(total_revenue ~ ., data = train_data, 
                         ntree = 100, importance = TRUE)
rf_pred <- predict(rf_model, newdata = test_data)

# Vérifier les prédictions
if(length(lm_pred) == 0 | length(rf_pred) == 0){
  stop("❌ Les prédictions sont vides. Vérifier les modèles et les données.")
}

cat("✓ Modèles entraînés\n\n")

# ============================================================================
# PARTIE 4: CLASSES POUR MATRICE DE CONFUSION
# ============================================================================
# Définir les seuils basés sur les quantiles
seuils <- quantile(train_data$total_revenue, probs = c(0, 0.33, 0.67, 1))
cat("Seuils de classification:\n")
cat("  Faible: 0 -", round(seuils[2]), "R$\n")
cat("  Moyen:", round(seuils[2]), "-", round(seuils[3]), "R$\n")
cat("  Élevé:", round(seuils[3]), "- max R$\n\n")

# Fonction pour classifier
classify_revenue <- function(revenue, seuils){
  ifelse(revenue <= seuils[2], "Faible",
         ifelse(revenue <= seuils[3], "Moyen", "Élevé"))
}

# Classer
actual_class <- factor(classify_revenue(test_data$total_revenue, seuils),
                       levels = c("Faible", "Moyen", "Élevé"))
lm_class <- factor(classify_revenue(lm_pred, seuils), levels = c("Faible", "Moyen", "Élevé"))
rf_class <- factor(classify_revenue(rf_pred, seuils), levels = c("Faible", "Moyen", "Élevé"))

# ============================================================================
# PARTIE 5: MATRICES DE CONFUSION
# ============================================================================
cat("=== MATRICE DE CONFUSION - RÉGRESSION LINÉAIRE ===\n")
cm_lm <- confusionMatrix(lm_class, actual_class)
print(cm_lm$table)
cat("Accuracy:", round(cm_lm$overall['Accuracy']*100, 2), "%\n\n")

cat("=== MATRICE DE CONFUSION - RANDOM FOREST ===\n")
cm_rf <- confusionMatrix(rf_class, actual_class)
print(cm_rf$table)
cat("Accuracy:", round(cm_rf$overall['Accuracy']*100, 2), "%\n\n")

# ============================================================================
# PARTIE 6: VISUALISATION DES MATRICES DE CONFUSION
# ============================================================================
plot_confusion_matrix <- function(cm, model_name){
  cm_df <- as.data.frame(cm$table)
  colnames(cm_df) <- c("Prediction","Reference","Freq")
  
  ggplot(cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
    geom_tile(color="white", size=1) +
    geom_text(aes(label=Freq), size=6, color="white", fontface="bold") +
    scale_fill_gradient(low="steelblue", high="darkred") +
    labs(title=paste("Matrice de Confusion -", model_name),
         x="Classe Réelle", y="Classe Prédite") +
    theme_minimal() +
    coord_equal()
}

p_lm <- plot_confusion_matrix(cm_lm, "Régression Linéaire")
p_rf <- plot_confusion_matrix(cm_rf, "Random Forest")
ggsave("12_matrice_confusion_regression.png", p_lm, width=8, height=7, dpi=300)
ggsave("13_matrice_confusion_randomforest.png", p_rf, width=8, height=7, dpi=300)
cat("✓ Graphiques sauvegardés\n\n")

# ============================================================================
# PARTIE 7: COMPARAISON DES MODÈLES
# ============================================================================
comparison <- data.frame(
  Modèle = c("Régression Linéaire","Random Forest"),
  Accuracy = c(cm_lm$overall['Accuracy'], cm_rf$overall['Accuracy']),
  Kappa = c(cm_lm$overall['Kappa'], cm_rf$overall['Kappa'])
)
print(comparison)

best_model <- comparison$Modèle[which.max(comparison$Accuracy)]
cat("🏆 Meilleur modèle:", best_model, "\n")

# ============================================================================
# PARTIE 8: SAUVEGARDE DES RÉSULTATS
# ============================================================================
write.csv(as.data.frame(cm_lm$table), "matrice_confusion_regression.csv", row.names=FALSE)
write.csv(as.data.frame(cm_rf$table), "matrice_confusion_randomforest.csv", row.names=FALSE)
write.csv(comparison, "comparaison_classification.csv", row.names=FALSE)

cat("✓ Fichiers CSV générés\n")
