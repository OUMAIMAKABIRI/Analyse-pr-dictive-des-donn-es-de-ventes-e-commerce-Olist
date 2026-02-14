# ============================================================================
# PROJET PFA: DEEP LEARNING AVEC LSTM POUR PRÉDICTION DES VENTES
# Partie 3: Modèle LSTM (Neural Network)
# ============================================================================

# ============================================================================
# PARTIE 1: CHARGEMENT DES BIBLIOTHÈQUES
# ============================================================================

cat("=== DEEP LEARNING - MODÈLE LSTM ===\n\n")

library(tidyverse)
library(keras)
library(tensorflow)
library(scales)

setwd("C:/Users/MSI/PFA")

# ============================================================================
# PARTIE 2: CHARGEMENT DES DONNÉES PRÉPARÉES
# ============================================================================

cat("Chargement des données préparées...\n")

# Charger les données déjà préparées
ts_data_clean <- read.csv("donnees_preparees_deeplearning.csv")
ts_data_clean$date <- as.Date(ts_data_clean$date)

cat("✓ Données chargées:", nrow(ts_data_clean), "jours\n")
cat("✓ Période:", min(ts_data_clean$date), "à", max(ts_data_clean$date), "\n\n")

# ============================================================================
# PARTIE 3: PRÉPARATION DES DONNÉES POUR LSTM
# ============================================================================

cat("=== PRÉPARATION POUR LSTM ===\n")

# Sélection des features pour le modèle
features_cols <- c("total_revenue", "day_of_week", "day_of_month", "month", 
                   "quarter", "is_weekend", "revenue_lag1", "revenue_lag7", 
                   "revenue_lag30", "revenue_ma7", "revenue_ma30", 
                   "orders_lag1", "orders_lag7")

model_data <- ts_data_clean[, features_cols]

# Normalisation Min-Max (obligatoire pour LSTM)
normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

# Sauvegarder les paramètres de normalisation pour dénormaliser plus tard
revenue_min <- min(model_data$total_revenue)
revenue_max <- max(model_data$total_revenue)

# Normaliser toutes les colonnes
data_normalized <- as.data.frame(lapply(model_data, normalize))

cat("✓ Données normalisées (0-1)\n")

# ============================================================================
# PARTIE 4: CRÉATION DES SÉQUENCES TEMPORELLES
# ============================================================================

cat("\n=== CRÉATION DES SÉQUENCES ===\n")

# Paramètres LSTM
lookback <- 30  # Utiliser 30 jours pour prédire le jour suivant
n_features <- ncol(data_normalized)

# Fonction pour créer les séquences
create_sequences <- function(data, lookback) {
  X <- array(0, dim = c(nrow(data) - lookback, lookback, ncol(data)))
  y <- numeric(nrow(data) - lookback)
  
  for (i in 1:(nrow(data) - lookback)) {
    X[i,,] <- as.matrix(data[i:(i + lookback - 1), ])
    y[i] <- data$total_revenue[i + lookback]
  }
  
  list(X = X, y = y)
}

# Créer les séquences
sequences <- create_sequences(data_normalized, lookback)
X <- sequences$X
y <- sequences$y

cat("✓ Séquences créées\n")
cat("  - Forme X:", dim(X), "\n")
cat("  - Forme y:", length(y), "\n")

# Split train/test (80/20)
train_size <- floor(0.8 * dim(X)[1])

X_train <- X[1:train_size,,]
y_train <- y[1:train_size]
X_test <- X[(train_size + 1):dim(X)[1],,]
y_test <- y[(train_size + 1):length(y)]

cat("\n✓ Données divisées:\n")
cat("  - Train:", dim(X_train)[1], "séquences\n")
cat("  - Test:", dim(X_test)[1], "séquences\n\n")

# ============================================================================
# PARTIE 5: CONSTRUCTION DU MODÈLE LSTM
# ============================================================================

cat("=== CONSTRUCTION DU MODÈLE LSTM ===\n\n")

# Architecture du réseau de neurones LSTM
model <- keras_model_sequential() %>%
  layer_lstm(units = 128, return_sequences = TRUE, 
             input_shape = c(lookback, n_features),
             dropout = 0.2, recurrent_dropout = 0.2) %>%
  layer_lstm(units = 64, return_sequences = TRUE,
             dropout = 0.2, recurrent_dropout = 0.2) %>%
  layer_lstm(units = 32, return_sequences = FALSE,
             dropout = 0.2) %>%
  layer_dense(units = 16, activation = "relu") %>%
  layer_dropout(rate = 0.2) %>%
  layer_dense(units = 1, activation = "linear")

# Compilation du modèle
model %>% compile(
  loss = "mse",
  optimizer = optimizer_adam(learning_rate = 0.001),
  metrics = c("mae", "mse")
)

# Afficher l'architecture
cat(" ARCHITECTURE DU RÉSEAU DE NEURONES:\n\n")
summary(model)

# ============================================================================
# PARTIE 6: ENTRAÎNEMENT DU MODÈLE
# ============================================================================

cat("\n\n=== ENTRAÎNEMENT DU MODÈLE LSTM ===\n")
cat("Cela peut prendre 5-10 minutes...\n\n")

# Callbacks pour améliorer l'entraînement
early_stop <- callback_early_stopping(
  monitor = "val_loss",
  patience = 20,
  restore_best_weights = TRUE,
  verbose = 1
)

reduce_lr <- callback_reduce_lr_on_plateau(
  monitor = "val_loss",
  factor = 0.5,
  patience = 10,
  verbose = 1
)

# Entraînement
history <- model %>% fit(
  X_train, y_train,
  epochs = 150,
  batch_size = 32,
  validation_split = 0.2,
  callbacks = list(early_stop, reduce_lr),
  verbose = 1
)

cat("\n✓ Entraînement terminé!\n\n")

# Visualisation de l'historique d'entraînement
p_history <- plot(history) +
  labs(title = "Historique d'Entraînement du LSTM",
       subtitle = "Loss et MAE sur Train et Validation") +
  theme_minimal()

print(p_history)
ggsave("07_lstm_training_history.png", width = 12, height = 6, dpi = 300)

# ============================================================================
# PARTIE 7: PRÉDICTIONS ET ÉVALUATION
# ============================================================================

cat("=== ÉVALUATION DU MODÈLE LSTM ===\n\n")

# Prédictions
pred_train_norm <- model %>% predict(X_train)
pred_test_norm <- model %>% predict(X_test)

# Dénormalisation
denormalize <- function(x, min_val, max_val) {
  return(x * (max_val - min_val) + min_val)
}

pred_train <- denormalize(pred_train_norm, revenue_min, revenue_max)
pred_test <- denormalize(pred_test_norm, revenue_min, revenue_max)
y_train_denorm <- denormalize(y_train, revenue_min, revenue_max)
y_test_denorm <- denormalize(y_test, revenue_min, revenue_max)

# Calcul des métriques
mae_train_lstm <- mean(abs(pred_train - y_train_denorm))
mae_test_lstm <- mean(abs(pred_test - y_test_denorm))
rmse_train_lstm <- sqrt(mean((pred_train - y_train_denorm)^2))
rmse_test_lstm <- sqrt(mean((pred_test - y_test_denorm)^2))
mape_test_lstm <- mean(abs((y_test_denorm - pred_test) / (y_test_denorm + 1))) * 100

cat("RÉSULTATS DU MODÈLE LSTM:\n")
cat("-----------------------------\n")
cat("Train MAE:", round(mae_train_lstm, 2), "R$\n")
cat("Test MAE:", round(mae_test_lstm, 2), "R$\n")
cat("Train RMSE:", round(rmse_train_lstm, 2), "R$\n")
cat("Test RMSE:", round(rmse_test_lstm, 2), "R$\n")
cat("Test MAPE:", round(mape_test_lstm, 2), "%\n\n")

# ============================================================================
# PARTIE 8: VISUALISATION DES PRÉDICTIONS
# ============================================================================

cat("=== VISUALISATION DES RÉSULTATS ===\n\n")

# Créer un dataframe pour la visualisation
results_lstm <- data.frame(
  index = 1:length(y_test_denorm),
  actual = y_test_denorm,
  predicted = as.vector(pred_test)
)

# Graphique des prédictions
p_predictions <- ggplot(results_lstm, aes(x = index)) +
  geom_line(aes(y = actual, color = "Réel"), size = 1) +
  geom_line(aes(y = predicted, color = "LSTM"), size = 1, linetype = "dashed") +
  labs(title = "Prédictions du Modèle LSTM",
       subtitle = paste("MAE:", round(mae_test_lstm, 2), "R$ | RMSE:", 
                       round(rmse_test_lstm, 2), "R$"),
       x = "Jours (Test Set)", 
       y = "Chiffre d'Affaires (R$)",
       color = "Type") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        legend.position = "bottom") +
  scale_color_manual(values = c("Réel" = "black", "LSTM" = "red")) +
  scale_y_continuous(labels = comma)

print(p_predictions)
ggsave("08_lstm_predictions.png", width = 12, height = 6, dpi = 300)

# Scatter plot: Réel vs Prédit
p_scatter <- ggplot(results_lstm, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "LSTM: Valeurs Réelles vs Prédites",
       x = "Chiffre d'Affaires Réel (R$)",
       y = "Chiffre d'Affaires Prédit (R$)") +
  theme_minimal() +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma)

print(p_scatter)
ggsave("09_lstm_scatter.png", width = 8, height = 8, dpi = 300)

# ============================================================================
# PARTIE 9: PRÉDICTIONS FUTURES (30 JOURS)
# ============================================================================

cat("=== PRÉDICTIONS FUTURES ===\n")

# Utiliser les dernières séquences pour prédire le futur
last_sequence <- X_test[dim(X_test)[1],,]
future_predictions <- numeric(30)

current_sequence <- last_sequence

for (i in 1:30) {
  # Prédire le jour suivant
  pred <- model %>% predict(array(current_sequence, dim = c(1, lookback, n_features)))
  future_predictions[i] <- pred[1]
  
  # Créer la nouvelle ligne de features (simplifié)
  new_row <- c(pred[1], current_sequence[lookback, -1])
  
  # Mettre à jour la séquence
  current_sequence <- rbind(current_sequence[-1,], new_row)
}

# Dénormaliser les prédictions futures
future_pred_denorm <- denormalize(future_predictions, revenue_min, revenue_max)

# Créer les dates futures
last_date <- max(ts_data_clean$date)
future_dates <- seq(last_date + 1, by = "day", length.out = 30)

future_df <- data.frame(
  date = future_dates,
  predicted_revenue = future_pred_denorm
)

cat("✓ Prédictions pour les 30 prochains jours:\n\n")
print(head(future_df, 10))

# Graphique des prédictions futures
p_future <- ggplot(future_df, aes(x = date, y = predicted_revenue)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_point(color = "darkgreen", size = 2) +
  labs(title = "Prédictions LSTM - 30 Prochains Jours",
       subtitle = paste("Prédiction moyenne:", 
                       format(round(mean(future_pred_denorm)), big.mark = " "), "R$/jour"),
       x = "Date", 
       y = "Chiffre d'Affaires Prédit (R$)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14)) +
  scale_y_continuous(labels = comma)

print(p_future)
ggsave("10_lstm_predictions_futures.png", width = 12, height = 6, dpi = 300)

# Sauvegarder les prédictions
write.csv(future_df, "predictions_futures_lstm.csv", row.names = FALSE)

# ============================================================================
# PARTIE 10: COMPARAISON FINALE DES 3 MODÈLES
# ============================================================================

cat("\n\n=== COMPARAISON FINALE DES MODÈLES ===\n\n")

# Charger les résultats des modèles classiques
results_classiques <- read.csv("resultats_modeles.csv")

# Ajouter les résultats LSTM
comparison <- data.frame(
  Modele = c("Régression Linéaire", "Random Forest", "LSTM (Deep Learning)"),
  MAE = c(results_classiques$MAE[1], results_classiques$MAE[2], 
          round(mae_test_lstm, 2)),
  RMSE = c(results_classiques$RMSE[1], results_classiques$RMSE[2], 
           round(rmse_test_lstm, 2)),
  MAPE = c(results_classiques$MAPE[1], results_classiques$MAPE[2], 
           round(mape_test_lstm, 2))
)

cat(" TABLEAU COMPARATIF:\n")
print(comparison)
cat("\n")

# Trouver le meilleur modèle
best_model <- comparison$Modele[which.min(comparison$MAE)]
cat(" MEILLEUR MODÈLE:", best_model, "\n")
cat("   MAE:", min(comparison$MAE), "R$\n\n")

# Graphique de comparaison
comparison_long <- comparison %>%
  pivot_longer(cols = c(MAE, RMSE), names_to = "Metric", values_to = "Value")

p_comparison <- ggplot(comparison_long, aes(x = Modele, y = Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = comma(round(Value))), 
            position = position_dodge(width = 0.9), 
            vjust = -0.5, size = 3) +
  labs(title = "Comparaison des 3 Modèles de Prédiction",
       subtitle = "Plus la valeur est basse, meilleur est le modèle",
       x = "Modèle", 
       y = "Erreur (R$)",
       fill = "Métrique") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 15, hjust = 1)) +
  scale_fill_manual(values = c("MAE" = "steelblue", "RMSE" = "coral"))

print(p_comparison)
ggsave("11_comparaison_finale_modeles.png", width = 12, height = 6, dpi = 300)

# Sauvegarder la comparaison
write.csv(comparison, "comparaison_finale_modeles.csv", row.names = FALSE)

# ============================================================================
# PARTIE 11: RAPPORT FINAL
# ============================================================================

cat("\n")
cat("═══════════════════════════════════════════════════════════════\n")
cat("                    RAPPORT FINAL - PFA                         \n")
cat("        Analyse Prédictive avec Deep Learning (LSTM)           \n")
cat("═══════════════════════════════════════════════════════════════\n\n")

cat(" DONNÉES:\n")
cat("  - Période analysée:", min(ts_data_clean$date), "à", max(ts_data_clean$date), "\n")
cat("  - Nombre de jours:", nrow(ts_data_clean), "\n")
cat("  - CA total: 16,008,872 R$\n")
cat("  - CA moyen/jour: 33,021 R$\n\n")

cat(" MODÈLES TESTÉS:\n")
cat("  1. Régression Linéaire (Machine Learning)\n")
cat("  2. Random Forest (Machine Learning)\n")
cat("  3. LSTM (Deep Learning)\n\n")

cat(" PERFORMANCES:\n")
for(i in 1:nrow(comparison)) {
  cat(sprintf("  %s:\n", comparison$Modele[i]))
  cat(sprintf("    - MAE: %s R$\n", format(comparison$MAE[i], big.mark = " ")))
  cat(sprintf("    - RMSE: %s R$\n", format(comparison$RMSE[i], big.mark = " ")))
}
cat("\n")

cat(" MEILLEUR MODÈLE:", best_model, "\n")
improvement <- ((max(comparison$MAE) - min(comparison$MAE)) / max(comparison$MAE)) * 100
cat("   Amélioration:", round(improvement, 1), "%\n\n")

cat(" FICHIERS GÉNÉRÉS:\n")
cat("  1. donnees_preparees_deeplearning.csv\n")
cat("  2. predictions_futures_lstm.csv\n")
cat("  3. comparaison_finale_modeles.csv\n")
cat("  4-11. Graphiques PNG (11 fichiers)\n\n")

cat(" PRÉDICTIONS FUTURES:\n")
cat("  - Horizon: 30 jours\n")
cat("  - CA prédit moyen:", format(round(mean(future_pred_denorm)), big.mark = " "), "R$/jour\n")
cat("  - CA prédit total:", format(round(sum(future_pred_denorm)), big.mark = " "), "R$\n\n")

cat("═══════════════════════════════════════════════════════════════\n")
cat("PROJET TERMINÉ AVEC SUCCÈS!\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

# Sauvegarder le modèle
save_model_hdf5(model, "modele_lstm_final.h5")
cat(" Modèle LSTM sauvegardé: modele_lstm_final.h5\n\n")

cat(" POUR VOTRE RAPPORT:\n")
cat("  Vous avez maintenant:\n")
cat("  ✓ Data Mining et exploration\n")
cat("  ✓ 11 visualisations professionnelles\n")
cat("  ✓ 3 modèles prédictifs (2 ML + 1 DL)\n")
cat("  ✓ Comparaison et analyse\n")
cat("  ✓ Prédictions futures\n")
cat("  ✓ Rapport complet\n\n")
