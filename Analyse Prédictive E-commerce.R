# ============================================================================
# PROJET: Analyse Prédictive des Ventes E-commerce avec Deep Learning
# Auteur: Projet PFA
# Date: Décembre 2025
# ============================================================================

# ============================================================================
# PARTIE 0: INSTALLATION DES PACKAGES (À FAIRE UNE SEULE FOIS)
# ============================================================================

# Décommentez et exécutez ces lignes SI vous n'avez pas encore installé les packages
# install.packages(c("tidyverse", "lubridate", "caret", "corrplot", 
#                    "scales", "forecast", "zoo", "ggplot2"))
# install.packages("keras")
# library(keras)
# install_keras()  # Ceci installe TensorFlow automatiquement

# ============================================================================
# PARTIE 1: CHARGEMENT DES BIBLIOTHÈQUES
# ============================================================================

cat("=== CHARGEMENT DES BIBLIOTHÈQUES ===\n")

library(tidyverse)
library(lubridate)
library(caret)
library(corrplot)
library(scales)
library(forecast)
library(zoo)
library(ggplot2)
cat("Bibliothèques chargées\n\n")
setwd("C:/Users/MSI/PFA")

cat("=== CHARGEMENT DES DONNÉES ===\n")

customers <- read.csv("olist_customers_dataset.csv", stringsAsFactors = FALSE)
orders <- read.csv("olist_orders_dataset.csv", stringsAsFactors = FALSE)
order_items <- read.csv("olist_order_items_dataset.csv", stringsAsFactors = FALSE)
products <- read.csv("olist_products_dataset.csv", stringsAsFactors = FALSE)
payments <- read.csv("olist_order_payments_dataset.csv", stringsAsFactors = FALSE)
sellers <- read.csv("olist_sellers_dataset.csv", stringsAsFactors = FALSE)
reviews <- read.csv("olist_order_reviews_dataset.csv", stringsAsFactors = FALSE)
category_translation <- read.csv("product_category_name_translation.csv", stringsAsFactors = FALSE)

cat("✓ Données chargées\n\n")
cat("=== PRÉPARATION DES DONNÉES ===\n")

# Conversion des dates
orders$order_purchase_timestamp <- ymd_hms(orders$order_purchase_timestamp)
orders$order_approved_at <- ymd_hms(orders$order_approved_at)
orders$order_delivered_customer_date <- ymd_hms(orders$order_delivered_customer_date)

# Extraction des features temporelles
orders <- orders %>%
  mutate(
    date = as.Date(order_purchase_timestamp),
    year = year(order_purchase_timestamp),
    month = month(order_purchase_timestamp),
    day = day(order_purchase_timestamp),
    weekday = wday(order_purchase_timestamp),
    weekday_name = wday(order_purchase_timestamp, label = TRUE),
    hour = hour(order_purchase_timestamp),
    quarter = quarter(order_purchase_timestamp),
    is_weekend = ifelse(weekday %in% c(1, 7), 1, 0)
  )

# Traduction des catégories en anglais
products <- products %>%
  left_join(category_translation, by = "product_category_name")

# Jointure complète des données
sales_data <- orders %>%
  inner_join(order_items, by = "order_id") %>%
  inner_join(payments, by = "order_id") %>%
  inner_join(products, by = "product_id") %>%
  inner_join(customers, by = "customer_id")

cat("✓ Données préparées:", nrow(sales_data), "transactions\n\n")
cat("=== ANALYSE EXPLORATOIRE ===\n\n")

# 4.1 Statistiques générales
cat("--- Statistiques Générales ---\n")
cat("Période:", min(orders$date), "à", max(orders$date), "\n")
cat("Nombre de jours:", as.numeric(max(orders$date) - min(orders$date)), "\n")
cat("Chiffre d'affaires total:", format(sum(payments$payment_value), big.mark = " "), "R$\n")
cat("Nombre de commandes:", nrow(orders), "\n")
cat("Nombre de clients:", length(unique(customers$customer_id)), "\n\n")

# 4.2 Agrégation des ventes quotidiennes
daily_sales <- sales_data %>%
  group_by(date) %>%
  summarise(
    total_orders = n_distinct(order_id),
    total_revenue = sum(payment_value, na.rm = TRUE),
    avg_order_value = mean(payment_value, na.rm = TRUE),
    total_items = n()
  ) %>%
  arrange(date)

cat("✓ Données quotidiennes créées:", nrow(daily_sales), "jours\n\n")

# 4.3 Visualisation: Évolution du CA
p1 <- ggplot(daily_sales, aes(x = date, y = total_revenue)) +
  geom_line(color = "steelblue", size = 1) +
  geom_smooth(method = "loess", color = "red", se = FALSE, size = 0.8) +
  labs(title = "Évolution du Chiffre d'Affaires Quotidien",
       subtitle = paste("Période:", min(daily_sales$date), "à", max(daily_sales$date)),
       x = "Date", y = "Chiffre d'Affaires (R$)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10)) +
  scale_y_continuous(labels = comma)

print(p1)
ggsave("01_evolution_ca_quotidien.png", width = 12, height = 6, dpi = 300)

# 4.4 Analyse mensuelle
monthly_sales <- sales_data %>%
  mutate(year_month = floor_date(date, "month")) %>%
  group_by(year_month) %>%
  summarise(
    total_revenue = sum(payment_value, na.rm = TRUE),
    total_orders = n_distinct(order_id),
    avg_order_value = mean(payment_value, na.rm = TRUE)
  )

p2 <- ggplot(monthly_sales, aes(x = year_month, y = total_revenue)) +
  geom_bar(stat = "identity", fill = "coral") +
  geom_text(aes(label = scales::comma(round(total_revenue))), 
            vjust = -0.5, size = 3) +
  labs(title = "Chiffre d'Affaires Mensuel",
       x = "Mois", y = "Chiffre d'Affaires (R$)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14)) +
  scale_y_continuous(labels = comma)

print(p2)
ggsave("02_ca_mensuel.png", width = 12, height = 6, dpi = 300)

# 4.5 Top 15 catégories
category_sales <- sales_data %>%
  filter(!is.na(product_category_name_english)) %>%
  group_by(product_category_name_english) %>%
  summarise(
    total_revenue = sum(payment_value, na.rm = TRUE),
    total_orders = n_distinct(order_id)
  ) %>%
  arrange(desc(total_revenue)) %>%
  head(15)

p3 <- ggplot(category_sales, aes(x = reorder(product_category_name_english, total_revenue), 
                                  y = total_revenue)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 15 Catégories par Chiffre d'Affaires",
       x = "Catégorie", y = "Chiffre d'Affaires (R$)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14)) +
  scale_y_continuous(labels = comma)

print(p3)
ggsave("03_top_categories.png", width = 10, height = 8, dpi = 300)

# 4.6 Analyse par jour de la semaine
weekday_sales <- sales_data %>%
  group_by(weekday_name) %>%
  summarise(
    total_revenue = sum(payment_value, na.rm = TRUE),
    total_orders = n_distinct(order_id),
    avg_order_value = mean(payment_value, na.rm = TRUE)
  )

p4 <- ggplot(weekday_sales, aes(x = weekday_name, y = total_orders)) +
  geom_bar(stat = "identity", fill = "purple", alpha = 0.7) +
  geom_text(aes(label = comma(total_orders)), vjust = -0.5) +
  labs(title = "Nombre de Commandes par Jour de la Semaine",
       x = "Jour", y = "Nombre de Commandes") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p4)
ggsave("04_commandes_jour_semaine.png", width = 10, height = 6, dpi = 300)

cat("\n✓ 4 graphiques sauvegardés!\n\n")

# ============================================================================
# PARTIE 5: PRÉPARATION POUR LE DEEP LEARNING
# ============================================================================

cat("=== PRÉPARATION POUR DEEP LEARNING ===\n")

# Compléter la série temporelle (remplir les jours manquants)
ts_data <- daily_sales %>%
  complete(date = seq(min(date), max(date), by = "day")) %>%
  mutate(
    total_revenue = ifelse(is.na(total_revenue), 0, total_revenue),
    total_orders = ifelse(is.na(total_orders), 0, total_orders),
    avg_order_value = ifelse(is.na(avg_order_value), 0, avg_order_value),
    total_items = ifelse(is.na(total_items), 0, total_items)
  ) %>%
  arrange(date)

# Ajout de features temporelles
ts_data <- ts_data %>%
  mutate(
    day_of_week = wday(date),
    day_of_month = day(date),
    month = month(date),
    quarter = quarter(date),
    is_weekend = ifelse(day_of_week %in% c(1, 7), 1, 0),
    day_of_year = yday(date)
  )

# Features de lag (valeurs précédentes)
ts_data <- ts_data %>%
  mutate(
    revenue_lag1 = lag(total_revenue, 1),
    revenue_lag7 = lag(total_revenue, 7),
    revenue_lag14 = lag(total_revenue, 14),
    revenue_lag30 = lag(total_revenue, 30),
    orders_lag1 = lag(total_orders, 1),
    orders_lag7 = lag(total_orders, 7)
  )

# Moyennes mobiles
ts_data <- ts_data %>%
  mutate(
    revenue_ma7 = rollmean(total_revenue, k = 7, fill = NA, align = "right"),
    revenue_ma14 = rollmean(total_revenue, k = 14, fill = NA, align = "right"),
    revenue_ma30 = rollmean(total_revenue, k = 30, fill = NA, align = "right"),
    orders_ma7 = rollmean(total_orders, k = 7, fill = NA, align = "right")
  )

# Supprimer les lignes avec NA (dues aux lags)
ts_data_clean <- na.omit(ts_data)

cat("✓ Features créées:", ncol(ts_data_clean), "colonnes\n")
cat("✓ Données finales:", nrow(ts_data_clean), "jours\n\n")

# Sauvegarder les données préparées
write.csv(ts_data_clean, "donnees_preparees_deeplearning.csv", row.names = FALSE)
cat("✓ Données sauvegardées: donnees_preparees_deeplearning.csv\n\n")

# ============================================================================
# PARTIE 6: MODÉLISATION CLASSIQUE (AVANT DEEP LEARNING)
# ============================================================================

cat("=== MODÈLES DE PRÉDICTION CLASSIQUES ===\n\n")

# 6.1 Préparation pour modèles classiques
model_data <- ts_data_clean %>%
  select(total_revenue, day_of_week, day_of_month, month, quarter,
         is_weekend, revenue_lag1, revenue_lag7, revenue_lag30,
         revenue_ma7, revenue_ma30, orders_lag1, orders_lag7)

# Split train/test (80/20)
train_size <- floor(0.8 * nrow(model_data))
train_data <- model_data[1:train_size, ]
test_data <- model_data[(train_size + 1):nrow(model_data), ]

cat("Taille train:", nrow(train_data), "jours\n")
cat("Taille test:", nrow(test_data), "jours\n\n")

# 6.2 Modèle de Régression Linéaire
cat("--- Modèle 1: Régression Linéaire ---\n")
lm_model <- lm(total_revenue ~ ., data = train_data)
lm_pred <- predict(lm_model, newdata = test_data)

lm_mae <- mean(abs(lm_pred - test_data$total_revenue))
lm_rmse <- sqrt(mean((lm_pred - test_data$total_revenue)^2))
lm_mape <- mean(abs((test_data$total_revenue - lm_pred) / test_data$total_revenue)) * 100

cat("MAE:", round(lm_mae, 2), "R$\n")
cat("RMSE:", round(lm_rmse, 2), "R$\n")
cat("MAPE:", round(lm_mape, 2), "%\n\n")

# 6.3 Modèle Random Forest
cat("--- Modèle 2: Random Forest ---\n")
library(randomForest)

rf_model <- randomForest(total_revenue ~ ., data = train_data, 
                         ntree = 100, importance = TRUE)
rf_pred <- predict(rf_model, newdata = test_data)

rf_mae <- mean(abs(rf_pred - test_data$total_revenue))
rf_rmse <- sqrt(mean((rf_pred - test_data$total_revenue)^2))
rf_mape <- mean(abs((test_data$total_revenue - rf_pred) / test_data$total_revenue)) * 100

cat("MAE:", round(rf_mae, 2), "R$\n")
cat("RMSE:", round(rf_rmse, 2), "R$\n")
cat("MAPE:", round(rf_mape, 2), "%\n\n")

# Importance des variables
var_importance <- as.data.frame(importance(rf_model))
var_importance$Variable <- rownames(var_importance)

p5 <- ggplot(var_importance, aes(x = reorder(Variable, IncNodePurity), 
                                  y = IncNodePurity)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Importance des Variables - Random Forest",
       x = "Variable", y = "Importance") +
  theme_minimal()

print(p5)
ggsave("05_importance_variables.png", width = 10, height = 6, dpi = 300)

# 6.4 Comparaison des modèles
results_comparison <- data.frame(
  index = 1:length(test_data$total_revenue),
  actual = test_data$total_revenue,
  linear_regression = lm_pred,
  random_forest = rf_pred
)

p6 <- ggplot(results_comparison, aes(x = index)) +
  geom_line(aes(y = actual, color = "Réel"), size = 1) +
  geom_line(aes(y = linear_regression, color = "Régression Linéaire"), 
            size = 0.8, linetype = "dashed") +
  geom_line(aes(y = random_forest, color = "Random Forest"), 
            size = 0.8, linetype = "dotted") +
  labs(title = "Comparaison des Modèles de Prédiction",
       x = "Jours de Test", y = "Chiffre d'Affaires (R$)",
       color = "Modèle") +
  theme_minimal() +
  scale_color_manual(values = c("Réel" = "black", 
                                 "Régression Linéaire" = "blue",
                                 "Random Forest" = "red"))

print(p6)
ggsave("06_comparaison_modeles.png", width = 12, height = 6, dpi = 300)

# ============================================================================
# PARTIE 7: RÉSUMÉ ET RAPPORT
# ============================================================================

cat("\n=== RÉSUMÉ DES RÉSULTATS ===\n\n")

cat(" STATISTIQUES GÉNÉRALES:\n")
cat("- Période analysée:", min(orders$date), "à", max(orders$date), "\n")
cat("- Nombre de jours:", nrow(ts_data_clean), "\n")
cat("- CA total:", format(sum(payments$payment_value), big.mark = " "), "R$\n")
cat("- CA moyen/jour:", format(round(mean(daily_sales$total_revenue)), big.mark = " "), "R$\n")
cat("- Commandes totales:", format(nrow(orders), big.mark = " "), "\n\n")

cat(" PERFORMANCE DES MODÈLES:\n")
cat("Régression Linéaire:\n")
cat("  - MAE:", round(lm_mae, 2), "R$\n")
cat("  - RMSE:", round(lm_rmse, 2), "R$\n")
cat("  - MAPE:", round(lm_mape, 2), "%\n\n")

cat("Random Forest:\n")
cat("  - MAE:", round(rf_mae, 2), "R$\n")
cat("  - RMSE:", round(rf_rmse, 2), "R$\n")
cat("  - MAPE:", round(rf_mape, 2), "%\n\n")

# Sauvegarder le résumé
summary_df <- data.frame(
  Modele = c("Régression Linéaire", "Random Forest"),
  MAE = c(round(lm_mae, 2), round(rf_mae, 2)),
  RMSE = c(round(lm_rmse, 2), round(rf_rmse, 2)),
  MAPE = c(round(lm_mape, 2), round(rf_mape, 2))
)

write.csv(summary_df, "resultats_modeles.csv", row.names = FALSE)

cat(" FICHIERS CRÉÉS:\n")
cat("  1. donnees_preparees_deeplearning.csv\n")
cat("  2. resultats_modeles.csv\n")
cat("  3. 01_evolution_ca_quotidien.png\n")
cat("  4. 02_ca_mensuel.png\n")
cat("  5. 03_top_categories.png\n")
cat("  6. 04_commandes_jour_semaine.png\n")
cat("  7. 05_importance_variables.png\n")
cat("  8. 06_comparaison_modeles.png\n\n")

cat("=== ANALYSE TERMINÉE ===\n\n")
cat("PROCHAINE ÉTAPE: Deep Learning avec LSTM\n")
cat("Pour continuer, installez Keras: install.packages('keras')\n")
cat("Puis: library(keras); install_keras()\n")