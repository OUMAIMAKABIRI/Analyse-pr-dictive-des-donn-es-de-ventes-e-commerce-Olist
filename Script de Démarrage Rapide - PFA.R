# ============================================================================
# SCRIPT DE DÉMARRAGE RAPIDE - PROJET PFA
# Dossier: C:\Users\MSI\PFA
# ============================================================================

# ÉTAPE 1: Définir le dossier de travail
# ============================================================================
setwd("C:/Users/MSI/PFA")

# Vérifier où on est
cat("📂 Répertoire de travail:", getwd(), "\n\n")

# Lister les fichiers présents
cat("📄 Fichiers disponibles:\n")
fichiers <- list.files()
print(fichiers)
cat("\n")

# ============================================================================
# ÉTAPE 2: Chargement des fichiers CSV
# ============================================================================

cat("=== CHARGEMENT DES DONNÉES ===\n\n")

# Customers
if(file.exists("olist_customers_dataset.csv")) {
  customers <- read.csv("olist_customers_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Customers:", nrow(customers), "lignes,", ncol(customers), "colonnes\n")
} else {
  cat("✗ olist_customers_dataset.csv non trouvé\n")
}

# Orders
if(file.exists("olist_orders_dataset.csv")) {
  orders <- read.csv("olist_orders_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Orders:", nrow(orders), "lignes,", ncol(orders), "colonnes\n")
} else {
  cat("✗ olist_orders_dataset.csv non trouvé\n")
}

# Order Items
if(file.exists("olist_order_items_dataset.csv")) {
  order_items <- read.csv("olist_order_items_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Order Items:", nrow(order_items), "lignes,", ncol(order_items), "colonnes\n")
} else {
  cat("✗ olist_order_items_dataset.csv non trouvé\n")
}

# Products
if(file.exists("olist_products_dataset.csv")) {
  products <- read.csv("olist_products_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Products:", nrow(products), "lignes,", ncol(products), "colonnes\n")
} else {
  cat("✗ olist_products_dataset.csv non trouvé\n")
}

# Payments
if(file.exists("olist_order_payments_dataset.csv")) {
  payments <- read.csv("olist_order_payments_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Payments:", nrow(payments), "lignes,", ncol(payments), "colonnes\n")
} else {
  cat("✗ olist_order_payments_dataset.csv non trouvé\n")
}

# Sellers
if(file.exists("olist_sellers_dataset.csv")) {
  sellers <- read.csv("olist_sellers_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Sellers:", nrow(sellers), "lignes,", ncol(sellers), "colonnes\n")
} else {
  cat("✗ olist_sellers_dataset.csv non trouvé\n")
}

# Geolocation
if(file.exists("olist_geolocation_dataset.csv")) {
  geolocation <- read.csv("olist_geolocation_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Geolocation:", nrow(geolocation), "lignes,", ncol(geolocation), "colonnes\n")
} else {
  cat("✗ olist_geolocation_dataset.csv non trouvé\n")
}

# Reviews
if(file.exists("olist_order_reviews_dataset.csv")) {
  reviews <- read.csv("olist_order_reviews_dataset.csv", stringsAsFactors = FALSE)
  cat("✓ Reviews:", nrow(reviews), "lignes,", ncol(reviews), "colonnes\n")
} else {
  cat("✗ olist_order_reviews_dataset.csv non trouvé\n")
}

# Category Translation
if(file.exists("product_category_name_translation.csv")) {
  category_translation <- read.csv("product_category_name_translation.csv", stringsAsFactors = FALSE)
  cat("✓ Category Translation:", nrow(category_translation), "lignes,", ncol(category_translation), "colonnes\n")
} else {
  cat("✗ product_category_name_translation.csv non trouvé\n")
}

cat("\n=== CHARGEMENT TERMINÉ ===\n\n")

# ============================================================================
# ÉTAPE 3: Aperçu rapide des données
# ============================================================================

cat("=== APERÇU DES DONNÉES PRINCIPALES ===\n\n")

if(exists("orders")) {
  cat("--- ORDERS (Commandes) ---\n")
  cat("Colonnes:", paste(names(orders), collapse = ", "), "\n")
  print(head(orders, 3))
  cat("\n")
}

if(exists("order_items")) {
  cat("--- ORDER ITEMS (Articles commandés) ---\n")
  cat("Colonnes:", paste(names(order_items), collapse = ", "), "\n")
  print(head(order_items, 3))
  cat("\n")
}

if(exists("payments")) {
  cat("--- PAYMENTS (Paiements) ---\n")
  cat("Colonnes:", paste(names(payments), collapse = ", "), "\n")
  print(head(payments, 3))
  cat("\n")
}

# ============================================================================
# ÉTAPE 4: Statistiques rapides
# ============================================================================

cat("=== STATISTIQUES RAPIDES ===\n\n")

if(exists("orders")) {
  cat(" Nombre total de commandes:", nrow(orders), "\n")
  cat(" Période des données:\n")
  if("order_purchase_timestamp" %in% names(orders)) {
    dates <- as.Date(substr(orders$order_purchase_timestamp, 1, 10))
    cat("   - Première commande:", min(dates, na.rm = TRUE), "\n")
    cat("   - Dernière commande:", max(dates, na.rm = TRUE), "\n")
  }
}

if(exists("payments")) {
  cat("\nStatistiques de paiement:\n")
  if("payment_value" %in% names(payments)) {
    cat("   - Montant total:", format(sum(payments$payment_value, na.rm = TRUE), big.mark = " "), "R$\n")
    cat("   - Montant moyen:", round(mean(payments$payment_value, na.rm = TRUE), 2), "R$\n")
    cat("   - Montant médian:", round(median(payments$payment_value, na.rm = TRUE), 2), "R$\n")
  }
}

if(exists("customers")) {
  cat("\n Nombre de clients uniques:", length(unique(customers$customer_id)), "\n")
}

if(exists("products")) {
  cat(" Nombre de produits:", nrow(products), "\n")
}

cat("\n")

# ============================================================================
# ÉTAPE 5: Vérification de la qualité des données
# ============================================================================

cat("=== VÉRIFICATION QUALITÉ DES DONNÉES ===\n\n")

verifier_na <- function(df, nom) {
  if(exists(nom)) {
    cat("Dataset:", nom, "\n")
    na_count <- colSums(is.na(df))
    if(sum(na_count) > 0) {
      cat("⚠Colonnes avec valeurs manquantes:\n")
      print(na_count[na_count > 0])
    } else {
      cat("✓ Aucune valeur manquante\n")
    }
    cat("\n")
  }
}

if(exists("orders")) verifier_na(orders, "orders")
if(exists("payments")) verifier_na(payments, "payments")
if(exists("order_items")) verifier_na(order_items, "order_items")

# ============================================================================
# ÉTAPE 6: Prêt pour l'analyse!
# ============================================================================

cat("=== DONNÉES CHARGÉES AVEC SUCCÈS ===\n\n")
cat("Vous pouvez maintenant:\n")
cat("1. Explorer les données: View(orders), summary(payments)\n")
cat("2. Créer des visualisations\n")
cat("3. Lancer le script d'analyse complète\n")
cat("4. Commencer le Deep Learning!\n\n")

# Sauvegarder l'environnement (optionnel)
cat(" Voulez-vous sauvegarder l'environnement?\n")
cat("   Exécutez: save.image('mon_projet.RData')\n")
cat("   Pour recharger: load('mon_projet.RData')\n")