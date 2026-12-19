library(tidyverse)

set.seed(42)

#Création du dossier de sortie
dir.create("data/brute", recursive = TRUE, showWarnings = FALSE)

#Catalogue produits (montants en FCFA)
products <- tibble(
  product_id = sprintf("P%03d", 1:50),
  categorie  = sample(c("Alimentaire", "Hygiene", "Electronique", "Maison"), 50, replace = TRUE),
  cout_unit  = round(runif(50, 1000, 75000) / 100) * 100,
  taux_marge = runif(50, 0.15, 0.65),
  prix_unit  = round((cout_unit * (1 + taux_marge)) / 100) * 100
) |>
  select(-taux_marge)

#Stocks par magasin
stores <- c("Magasin_A", "Magasin_B", "Magasin_C")
stocks <- expand_grid(store_id = stores, product_id = products$product_id) |>
  mutate(
    stock_qty   = sample(0:150, n(), replace = TRUE),
    niveau_reap = sample(10:35, n(), replace = TRUE)
  )

#Ventes sur 12 mois
sales <- tibble(
  sale_id    = sprintf("S%05d", 1:1500),
  sale_date  = sample(seq.Date(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"), 1500, replace = TRUE),
  store_id   = sample(stores, 1500, replace = TRUE),
  product_id = sample(products$product_id, 1500, replace = TRUE),
  qty_vendue = sample(1:15, 1500, replace = TRUE),
  remise_pct = sample(c(0, 0, 0, 0.05, 0.10, 0.25), 1500, replace = TRUE)
)

#Injection d'anomalies réalistes
sales$qty_vendue[sample(1:nrow(sales), 12)] <- NA
sales$remise_pct[sample(1:nrow(sales), 8)] <- 0.85   # remises excessives -> marge négative
stocks$stock_qty[sample(1:nrow(stocks), 5)] <- -10     # erreur de saisie d'inventaire

#Sauvegarde dans data/brute/
write_csv(products, "data/brute/products.csv")
write_csv(stocks, "data/brute/stocks.csv")
write_csv(sales, "data/brute/sales.csv")

message("Données générées avec succès dans data/brute/ (unité : FCFA)")
