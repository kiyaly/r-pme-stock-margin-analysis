library(tidyverse)

set.seed(42)

# 1. Catalogue produits
products <- tibble(
  product_id = sprintf("P%03d", 1:50),
  category = sample(c("Alimentaire", "Hygiène", "Électronique", "Maison"), 50, replace = TRUE),
  unit_cost = round(runif(50, 2, 120), 2),
  margin_rate = runif(50, 0.15, 0.65),
  unit_price = round(unit_cost * (1 + margin_rate), 2)
) |>
  select(-margin_rate)

# 2. Stocks par magasin
stores <- c("Magasin_A", "Magasin_B", "Magasin_C")
stocks <- expand_grid(store_id = stores, product_id = products$product_id) |>
  mutate(
    stock_qty = sample(0:150, n(), replace = TRUE),
    reorder_level = sample(10:35, n(), replace = TRUE)
  )

# 3. Ventes sur 12 mois
sales <- tibble(
  sale_id = sprintf("S%05d", 1:1500),
  sale_date = sample(seq.Date(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"), 1500, replace = TRUE),
  store_id = sample(stores, 1500, replace = TRUE),
  product_id = sample(products$product_id, 1500, replace = TRUE),
  qty_sold = sample(1:15, 1500, replace = TRUE),
  discount_pct = sample(c(0, 0, 0, 0.05, 0.10, 0.25), 1500, replace = TRUE)
)

# 4. Injection d'anomalies réalistes (à détecter en Étape 3 et 4)
sales$qty_sold[sample(1:nrow(sales), 12)] <- NA
sales$discount_pct[sample(1:nrow(sales), 8)] <- 0.85   # remises excessives -> marge négative
stocks$stock_qty[sample(1:nrow(stocks), 5)] <- -10     # erreur de saisie d'inventaire

# 5. Sauvegarde dans data/raw/
write_csv(products, "data/raw/products.csv")
write_csv(stocks, "data/raw/stocks.csv")
write_csv(sales, "data/raw/sales.csv")

message("Données générées avec succès dans data/raw/")
