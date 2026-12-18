library(tidyverse)

#Chargement des données brutes
products <- read_csv("data/raw/products.csv", show_col_types=FALSE)
stocks <- read_csv("data/raw/stocks.csv", show_col_types=FALSE)
sales <- read_csv("data/raw/sales.csv", show_col_types=FALSE)

#Contrôles qualité et nettoyage des catalogues
products_clean <- products |>
  distinct(product_id, .keep_all = TRUE) |>
  mutate(
    product_id = as.character(product_id),
    category = as.factor(category),
    unit_cost = as.numeric(unit_cost),
    unit_price = as.numeric(unit_price)
  ) |>
  filter(!is.na(product_id), unit_cost > 0, unit_price > 0)

stocks_clean <- stocks |>
  mutate(
    store_id = as.factor(store_id),
    product_id = as.character(product_id),
    stock_qty = as.numeric(stock_qty),
    reorder_level = as.numeric(reorder_level),
    stock_anomaly_flag = stock_qty < 0
  ) |>
  #On conserve la trace de l'anomalie tout en neutralisant le negatif pour le calcul
  mutate(stock_qty_clean = if_else(stock_qty < 0, 0, stock_qty))

#Nettoyage et typage des ventes
sales_audit <- sales |>
  mutate(
    sale_id = as.character(sale_id),
    sale_date = as.Date(sale_date),
    store_id = as.factor(store_id),
    product_id = as.character(product_id),
    qty_sold = as.numeric(qty_sold),
    discount_pct = as.numeric(discount_pct)
  )

message("Ventes avec qty_sold manquant : ", sum(is.na(sales_audit$qty_sold)))
message("Ventes avec remise > 50% : ", sum(sales_audit$discount_pct > 0.5, na.rm = TRUE))
message("Stocks négatifs détectés : ", sum(stocks_clean$stock_anomaly_flag, na.rm = TRUE))

sales_clean <- sales_audit |>
  filter(!is.na(qty_sold), qty_sold > 0) |>
  mutate(
    discount_pct = pmin(pmax(discount_pct, 0), 1),
    high_discount = discount_pct > 0.5,
    month = floor_date(sale_date, "month")
  )


#Jointure et calcul des métriques métier 
sales_enriched <- sales_clean |>
  left_join(products_clean, by="product_id") |>
  left_join(stocks_clean, by=c("store_id", "product_id")) |>
  mutate(
    gross_revenue = qty_sold * unit_price,
    net_unit_price = unit_price * (1 - discount_pct),
    net_revenue = qty_sold * net_unit_price,
    total_cost = qty_sold * unit_cost, 
    gross_margin = net_revenue - total_cost,
    margin_rate = if_else(net_revenue > 0, gross_margin / net_revenue, NA_real_),
    margin_status = case_when(
      gross_margin < 0 ~ "Marge négative",
      margin_rate < 0.15 ~ "Marge faible",
      TRUE ~ "Saine"
    ),
    reorder_alert = stock_qty_clean <= reorder_level
    
  )

#Sauvegarde des sorties préparées 
write_rds(sales_enriched, "data/processed/sales_enriched.rds")
write_rds(stocks_clean, "data/processed/stocks_clean.rds")
write_csv(sales_enriched, "data/processed/sales_enriched.csv")

glimpse(sales_enriched)
message("Préparation terminée : fichiers enregistrés dans data/processed/")