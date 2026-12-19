library(tidyverse)

#Chargement des données brutes depuis data/brute/ (sans modification)
produits <- read_csv("data/brute/products.csv", show_col_types = FALSE)
stocks   <- read_csv("data/brute/stocks.csv", show_col_types = FALSE)
ventes   <- read_csv("data/brute/sales.csv", show_col_types = FALSE)

#Contrôles qualité et nettoyage des catalogues
produits_propres <- produits |>
  distinct(product_id, .keep_all = TRUE) |>
  mutate(
    product_id = as.character(product_id),
    categorie  = as.factor(categorie),
    cout_unit  = as.numeric(cout_unit),
    prix_unit  = as.numeric(prix_unit)
  ) |>
  filter(!is.na(product_id), cout_unit > 0, prix_unit > 0)

stocks_propres <- stocks |>
  mutate(
    store_id            = as.factor(store_id),
    product_id          = as.character(product_id),
    stock_qty           = as.numeric(stock_qty),
    niveau_reap         = as.numeric(niveau_reap),
    anomalie_stock_flag = stock_qty < 0
  ) |>
  # On conserve la trace de l'anomalie tout en neutralisant le négatif pour le calcul
  mutate(stock_qty_propre = if_else(stock_qty < 0, 0, stock_qty))

#Nettoyage et typage des ventes
ventes_audit <- ventes |>
  mutate(
    sale_id    = as.character(sale_id),
    sale_date  = as.Date(sale_date),
    store_id   = as.factor(store_id),
    product_id = as.character(product_id),
    qty_vendue = as.numeric(qty_vendue),
    remise_pct = as.numeric(remise_pct)
  )

message("Ventes avec qty_vendue manquant : ", sum(is.na(ventes_audit$qty_vendue)))
message("Ventes avec remise > 50 % : ", sum(ventes_audit$remise_pct > 0.5, na.rm = TRUE))
message("Stocks négatifs détectés : ", sum(stocks_propres$anomalie_stock_flag, na.rm = TRUE))

ventes_propres <- ventes_audit |>
  filter(!is.na(qty_vendue), qty_vendue > 0) |>
  mutate(
    remise_pct     = pmin(pmax(remise_pct, 0), 1),
    remise_elevee  = remise_pct > 0.5,
    mois           = floor_date(sale_date, "month")
  )

#Jointures et calcul des métriques métier (en FCFA)
ventes_enrichies <- ventes_propres |>
  left_join(produits_propres, by = "product_id") |>
  left_join(stocks_propres, by = c("store_id", "product_id")) |>
  mutate(
    ca_brut_fcfa = qty_vendue * prix_unit,
    prix_unitaire_net = prix_unit * (1 - remise_pct),
    ca_net_fcfa   = round(qty_vendue * prix_unitaire_net),
    cout_total_fcfa  = round(qty_vendue * cout_unit),
    marge_brute_fcfa = ca_net_fcfa - cout_total_fcfa,
    taux_marge_reel  = if_else(ca_net_fcfa > 0, marge_brute_fcfa / ca_net_fcfa, NA_real_),
    statut_marge    = case_when(
      marge_brute_fcfa < 0  ~ "Marge négative",
      taux_marge_reel < 0.15 ~ "Marge faible",
      TRUE                   ~ "Saine"
    ),
    alerte_reappro    = stock_qty_propre <= niveau_reap
  )

#Sauvegarde des sorties préparées
dir.create("data/traiter", recursive = TRUE, showWarnings = FALSE)
write_rds(ventes_enrichies, "data/traiter/ventes_enrichies.rds")
write_rds(stocks_propres,   "data/traiter/stocks_propres.rds")
write_csv(ventes_enrichies, "data/traiter/ventes_enrichies.csv")

#Contrôles rapides de cohérence
stopifnot(
  nrow(ventes_enrichies) > 0,
  all(!is.na(ventes_enrichies$marge_brute_fcfa))
)

glimpse(ventes_enrichies)
message("Préparation terminée : fichiers enregistrés dans data/processed/ (unité : FCFA)")
