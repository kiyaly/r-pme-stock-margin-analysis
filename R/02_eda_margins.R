library(tidyverse)
library(scales)

#Chargement des donnees preparees
ventes_enrichies <- read_rds("data/traiter/ventes_enrichies.rds")
stocks_propres <- read_rds("data/traiter/stocks_propres.rds")

#Synthese globale et indicateurs cles (KPIs)
kpi_synthese <- ventes_enrichies |>
  summarise(
    nb_transactions = n(),
    ca_net_total_fcfa = sum(ca_net_fcfa, na.rm = TRUE),
    marge_totale_fcfa = sum(marge_brute_fcfa, na.rm = TRUE),
    taux_marge_global = marge_totale_fcfa / ca_net_total_fcfa,
    taux_marge_mediam = median(taux_marge_reel, na.rm = TRUE),
    nb_marge_negatives =  sum(statut_marge == "Marge négative", na.rm =TRUE),
    nb_remise_elevees = sum(remise_elevee, na.rm = TRUE)
    
  )
print(kpi_synthese)


#Synthese par categorie
marge_par_categorie <- ventes_enrichies |>
  group_by(categorie) |>
  summarise(
    ca_net_fcfa = sum(ca_net_fcfa, na.rm = TRUE),
    marge_brute_fcfa = sum(marge_brute_fcfa, na.rm = TRUE),
    taux_marge_pct = marge_brute_fcfa / ca_net_fcfa,
    nb_tx_negatives = sum(statut_marge == "Marge négative", na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(marge_brute_fcfa))

write_csv(marge_par_categorie, "outputs/marge_par_categorie.csv")


#Top 10 des transactions les plus problematiques (Audit métier)
top_anomalies_marge <- ventes_enrichies |>
  filter(statut_marge == "Marge négative" | remise_elevee) |>
  arrange(marge_brute_fcfa) |>
  select(
    sale_id, sale_date, store_id, product_id, categorie, qty_vendue, remise_pct, ca_net_fcfa, marge_brute_fcfa
  ) |>
  slice_head(n=10)

print(top_anomalies_marge)


#graphique 1: Evolution mensuelle du CA net et de la marge brute
p_mensuel <- ventes_enrichies |>
  group_by(mois) |>
  summarise(
    'CA net' = sum(ca_net_fcfa, na.rm = TRUE),
    'Marge brute' = sum(marge_brute_fcfa, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(cols = c('CA net', 'Marge brute'), names_to = "indicateur", values_to = "montant") |>
  ggplot(aes(x = mois, y = montant, color= indicateur)) + geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_y_continuous(labels = label_number(big.mark = " ", suffix = " FCFA")) +
  labs(
    title = "Evolution mensuelle du CA net et de la marge brute",
    subtitle = "Lecture conjointe pour repérer les mois où les remises érodent la rentabilités (en FCFA)",
    x = NULL,
    y = "Montant (FCFA)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

ggsave("outputs/figures/01_ca_marge_mensuel.png", p_mensuel, width = 9.5, height = 5, dpi = 300)



#Graphique 2: Dispersion des taux de marge par categorie (boxplot + mediane)
p_boxplot <- ventes_enrichies |>
  filter(!is.na(taux_marge_reel)) |>
  ggplot(aes(x= reorder(categorie, taux_marge_reel, median), y = taux_marge_reel, fill=categorie)) +
  geom_boxplot(outlier.alpha = 0.35, show.legend = FALSE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "firebrick", linewidth = 0.8) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  coord_flip() +
  labs(
    title = "Dispersion du taux de marge par catégorie",
    subtitle = "La mediane résiste aux valeurs extrêmes ; la ligne rouge marque la perte nette (0 %)",
    x = NULL,
    y = "Taux de marge"
  ) + theme_minimal(base_size = 12)

ggsave("outputs/figures/02_taux_marge_boxplot.png", p_boxplot, width = 8.5, height = 4.8, dpi = 300)


#Graphique 3 : Repartition des statuts de marge par magasin
p_statut_magasin <- ventes_enrichies |>
  count(store_id, statut_marge) |>
  ggplot(aes(x = store_id, y = n, fill = statut_marge)) +
  geom_col(position = "fill") +
  facet_wrap(~store_id, scales = "free_x", nrow = 1) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion des statuts de marge par magasin",
    subtitle = "Identification rapide des points de vente exposés aux marges faibles ou négatives",
    x = NULL,
    y = "Part des transactions",
    fill = "Statut"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "top"
  )

ggsave("outputs/figures/03_statut_marge_par_magasin.png", p_statut_magasin, width = 9, height = 4.5, dpi = 300)

#Graphique 4 : Audit des stocks (anomalies negatives et alertes réapprovisionnement)
p_audit_stocks <- stocks_propres |>
  mutate(
    etat_stock = case_when(
      anomalie_stock_flag              ~ "Stock négatif (erreur saisie)",
      stock_qty_propre <= niveau_reap  ~ "Sous seuil de réapprovisionnement",
      TRUE                             ~ "Niveau normal"
    )
  ) |>
  count(store_id, etat_stock) |>
  ggplot(aes(x = store_id, y = n, fill = etat_stock)) +
  geom_col(position = "dodge") +
  labs(
    title = "Audit des stocks par magasin",
    subtitle = "Isolement des erreurs d'inventaire avant tout calcul de couverture",
    x = NULL,
    y = "Nombre de références (SKU)",
    fill = "État du stock"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

ggsave("outputs/figures/04_audit_stocks_par_magasin.png", p_audit_stocks, width = 8.5, height = 4.8, dpi = 300)

message("EDA terminée : graphiques enregistrés dans outputs/figures/")