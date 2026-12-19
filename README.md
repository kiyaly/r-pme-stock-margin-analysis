#Analyse des stocks et des marges d'une PME (R / tidyverse)

Mini-projet d'analyse exploratoire et de contrôle de gestion réalisé en *R* 
dans le prolongement de la formation Udemy *Programmer en R pour la Data Science de A à Z* [Certificat de fin de formation](https://ude.my/UC-a3841126-4a7e-4b8f-9a8f-2bb659c2ae66). 
L'objectif est de transformer des données brutes de catalogue, d'inventaire et de ventes en indicateurs 
fiables pour détecter les remises destructrices de marge et les anomalies de stock.

#Problématique métier -------------------------------------------------

Une PME multi-magasins (`Magasin_A`, `Magasin_B`, `Magasin_C`) doit arbitrer entre volume de ventes, 
politique de remise et réapprovisionnement :
* Identifier les transactions à **marge négative** ou **marge faible** (notamment liées aux remises élevées).
* Séparer les **erreurs d'inventaire** (stocks négatifs) des vrais besoins de réapprovisionnement.
* Fournir une lecture synthétique exploitable par la direction.

##Structure du dépôt

```text
r-pme-stock-margin-analysis/
+-- README.md
+-- .gitignore
+-- data/
¦   +-- brute/                  # Données brutes générées (jamais modifiées)
¦   +-- traiter/                # Jeux enrichis (ventes_enrichies.rds/.csv, stocks_propres.rds)
+-- R/
¦   +-- 00_generate_data.R      # Génération reproductible des données PME (FCFA) + anomalies
¦   +-- 01_data_prep.R          # Audit, nettoyage, jointures et calcul des marges (FCFA)
¦   +-- 02_eda_margins.R        # Synthèses, exports CSV et graphiques ggplot2
+-- reports/
¦   +-- executive_report.qmd    # Rapport de synthèse (optionnel)
+-- outputs/
    +-- marge_par_categorie.csv
    +-- figures/
        +-- 01_ca_marge_mensuel.png
        +-- 02_taux_marge_boxplot.png
        +-- 02_taux_marge_boxplot_zoom.png
        +-- 03_statut_marge_par_magasin.png
        +-- 04_audit_stocks_par_magasin.png
