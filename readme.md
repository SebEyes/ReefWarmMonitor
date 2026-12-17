# Mayotte Reef Temp Monitor

**Mayotte Reef Temp Monitor** est une application web interactive développée avec [Shiny pour R](https://shiny.rstudio.com/). Elle permet de visualiser et d'explorer des mesures de température et de profondeur collectées par des sondes dans le lagon de Mayotte (océan Indien).

## Accès en ligne

Une version déployée de l'application est disponible ici : [Mayotte Reef Temp Monitor](https://sebeyes.shinyapps.io/MayotteReefTempMonitor_V2-6).

## Fonctionnalités

- **Visualisation interactive des séries temporelles**
  - Sélection d'une station (ou de toutes les stations).
  - Filtrage par plage de dates.
  - Agrégation temporelle : quotidienne, mensuelle ou annuelle.
  - Affichage de la température ou de la profondeur, avec valeurs min/moyenne/max.
- **Analyse temporelle**
  - Graphique d'autocorrélation (ACF) pour la variable sélectionnée.
- **Export des données**
  - Aperçu et téléchargement des données filtrées au format CSV.
- **Import de nouvelles données**
  - Chargement d'un fichier CSV avec choix du séparateur, du format décimal et des colonnes (temps, température, profondeur).
  - Prise en charge des profondeurs saisies en bar (conversion en mètres).
  - Contrôles de cohérence et détection de valeurs aberrantes avant validation.
  - Ajout des données dans la base HDF5 de l'application.
- **Suivi des imports**
  - Historique des ajouts (`data/historic.csv`).
  - Téléchargement d'une sauvegarde de la base HDF5.
  - Suppression du dernier ajout enregistré.

## Structure du dépôt

- `app.R` : point d'entrée de l'application Shiny (UI + serveur).
- `code/code_dependencies/` : modules R utilisés par l'application.
  - `00-read-write_HDF5.R` : lecture/écriture/suppression de données dans le fichier HDF5.
  - `01-temporal_selection.R` : filtrage temporel et agrégation des données.
  - `02-graph_display.R` : graphiques de séries temporelles et aperçu des nouvelles données.
  - `03-ACF_plot.R` : calcul et affichage de l'autocorrélation.
  - `04-ui.R` : éléments d'interface et thème personnalisé.
  - `05-new_data_file_cleaning.R` : nettoyage, mise en forme et contrôles des fichiers importés.
  - `06-Data_addition_tracking.R` : traçabilité des ajouts de données.
  - `ACF_plot.R` : script ACF complémentaire présent dans le dépôt.
- `data/` : données utilisées par l'application.
  - `data_station.h5` : base de données principale (HDF5).
  - `data_station - save.h5` : copie de sauvegarde.
  - `historic.csv` : historique des imports.
- `docs/` : documentation.
  - `UX_explication.pptx` : support de présentation de l'expérience utilisateur.
- `www/` : ressources statiques (CSS, logos/images).
- `readme.md` : documentation du projet.
- `ReefWarmMonitor.Rproj` : fichier projet RStudio.
- `.gitignore` : fichiers exclus du suivi Git.

## Exécution en local

### Prérequis

- [R](https://cran.r-project.org/)
- [RStudio](https://posit.co/download/rstudio-desktop/) (recommandé)

Installer les packages R nécessaires :

```r
install.packages(c(
  "shiny", "dplyr", "tidyr", "rhdf5", "ggplot2", "lubridate",
  "ggthemes", "dipsaus", "waiter", "DT", "bslib", "shinyBS", "shinyjs",
  "reshape2", "stringr"
))
```

> Remarque : selon votre environnement, `rhdf5` peut nécessiter une installation via Bioconductor (`BiocManager::install("rhdf5")`).

### Lancer l'application

1. Ouvrir le projet dans RStudio (`ReefWarmMonitor.Rproj`).
2. Ouvrir `app.R`.
3. Cliquer sur **Run App** (ou exécuter `shiny::runApp()`).

## Notes sur les données

- La base principale est stockée dans `data/data_station.h5`.
- Les imports validés sont ajoutés à cette base et journalisés dans `data/historic.csv`.
- L'application propose un contrôle des valeurs avant import (température et profondeur).

## Contributeurs

Développé par Sébastien Lhoumeau, avec le soutien de Vyctoria Marillac.
