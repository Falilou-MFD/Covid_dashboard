# Tableau de bord COVID-19 (Shiny)

Application web interactive développée avec **R** et **Shiny** pour explorer les données de la COVID-19 : évolution dans le temps, comparaisons entre pays et continents, cartes interactives et analyses croisées avec des indicateurs socio-économiques et de santé.

Projet d'origine : Licence 1 BD — Langage R (Mouhamadou Falilou Diagné, 2024). Cette branche **V2** est une refonte corrigée et enrichie de l'application.

## Aperçu des fonctionnalités

- **Vue d'ensemble** : indicateurs clés (cas cumulés, décès cumulés, nouveaux cas sur la période, taux de létalité), courbe d'évolution de la variable choisie (avec lissage 7 jours optionnel), nuage de points, boîtes à moustaches par continent et comparaison des nouveaux cas / décès par continent (facettes).
- **Tableau des données** : tableau filtrable et paginé (DataTables en français).
- **Carte par pays** : choroplèthe mondiale interactive (cas cumulés par pays sur la période, survol détaillé).
- **Carte par continent** : choroplèthe des continents avec agrégats corrects.
- **Analyses croisées** : décès pour 100 000 habitants vs mortalité cardiovasculaire et vs prévalence du diabète (par pays, avec tendance), et évolution des décès pour 100 000 habitants du pays sélectionné.

### Filtres (barre latérale)

- **Continent** : « Tous » ou un continent ; la liste des pays se met à jour automatiquement.
- **Pays** : pays analysé pour la courbe, le nuage de points, le tableau et la 3ᵉ analyse croisée.
- **Période** : plage de dates (par défaut toute la période disponible : 23/01/2020 → 12/06/2022).
- **Variable** : 9 variables au choix (cas, décès, population, âge, pauvreté, mortalité cardiovasculaire, diabète).

## Structure du projet

```
Covid_dashboard/
├── app.R                     # Application Shiny (UI + serveur)
├── R/
│   └── data.R                # Chargement, nettoyage et agrégation des données
├── data/
│   ├── Covid_data.csv        # Jeu de données source (séparateur « ; », 25 colonnes)
│   └── covid_clean.rds       # Cache nettoyé (0,4 Mo, chargé en ~0,4 s)
├── docs/
│   └── Creation_app_avec_shiny.docx   # Rapport de projet d'origine
├── deploy_shinyapps.R        # Script de déploiement shinyapps.io
├── README.md
└── .gitignore
```

> L'application charge en priorité `data/covid_clean.rds` (rapide, utilisé aussi en ligne). Si le CSV est modifié, régénérer le cache :
> `Rscript -e "source('R/data.R'); build_rds_cache()"`

## Prérequis

- R ≥ 4.2 (testé avec R 4.6.2)
- Packages R :

```r
install.packages(c("shiny", "shinydashboard", "dplyr", "ggplot2", "plotly", "DT", "rsconnect"))
```

## Lancement

Depuis R ou RStudio, dans le dossier du projet :

```r
shiny::runApp()
```

Ou en ligne de commande :

```sh
Rscript -e "shiny::runApp('.')"
```

Le chemin des données est résolu automatiquement par rapport au dossier de l'application : aucune installation ni `setwd()` n'est nécessaire.

## Déploiement en ligne (shinyapps.io — gratuit)

1. Créer un compte gratuit sur <https://www.shinyapps.io>.
2. Copier le jeton d'API depuis <https://www.shinyapps.io/admin/#/tokens> (bouton « Show secret »).
3. Définir les variables d'environnement puis lancer le script :

```powershell
$env:SHINYAPPS_ACCOUNT="nom-du-compte"
$env:SHINYAPPS_TOKEN="..."
$env:SHINYAPPS_SECRET="..."
Rscript deploy_shinyapps.R
```

L'application sera disponible à l'adresse `https://<nom-du-compte>.shinyapps.io/covid-dashboard/`.
L'offre gratuite shinyapps.io inclut 25 heures d'activité par mois ; l'application se met en veille automatiquement quand elle n'est pas utilisée (le premier chargement peut prendre quelques secondes).

## Données

- **Source** : `data/Covid_data.csv` — 193 573 lignes × 25 colonnes (données type *Our World in Data*, du 23/01/2020 au 12/06/2022).
- **Nettoyage** : seules 12 colonnes (plus `iso_code` pour la carte) sont utilisées ; les lignes incomplètes sur ces colonnes sont supprimées → **95 304 lignes, 122 pays**.
- Les lignes agrégées sans continent (`World`, `European Union`, `High income`, etc.) sont exclues automatiquement.
- Deux cellules de `total_cases` écrites au format français (`5,00E+05`, `1,00E+05` pour la Libye et le Rwanda) sont converties proprement (en V1, celle du Rwanda devenait `NA` après `as.numeric()`).

## Améliorations apportées en V2

- **Portabilité** : plus de `setwd()` codé en dur ; données déplacées dans `data/`, code de préparation isolé dans `R/data.R`.
- **Correction du pipeline** : suppression de l'écrasement de `data_aggregated`, utilisation des `new_cases` / `new_deaths` d'origine, agrégation réelle par continent.
- **Facettes corrigées** : une seule courbe agrégée par continent (au lieu de lignes en zigzag reliant les pays), réactives à la période.
- **Cartes réactives et exactes** : respectent la période (et le continent pour la carte par pays) ; la carte continent n'additionne plus des cumuls journaliers et s'affiche réellement (chaque pays est colorié selon les totaux de son continent, appariement fiable par codes ISO-3 au lieu de `locationmode = "continent names"`, non supporté par Plotly).
- **Graphiques cohérents** : boîtes à moustaches comparant les pays d'un continent, analyses croisées par pays avec tendance (au lieu d'une unique série constante pour un seul pays), `get()` remplacé par `.data[[...]]`, `size` remplacé par `linewidth`.
- **Nouveautés** : KPI (valueBox), lissage 7 jours, taux de létalité et taux pour 100 000 habitants, contrôles DataTables en français, `checkboxInput` de lissage, titres et libellés homogènes.
- **Nettoyage** : suppression des dépendances inutilisées (`leaflet`, `sf`, `rnaturalearth`, `rnaturalearthdata`), correction de la coquille « Nnouveaux décès ».

## Limites

- Les données s'arrêtent au 12/06/2022 et ne sont pas mises à jour automatiquement.
- Après nettoyage, 122 pays seulement restent couverts (les indicateurs comme la pauvreté extrême ou la prévalence du diabète manquent pour de nombreux pays).
- Les « cas totaux » sur une période commençant après le début de la pandémie représentent le cumul au terme de la période sélectionnée.

## Auteur

Mouhamadou Falilou Diagné — [GitHub](https://github.com/Falilou-MFD)
