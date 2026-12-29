# Chargement, nettoyage et agrégation des données COVID-19 --------------------

# Colonnes utilisées par l'application (sur les 25 du fichier source)
required_cols <- c(
  "iso_code", "continent", "location", "date",
  "total_cases", "new_cases", "total_deaths", "new_deaths", "population",
  "aged_65_older", "extreme_poverty", "cardiovasc_death_rate", "diabetes_prevalence"
)

# Convertit une colonne texte en numérique. Le CSV source contient quelques
# cellules au format français ("5,00E+05", "1,00E+05") qu'il faut corriger.
parse_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA")] <- NA_character_
  suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}

# Localise le fichier de données dans le projet (cache RDS prioritaire s'il
# existe, sinon le CSV source).
find_data_file <- function(app_dir = ".") {
  candidates <- file.path(app_dir, c(
    "data/covid_clean.rds", "covid_clean.rds",
    "data/Covid_data.csv", "data/covid_data.csv",
    "Covid_data.csv", "covid_data.csv"
  ))
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0) {
    stop("Fichier de données introuvable : placez 'Covid_data.csv' dans le dossier 'data/'.")
  }
  found[1]
}

# Lit le CSV, ne garde que les colonnes utiles, convertit les types et
# supprime les lignes incomplètes (même logique que la V1 : 95 304 lignes,
# 122 pays). Renvoie un data.frame trié par pays puis par date.
# Si le chemin pointe vers un fichier .rds, le lit directement.
load_covid_data <- function(path = find_data_file()) {
  if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    return(readRDS(path))
  }

  header <- strsplit(readLines(path, n = 1, warn = FALSE), ";", fixed = TRUE)[[1]]
  col_classes <- ifelse(header %in% required_cols, "character", "NULL")

  raw <- utils::read.table(
    path, sep = ";", header = TRUE, quote = "", comment.char = "",
    colClasses = col_classes, na.strings = c("NA", ""), check.names = FALSE,
    stringsAsFactors = FALSE
  )

  missing_cols <- setdiff(required_cols, names(raw))
  if (length(missing_cols) > 0) {
    stop("Colonnes manquantes dans le fichier : ", paste(missing_cols, collapse = ", "))
  }

  d <- raw[, required_cols]
  d$date <- as.Date(d$date, format = "%d/%m/%Y")

  num_cols <- setdiff(required_cols, c("iso_code", "continent", "location", "date"))
  d[num_cols] <- lapply(d[num_cols], parse_num)

  d <- d[stats::complete.cases(d), , drop = FALSE]
  d <- d[order(d$location, d$date), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# Génère le cache RDS à partir du CSV (à relancer si le CSV change) :
#   Rscript -e "source('R/data.R'); build_rds_cache()"
build_rds_cache <- function(csv_path = "data/Covid_data.csv",
                            rds_path = "data/covid_clean.rds") {
  d <- load_covid_data(csv_path)
  saveRDS(d, rds_path, compress = "xz")
  invisible(d)
}

# Taux pour 100 000 habitants
per100k <- function(x, population) {
  ifelse(is.na(population) | population <= 0, NA_real_, x / population * 1e5)
}

# Moyenne mobile centrée sur la fin de fenêtre (lissage 7 jours)
rolling_mean <- function(x, k = 7) {
  as.numeric(stats::filter(x, rep(1 / k, k), sides = 1))
}

# Formatage des nombres à la française : "12 345,6"
fmt_num <- function(x, digits = 0) {
  out <- formatC(round(as.numeric(x), digits), format = "f", digits = digits,
                 big.mark = " ", decimal.mark = ",")
  out[is.na(x)] <- "—"
  out
}

# Résume chaque pays sur une période : cumuls = maximum sur la période,
# nouveaux cas/décès = somme sur la période, indicateurs = valeur constante.
summarise_countries <- function(d) {
  d %>%
    dplyr::arrange(date) %>%
    dplyr::group_by(iso_code, continent, location) %>%
    dplyr::summarise(
      total_cases = max(total_cases, na.rm = TRUE),
      total_deaths = max(total_deaths, na.rm = TRUE),
      new_cases = sum(new_cases, na.rm = TRUE),
      new_deaths = sum(new_deaths, na.rm = TRUE),
      population = dplyr::first(population),
      aged_65_older = dplyr::first(aged_65_older),
      extreme_poverty = dplyr::first(extreme_poverty),
      cardiovasc_death_rate = dplyr::first(cardiovasc_death_rate),
      diabetes_prevalence = dplyr::first(diabetes_prevalence),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      cases_per_100k = per100k(total_cases, population),
      deaths_per_100k = per100k(total_deaths, population),
      cfr = ifelse(total_cases > 0, total_deaths / total_cases * 100, NA_real_)
    )
}
