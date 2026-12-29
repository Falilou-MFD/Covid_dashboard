# Déploiement sur shinyapps.io (offre gratuite) --------------------------------
#
# 1. Créer un compte gratuit sur https://www.shinyapps.io
# 2. Copier le jeton depuis https://www.shinyapps.io/admin/#/tokens
#    (bouton « Show secret » pour afficher le secret)
# 3. Renseigner les variables d'environnement (PowerShell) :
#      $env:SHINYAPPS_ACCOUNT="nom-du-compte"
#      $env:SHINYAPPS_TOKEN="..."
#      $env:SHINYAPPS_SECRET="..."
#    ou les coller directement ci-dessous (ne pas committer le secret !).
# 4. Lancer :  Rscript deploy_shinyapps.R
#
# Variables optionnelles :
#   SHINYAPPS_APP  nom de l'application (défaut : covid-dashboard)

account <- Sys.getenv("SHINYAPPS_ACCOUNT")
token <- Sys.getenv("SHINYAPPS_TOKEN")
secret <- Sys.getenv("SHINYAPPS_SECRET")
app_name <- Sys.getenv("SHINYAPPS_APP", unset = "covid-dashboard")

if (!nzchar(account) || !nzchar(token) || !nzchar(secret)) {
  stop("Variables SHINYAPPS_ACCOUNT, SHINYAPPS_TOKEN et SHINYAPPS_SECRET requises.")
}

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  install.packages("rsconnect")
}

rsconnect::setAccountInfo(name = account, token = token, secret = secret)
rsconnect::deployApp(
  appDir = ".",
  appName = app_name,
  appTitle = "Tableau de bord COVID-19",
  forceUpdate = TRUE
)
