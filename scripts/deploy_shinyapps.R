# ===================================================================
# Script de déploiement robuste vers shinyapps.io
# ===================================================================
#
# Si vous avez l'erreur "Packages must first be installed" ou
# "aborting snapshot due to pre-flight validation failure", exécutez
# d'abord une fois : source("scripts/install_deploy_packages.R")
# puis relancez ce script.
#
# ===================================================================

# -------------------------------
# 1. Préparation de l'environnement
# -------------------------------

# Définir le répertoire racine de l'application
app_dir <- getwd()
if (!file.exists(file.path(app_dir, "app.R"))) {
  stop("Erreur : Exécutez ce script depuis la racine du projet (dossier contenant app.R).")
}

# -------------------------------
# 2. Vérification de la présence de terra
# -------------------------------

# Fonction pour vérifier si un package est installé et accessible
check_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Le package '", pkg, "' n'est pas installé. Installez-le avec install.packages('", pkg, "').")
  }
  # Vérifier qu'il est dans .libPaths()
  lib_paths <- .libPaths()
  found <- any(sapply(lib_paths, function(lib) pkg %in% list.files(lib)))
  if (!found) {
    warning("Le package '", pkg, "' est installé mais n'est pas dans .libPaths() courant. ",
            "Vérifiez que vous utilisez la bonne bibliothèque (renv actif ?).")
  }
  invisible(TRUE)
}

check_package("terra")

# Si vous utilisez renv, assurez-vous qu'il est chargé et que terra est dans le snapshot
if (file.exists("renv/activate.R")) {
  message("Projet utilisant renv détecté. Activation de l'environnement...")
  source("renv/activate.R")
  # Vérifier que terra est dans la bibliothèque renv
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Le package 'terra' n'est pas installé dans l'environnement renv. ",
         "Exécutez renv::install('terra') puis renv::snapshot().")
  }
}

# -------------------------------
# 3. Optionnel : forcer la détection de terra dans le code
# -------------------------------
# Pour que packrat détecte automatiquement terra, il est conseillé d'ajouter
# explicitement `library(terra)` dans global.R ou app.R.
# Si ce n'est pas déjà fait, vous pouvez décommenter la ligne suivante
# pour ajouter automatiquement la ligne dans global.R (à exécuter une seule fois).
#
# global_file <- file.path(app_dir, "global.R")
# if (file.exists(global_file)) {
#   content <- readLines(global_file)
#   if (!any(grepl("library\\(terra\\)", content))) {
#     write(c("library(terra)  # Forcé pour packrat", content), global_file)
#     message("Ajout de 'library(terra)' dans global.R")
#   }
# }

# -------------------------------
# 4. Configuration de rsconnect
# -------------------------------

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  install.packages("rsconnect")
}
library(rsconnect)

# Forcer l'utilisation de packrat (ancien moteur) pour éviter les conflits avec renv
options(rsconnect.packrat = TRUE)

# (Optionnel) Spécifier le compte si non configuré
# rsconnect::setAccountInfo(name="djerakei", token="VOTRE_TOKEN", secret="VOTRE_SECRET")

# -------------------------------
# 5. Lancement du déploiement
# -------------------------------

deploy_result <- rsconnect::deployApp(
  appDir      = app_dir,
  appName     = "SUIVI_ENQUETE_TRANSPORT",
  server      = "shinyapps.io",
  account     = "djerakei",
  forceUpdate = TRUE,
  launch.browser = TRUE,
  appFiles    = c("app.R", "global.R", "config.yml", "edited_submissions.csv",
                  "modules/", "data/", "www/")
)

# -------------------------------
# 6. Nettoyage (optionnel)
# -------------------------------
options(rsconnect.packrat = FALSE)

message("Déploiement terminé. Vérifiez les logs sur shinyapps.io en cas d'erreur.")
