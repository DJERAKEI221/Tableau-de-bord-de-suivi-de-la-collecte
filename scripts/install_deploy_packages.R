# ============================================================
# Installer toutes les dépendances requises pour le déploiement
# shinyapps.io (renv snapshot). À exécuter UNE FOIS avant de
# déployer si vous avez l'erreur "Packages must first be installed".
#
# Exécution : depuis la racine du projet (dossier contenant app.R)
#   source("scripts/install_deploy_packages.R")
# Puis : source("scripts/deploy_shinyapps.R")
# ============================================================

if (!file.exists("app.R")) {
  stop("Exécutez ce script depuis la racine du projet (dossier contenant app.R).")
}

# Activer renv pour installer dans la bibliothèque du projet
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

# Liste des packages détectés comme requis par rsconnect/renv
# (app.R, global.R, app_kobo_robotoolbox.R, modules, etc.)
packages_deploy <- c(
  "dm",
  "DT",
  "leaflet",
  "leaflet.extras",
  "plotly",
  "robotoolbox",
  "SurveySolutionsAPI",
  "terra"   # optionnel mais souvent demandé par dépendances
)

message("Installation des packages requis pour le déploiement...")
for (pkg in packages_deploy) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Installation de ", pkg, " ...")
    tryCatch({
      renv::install(pkg)
      message("  OK: ", pkg)
    }, error = function(e) {
      warning("Échec pour ", pkg, ": ", conditionMessage(e))
    })
  } else {
    message("  Déjà installé: ", pkg)
  }
}

# Mise à jour du lockfile pour que le prochain déploiement réussisse
if (requireNamespace("renv", quietly = TRUE)) {
  message("Mise à jour du snapshot renv (renv.lock)...")
  tryCatch({
    renv::snapshot(prompt = FALSE)
    message("Snapshot renv terminé. Vous pouvez lancer le déploiement : source(\"scripts/deploy_shinyapps.R\")")
  }, error = function(e) {
    stop("Échec du snapshot renv : ", conditionMessage(e),
         "\nVérifiez que tous les packages ci-dessus sont bien installés.")
  })
} else {
  message("renv non disponible. Installez les packages avec install.packages() puis relancez le déploiement.")
}
