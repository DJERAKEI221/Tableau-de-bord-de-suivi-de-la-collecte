# ============================================================
# Installer terra dans la bibliothèque renv du projet (optionnel)
#
# Si l'installation échoue (erreur de compilation C++ / Rcpp sous Windows),
# pas de panique : l'app n'utilise pas terra ni raster directement.
# Ils sont une dépendance optionnelle de leaflet.
#
# Solution recommandée : déployer SANS renv pour éviter le snapshot qui exige terra.
#   -> Exécuter : source("scripts/deploy_shinyapps.R")
# ============================================================

if (!file.exists("app.R")) {
  stop("Placez-vous dans la racine du projet (dossier contenant app.R) puis réexécutez.")
}

if (requireNamespace("renv", quietly = TRUE)) {
  message("Installation de terra dans la bibliothèque renv du projet...")
  tryCatch({
    renv::install("terra")
    message("Terminé. Vous pouvez relancer le déploiement.")
  }, error = function(e) {
    message("L'installation de terra a échoué (fréquent sous Windows).")
    message("Utilisez le déploiement sans renv : source(\"scripts/deploy_shinyapps.R\")")
  })
} else {
  message("renv non chargé. Pour déployer sans installer terra, utilisez : source(\"scripts/deploy_shinyapps.R\")")
}
