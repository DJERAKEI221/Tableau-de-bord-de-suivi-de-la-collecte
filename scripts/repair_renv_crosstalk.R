# ============================================================
# Réparer l'environnement renv : supprimer crosstalk corrompu
# et réinstaller crosstalk, DT, leaflet, plotly (binaires Windows).
# Exécuter depuis la racine du projet dans R : source("scripts/repair_renv_crosstalk.R")
# ============================================================

if (!file.exists("app.R")) {
  stop("Exécutez ce script depuis la racine du projet (dossier contenant app.R).")
}

# Activer renv pour cibler la bibliothèque du projet
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

lib <- .libPaths()[1]
stopifnot(dir.exists(lib))

# 1. Supprimer le verrou et le package crosstalk corrompu (DESCRIPTION manquant)
to_remove <- file.path(lib, c("00LOCK-crosstalk", "crosstalk"))
for (d in to_remove) {
  if (dir.exists(d)) {
    message("Suppression de : ", d)
    unlink(d, recursive = TRUE)
  }
}

# 2. Forcer les binaires Windows pour éviter échecs de compilation / verrou
#    (CRAN ne fournit pas toujours les binaires pour la dernière version mineure)
options(pkgType = "win.binary")
options(install.packages.check.source = "no")

# 3. Installer crosstalk en premier (dépendance de DT, leaflet, plotly)
message("Installation de crosstalk (binaire)...")
install.packages("crosstalk", lib = lib, repos = "https://cloud.r-project.org", type = "binary")
if (!requireNamespace("crosstalk", lib.loc = lib, quietly = TRUE)) {
  # Fallback : version source si binaire indisponible
  install.packages("crosstalk", lib = lib, repos = "https://cloud.r-project.org")
}

# 4. Installer DT, leaflet, plotly (binaires si disponibles)
for (pkg in c("DT", "leaflet", "plotly")) {
  if (!requireNamespace(pkg, lib.loc = lib, quietly = TRUE)) {
    message("Installation de ", pkg, " ...")
    install.packages(pkg, lib = lib, repos = "https://cloud.r-project.org", type = "binary")
    if (!requireNamespace(pkg, lib.loc = lib, quietly = TRUE)) {
      install.packages(pkg, lib = lib, repos = "https://cloud.r-project.org")
    }
  }
}

# 5. Mettre à jour le snapshot renv
if (requireNamespace("renv", quietly = TRUE)) {
  message("Mise à jour de renv.lock...")
  renv::snapshot(prompt = FALSE)
}

message("Réparation terminée. Relancez l'app avec shiny::runApp().")
