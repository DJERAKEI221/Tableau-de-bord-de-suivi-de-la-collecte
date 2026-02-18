# ============================================================
#
#   Tableau de Bord Suivi de la Collecte
#   Application Shiny de suivi de la collecte de données
#   connectée à KOBO Toolbox (KOBO Collect)
#
#   Enquête sur les Marges de Commerce et de Transport
#   ANSD-2026
#
# ============================================================

# --- Charger la configuration globale (packages, modules, serveurs) ---
source("global.R")

# --- Charger l'interface utilisateur ---
source("ui/ui_main.R")

# --- Lancer l'application ---
shinyApp(ui = ui, server = server)
