# ============================================================
# Application Shiny — Données KoboToolbox via robotoolbox
# Récupération des soumissions via l'API REST v2 (package robotoolbox)
# Token : à définir dans .Renviron (KOBO_TOKEN) pour ne pas le coder en dur.
# Méthode : copiez .Renviron.example en .Renviron, ajoutez KOBO_TOKEN=xxx, redémarrez R.
# Lancement (depuis la racine du projet) : shiny::runApp("scripts/app_kobo_robotoolbox.R")
# ============================================================

# --- Chargement des packages ---
if (!require("pacman", quietly = TRUE)) install.packages("pacman", repos = "https://cloud.r-project.org")
pacman::p_load(shiny, bslib, bsicons, DT, robotoolbox)

# --- Configuration KoboToolbox (variables) ---
# URL du serveur : on utilise la variable par défaut (global)
KOBO_URL <- "https://kf.kobotoolbox.org/"
# Token : lu depuis l'environnement pour ne pas le coder en dur (voir .Renviron)
KOBO_TOKEN <- Sys.getenv("KOBO_TOKEN")

# ============================================================
# INTERFACE UTILISATEUR (UI)
# Layout moderne avec bslib
# ============================================================
ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50",
    secondary = "#18BC9C"
  ),
  title = "KoboToolbox — Soumissions",

  # En-tête
  layout_columns(
    col_widths = 12,
    tags$div(
      class = "d-flex align-items-center gap-3 mb-4",
      tags$span(bs_icon("cloud"), style = "font-size: 2rem; color: #18BC9C;"),
      tags$div(
        tags$h1("Soumissions KoboToolbox", class = "mb-1"),
        tags$p("Récupération des données via l'API REST v2 (robotoolbox)", class = "text-muted mb-0")
      )
    )
  ),

  # Zone de configuration : UID du projet
  layout_columns(
    col_widths = c(6, 4, 2),
    textInput(
      "asset_uid",
      label = "UID du projet (asset)",
      placeholder = "ex. a9cwEQcbWqWzA5hzkjRUWi",
      width = "100%"
    ),
    actionButton(
      "btn_rafraichir",
      label = "Rafraîchir les données",
      class = "btn-primary",
      icon = bs_icon("arrow-clockwise"),
      width = "100%"
    )
  ),

  # Message d'erreur ou d'info (token manquant, etc.)
  uiOutput("ui_message"),

  # Résumé statistique : nombre de soumissions
  layout_columns(
    col_widths = 12,
    card(
      card_header(bs_icon("bar-chart"), "Résumé"),
      card_body(
        value_box(
          title = "Nombre de soumissions",
          value = textOutput("nb_soumissions"),
          showcase = bs_icon("inbox"),
          theme = "primary"
        )
      )
    )
  ),

  # Table interactive (DT)
  layout_columns(
    col_widths = 12,
    card(
      card_header(bs_icon("table"), "Données des soumissions"),
      card_body(
        DT::dataTableOutput("table_soumissions")
      )
    )
  )
)

# ============================================================
# SERVEUR (LOGIQUE)
# Fonction réactive pour rafraîchir les données + gestion d'erreur
# ============================================================
server <- function(input, output, session) {

  # --- Données réactives : chargement des soumissions ---
  # Déclenché par le bouton "Rafraîchir" ou au premier accès si UID valide
  data_soumissions <- eventReactive(input$btn_rafraichir, {
    uid <- trimws(input$asset_uid)
    # Gestion d'erreur simple : token ou UID invalide
    if (nchar(KOBO_TOKEN) < 10) {
      return(list(success = FALSE, error = "Token API manquant ou invalide. Définissez KOBO_TOKEN dans le fichier .Renviron (voir aide dans la console)."))
    }
    if (nchar(uid) < 5) {
      return(list(success = FALSE, error = "Veuillez saisir un UID de projet (asset) valide."))
    }

    # Configuration de la session robotoolbox
    tryCatch({
      robotoolbox::kobo_setup(url = KOBO_URL, token = KOBO_TOKEN)
    }, error = function(e) {
      return(list(success = FALSE, error = paste0("Erreur de configuration : ", conditionMessage(e))))
    })

    # Récupération de l'asset puis des données
    tryCatch({
      asset <- robotoolbox::kobo_asset(uid)
      # kobo_data() renvoie un data.frame ou un dm (groupes répétés)
      subs <- robotoolbox::kobo_data(asset)
      # Si c'est un dm (package dm), extraire la première table
      if (inherits(subs, "dm") && requireNamespace("dm", quietly = TRUE)) {
        nms <- dm::dm_get_tables(subs)
        subs <- as.data.frame(nms[[1]])
      }
      if (!is.data.frame(subs)) subs <- as.data.frame(subs)
      return(list(success = TRUE, data = subs))
    }, error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("401|Unauthorized|token", msg, ignore.case = TRUE)) {
        return(list(success = FALSE, error = "Token API invalide ou expiré. Vérifiez KOBO_TOKEN dans .Renviron."))
      }
      if (grepl("404|Not Found|asset|uid", msg, ignore.case = TRUE)) {
        return(list(success = FALSE, error = "UID du projet invalide ou accès refusé."))
      }
      return(list(success = FALSE, error = paste0("Erreur : ", msg)))
    })
  })

  # --- Affichage message d'erreur ou d'info ---
  output$ui_message <- renderUI({
    if (nchar(KOBO_TOKEN) < 10) {
      return(
        tags$div(
          class = "alert alert-warning",
          role = "alert",
          bs_icon("exclamation-triangle"),
          " Définissez la variable d'environnement ",
          tags$code("KOBO_TOKEN"),
          " dans un fichier ",
          tags$code(".Renviron"),
          " à la racine de votre projet ou dans votre répertoire utilisateur, puis redémarrez R."
        )
      )
    }
    res <- data_soumissions()
    if (is.list(res) && isFALSE(res$success)) {
      return(
        tags$div(
          class = "alert alert-danger",
          role = "alert",
          bs_icon("x-circle"),
          " ", res$error
        )
      )
    }
    NULL
  })

  # --- Nombre de soumissions (résumé statistique) ---
  output$nb_soumissions <- renderText({
    res <- data_soumissions()
    if (!is.list(res) || !isTRUE(res$success)) return("—")
    n <- nrow(res$data)
    format(n, big.mark = " ")
  })

  # --- Table interactive DT ---
  output$table_soumissions <- DT::renderDataTable({
    res <- data_soumissions()
    if (!is.list(res) || !isTRUE(res$success)) {
      return(data.frame(Message = "Aucune donnée à afficher. Saisissez un UID et cliquez sur « Rafraîchir les données »."))
    }
    df <- res$data
    DT::datatable(
      df,
      filter = "top",
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        language = list(url = "//cdn.datatables.net/plug-ins/1.10.24/i18n/French.json")
      ),
      rownames = FALSE
    )
  })
}

# ============================================================
# LANCEMENT DE L'APPLICATION
# ============================================================
shinyApp(ui = ui, server = server)
