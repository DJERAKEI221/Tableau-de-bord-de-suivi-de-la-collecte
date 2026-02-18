# ============================================================
# Serveur : Configuration
# Gestion des paramètres KOBO Toolbox (KOBO Collect) - admin uniquement
# ============================================================

server_configuration <- function(input, output, session, rv) {
  # Redirection discrète vers Accueil si un non-admin accède à l'onglet Configuration (sans message)
  observeEvent(rv$user, {
    if (!is.null(rv$user) && trimws(tolower(as.character(rv$user$role))) != "administrateur") {
      updateNavbarPage(session, "main_nav", selected = "tab_accueil")
    }
  })

  log_messages <- reactiveVal(
    paste0("[", format(Sys.time(), "%H:%M:%S"), "] Application démarrée. Mode démonstration activé.\n",
           "[", format(Sys.time(), "%H:%M:%S"), "] Configurez vos accès KOBO Toolbox.\n")
  )
  
  add_log <- function(msg) {
    current <- log_messages()
    new_msg <- paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg, "\n")
    log_messages(paste0(current, new_msg))
  }
  
  assets_list <- reactiveVal(NULL)
  
  # --- Pré-remplir les champs depuis config.yml ---
  observe({
    if (!is.null(rv$kobo_config)) {
      cfg <- rv$kobo_config
      if (!is.null(cfg$url))   updateTextInput(session, "config_url", value = cfg$url)
      if (!is.null(cfg$token)) updateTextInput(session, "config_token", value = cfg$token)
      if (!is.null(cfg$asset_uid) && nchar(cfg$asset_uid) > 0) {
        updateSelectInput(session, "config_questionnaire", selected = cfg$asset_uid)
      }
      if (rv$connected) {
        add_log("Connexion automatique depuis config.yml réussie.")
      } else {
        add_log("config.yml chargé. Paramètres pré-remplis.")
      }
    }
  }) |> bindEvent(rv$kobo_config, once = TRUE)
  
  # --- Sauvegarder dans config.yml ---
  save_config_yml <- function() {
    tryCatch({
      asset_uid <- input$config_questionnaire
      if (is.null(asset_uid)) asset_uid <- ""
      cfg_content <- sprintf(
'# Configuration KOBO Toolbox (sauvegardée automatiquement)
url: "%s"
token: "%s"
asset_uid: "%s"
',
        input$config_url,
        input$config_token,
        asset_uid
      )
      writeLines(cfg_content, "config.yml")
      add_log("Configuration sauvegardée dans config.yml.")
    }, error = function(e) {
      add_log(paste0("Erreur sauvegarde config.yml : ", e$message))
    })
  }
  
  output$config_connection_status <- renderUI({
    if (rv$connected) {
      tags$div(class = "connection-status connected", tags$span(class = "status-dot"), "Connecté à KOBO Toolbox")
    } else {
      tags$div(class = "connection-status disconnected", tags$span(class = "status-dot"), "Non connecté - Mode démonstration")
    }
  })
  
  observeEvent(input$config_test_btn, {
    req(input$config_url, input$config_token)
    add_log("Test de connexion à KOBO Toolbox...")
    show_loading(session, text = "Test de connexion...")
    result <- test_kobo_connection(base_url = input$config_url, token = input$config_token)
    hide_loading(session)
    if (result$success) {
      add_log(paste0("SUCCESS: ", result$message))
      showNotification(tags$span(fa_icon("check-circle"), " ", result$message), type = "message", duration = 5)
    } else {
      add_log(paste0("ERREUR: ", result$message))
      showNotification(tags$span(fa_icon("exclamation-triangle"), " ", result$message), type = "error", duration = 8)
    }
  })
  
  observeEvent(input$config_load_quest_btn, {
    req(input$config_url, input$config_token)
    add_log("Récupération des projets (assets)...")
    show_loading(session, text = "Chargement des projets KOBO...")
    result <- list_kobo_assets(base_url = input$config_url, token = input$config_token)
    hide_loading(session)
    if (result$success && !is.null(result$assets) && nrow(result$assets) > 0) {
      assets_list(result$assets)
      a <- result$assets
      labels <- paste0(a$name, " (", a$uid, ")")
      values <- a$uid
      updateSelectInput(session, "config_questionnaire", choices = setNames(values, labels), selected = values[1])
      add_log(paste0("SUCCESS: ", nrow(a), " projet(s)."))
      showNotification(tags$span(fa_icon("check-circle"), " ", nrow(a), " projet(s) chargé(s)."), type = "message")
    } else {
      add_log("Aucun projet trouvé ou erreur.")
      showNotification(tags$span(fa_icon("exclamation-triangle"), " Aucun projet ou token invalide."), type = "warning")
    }
  })
  
  observeEvent(input$config_save_btn, {
    req(input$config_url, input$config_token, input$config_questionnaire)
    asset_uid <- input$config_questionnaire
    req(nchar(asset_uid) > 0)
    add_log(paste0("Chargement : Asset ", asset_uid, "..."))
    show_loading(session, text = "Connexion à KOBO Toolbox...")
    Sys.sleep(0.5)
    result <- tryCatch(
      fetch_kobo_data(base_url = input$config_url, token = input$config_token, asset_uid = asset_uid),
      error = function(e) list(success = FALSE, message = e$message)
    )
    if (result$success) {
      rv$main_data   <- ensure_unique_names(result$main_data)
      rv$repeat_data <- ensure_unique_names(result$repeat_data)
      rv$flat_data   <- ensure_unique_names(result$flat_data)
      rv$connected   <- TRUE
      add_log(paste0("SUCCESS: ", result$message))
      showNotification(tags$span(fa_icon("check-circle"), " Données chargées ! Consultez l'onglet Données."), type = "message")
      save_config_yml()
      updateNavbarPage(session, "main_nav", selected = "tab_donnees")
    } else {
      add_log(paste0("ERREUR: ", result$message))
      showNotification(tags$span(fa_icon("exclamation-triangle"), " ", result$message), type = "error", duration = 8)
    }
    hide_loading(session)
  })
  
  output$config_log_output <- renderText({ log_messages() })

  # --- Aperçu des données chargées (toutes colonnes, 50 premières lignes) ---
  output$config_data_preview <- renderDT({
    df <- get_display_flat_data(rv)
    if (is.null(df) || nrow(df) == 0) {
      return(datatable(
        data.frame(Info = "Aucune donnée chargée. Sélectionnez un projet puis cliquez sur « Sauvegarder & Charger »."),
        rownames = FALSE, options = list(dom = "t", ordering = FALSE), class = "display compact"
      ))
    }
    n <- nrow(df)
    preview <- head(df, 50)
    datatable(
      preview,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = "frtip",
        language = list(search = "Rechercher :", info = "_START_ à _END_ sur _TOTAL_", emptyTable = "Aucune donnée")
      ),
      class = "display compact stripe hover",
      caption = tags$caption(
        style = "color:#95A5A6;font-style:italic;",
        paste0("Aperçu des 50 premières lignes sur ", n, ". Onglet « Données » pour la totalité.")
      )
    )
  })
}
