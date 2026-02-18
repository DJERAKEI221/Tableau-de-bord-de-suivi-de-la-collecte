# ============================================================
# Tableau de Bord Suivi de la Collecte | server_main.R
# Orchestrateur serveur principal (KOBO Toolbox / KOBO Collect)
# Authentification granulaire + rôles
# ============================================================

server <- function(input, output, session) {
  
  # ============================================================
  # REACTIVE VALUES : État global
  # ============================================================
  edits_loaded <- load_edits()
  if (is.null(edits_loaded)) edits_loaded <- data.frame(id = character(), stringsAsFactors = FALSE)
  
  # Base utilisateurs : démo par défaut ; ou charger depuis data/agents.csv si présent DANS le dossier de l'app
  # (évite de charger un CSV d'un autre projet quand le répertoire de travail n'est pas l'app)
  users_db_init <- create_users_db()
  app_dir <- getwd()
  is_app_dir <- file.exists(file.path(app_dir, "global.R")) ||
    file.exists(file.path(app_dir, "server", "server_main.R"))
  if (is_app_dir) {
    for (p in c("data/agents.csv", "agents.csv", "www/agents.csv")) {
      full_path <- file.path(app_dir, p)
      if (file.exists(full_path)) {
        db <- load_users_db_from_csv(full_path)
        if (!is.null(db) && nrow(db) > 0) { users_db_init <- db; break }
      }
    }
  }
  rv <- reactiveValues(
    user          = NULL,
    authenticated = FALSE,
    users_db      = users_db_init,
    main_data     = NULL,
    repeat_data   = NULL,
    flat_data     = NULL,
    rejected_ids  = load_rejected_ids(),
    edits         = edits_loaded,
    connected     = FALSE,
    last_refresh  = Sys.time()
  )
  
  # ============================================================
  # Connexion auto KOBO (ou démo) — uniquement APRÈS authentification
  # ============================================================
  observeEvent(rv$authenticated, {
    if (!isTRUE(rv$authenticated)) return()
    if (!is.null(rv$main_data)) return()
    config_ok <- FALSE

    if (file.exists("config.yml")) {
      tryCatch({
        cfg <- yaml::yaml.load_file("config.yml")
        has_url   <- !is.null(cfg$url) && nchar(cfg$url) > 8 && grepl("^https?://", cfg$url)
        has_token <- !is.null(cfg$token) && nchar(cfg$token) > 10
        has_asset <- !is.null(cfg$asset_uid) && nchar(cfg$asset_uid) > 2

        if (has_url && has_token) {
          rv$kobo_config <- cfg
          show_loading(session, text = "Connexion automatique à KOBO Toolbox...")

          if (has_asset) {
            result <- fetch_kobo_data(
              base_url = cfg$url,
              token   = cfg$token,
              asset_uid = cfg$asset_uid
            )
            if (result$success) {
              rv$main_data   <- ensure_unique_names(result$main_data)
              rv$repeat_data <- ensure_unique_names(result$repeat_data)
              rv$flat_data   <- ensure_unique_names(result$flat_data)
              rv$connected   <- TRUE
              rv$last_refresh <- Sys.time()
              config_ok <- TRUE
              showNotification(
                tags$span(fa_icon("check-circle"), " Connexion automatique réussie !"),
                type = "message", duration = 5
              )
            }
          } else {
            test <- test_kobo_connection(cfg$url, cfg$token)
            if (test$success) {
              showNotification(
                tags$span(fa_icon("plug"), " Connexion vérifiée. Sélectionnez un projet dans Configuration."),
                type = "warning", duration = 8
              )
            }
          }
          hide_loading(session)
        }
      }, error = function(e) { })
    }

    if (!config_ok && is.null(rv$main_data)) {
      demo <- generate_demo_data(n = 150)
      rv$main_data   <- ensure_unique_names(demo$main_data)
      rv$repeat_data <- ensure_unique_names(demo$repeat_data)
      rv$flat_data   <- ensure_unique_names(demo$flat_data)
      rv$last_refresh <- Sys.time()
    }
  }, ignoreInit = TRUE)
  
  output$last_refresh_time <- renderText({
    format(rv$last_refresh, "%d/%m/%Y %H:%M:%S")
  })
  
  # ============================================================
  # BOUTON ACTUALISER (Monitoring)
  # ============================================================
  observeEvent(input$mon_refresh, {
    if (rv$connected) {
      show_loading(session, text = "Actualisation des données...")
      asset_uid <- isolate(input$config_questionnaire)
      result <- if (!is.null(asset_uid) && nchar(asset_uid) > 0) {
        tryCatch(fetch_kobo_data(
          base_url = isolate(input$config_url),
          token   = isolate(input$config_token),
          asset_uid = asset_uid
        ), error = function(e) list(success = FALSE, message = e$message))
      } else {
        list(success = FALSE, message = NULL)
      }
      if (result$success) {
        rv$main_data <- ensure_unique_names(result$main_data)
        rv$repeat_data <- ensure_unique_names(result$repeat_data)
        rv$flat_data <- ensure_unique_names(result$flat_data)
        rv$last_refresh <- Sys.time()
        showNotification(tags$span(fa_icon("sync-alt"), " Données actualisées !"), type = "message", duration = 3)
      } else if (!is.null(result$message) && nzchar(trimws(as.character(result$message)))) {
        showNotification(tags$span(fa_icon("exclamation-triangle"), " Erreur : ", result$message), type = "error", duration = 5)
      }
      hide_loading(session)
    } else {
      demo <- generate_demo_data(n = sample(100:200, 1))
      rv$main_data <- ensure_unique_names(demo$main_data)
      rv$repeat_data <- ensure_unique_names(demo$repeat_data)
      rv$flat_data <- ensure_unique_names(demo$flat_data)
      rv$last_refresh <- Sys.time()
      showNotification(tags$span(fa_icon("database"), " Données démo régénérées."), type = "message", duration = 3)
    }
  })
  
  # ============================================================
  # FILTRES RÉGION / DÉPARTEMENT / COMMUNE — Même démarche que la commune
  # 1) Mise à jour des listes UNIQUEMENT quand les DONNÉES changent (rv$main_data), pas quand rv$user change,
  #    sinon la connexion utilisateur réinitialise les filtres.
  # 2) Région / Département : choix récupérés directement depuis les données (get_*_from_data), comme la commune.
  # 3) Changement RÉGION : on met à jour uniquement Département et Commune. On ne touche pas à Région.
  # 4) Changement DÉPARTEMENT : on met à jour uniquement Commune. On ne touche pas à Région ni Département.
  # ============================================================
  observeEvent(rv$main_data, {
    req(rv$main_data, rv$user)
    df <- ensure_unique_names(filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db))
    if (is.null(df) || nrow(df) == 0) {
      updateSelectInput(session, "mon_region", choices = c("Toutes" = "toutes"), selected = "toutes")
      updateSelectInput(session, "mon_departement", choices = c("Tous" = "tous"), selected = "tous")
      updateSelectInput(session, "mon_commune", choices = c("Toutes" = "toutes"), selected = "toutes")
      updateSelectInput(session, "mon_filtre_enqueteur", choices = c("Tous" = "tous"))
      updateSelectInput(session, "qc_filtre_enqueteur", choices = c("Tous" = "tous"))
      return(NULL)
    }
    # Données présentes : régions et départements depuis les données (comme commune), pas seulement la config
    choices_region <- get_region_choices_from_data(df)
    updateSelectInput(session, "mon_region", choices = choices_region, selected = "toutes")
    choices_dept <- get_departement_choices_from_data(df, "toutes")
    updateSelectInput(session, "mon_departement", choices = choices_dept, selected = "tous")
    choices_commune <- get_commune_choices_from_data(df, "tous")
    updateSelectInput(session, "mon_commune", choices = choices_commune, selected = "toutes")
    cols <- get_filter_columns_from_data(df)
    col_enq <- cols$enqueteur
    if (!is.null(col_enq)) {
      enqueteurs <- sort(unique(as.character(na.omit(df[[col_enq]]))))
      enqueteurs <- enqueteurs[nzchar(trimws(enqueteurs))]
      choices_enq <- c("Tous" = "tous", setNames(enqueteurs, enqueteurs))
      updateSelectInput(session, "mon_filtre_enqueteur", choices = choices_enq)
      updateSelectInput(session, "qc_filtre_enqueteur", choices = choices_enq)
    } else {
      updateSelectInput(session, "mon_filtre_enqueteur", choices = c("Tous" = "tous"))
      updateSelectInput(session, "qc_filtre_enqueteur", choices = c("Tous" = "tous"))
    }
  }, ignoreInit = FALSE)

  # Changement de RÉGION : mettre à jour uniquement Département (choix depuis les données) et Commune
  observeEvent(input$mon_region, {
    req(rv$main_data, rv$user)
    df <- ensure_unique_names(filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db))
    if (nrow(df) == 0) {
      updateSelectInput(session, "mon_departement", choices = c("Tous" = "tous"), selected = "tous")
      updateSelectInput(session, "mon_commune", choices = c("Toutes" = "toutes"), selected = "toutes")
      return(NULL)
    }
    region_sel <- input$mon_region
    updateSelectInput(session, "mon_departement", choices = get_departement_choices_from_data(df, region_sel), selected = "tous")
    updateSelectInput(session, "mon_commune", selected = "toutes")
  }, ignoreInit = TRUE)

  # Changement de DÉPARTEMENT : mettre à jour uniquement Commune (choix depuis les données)
  observeEvent(input$mon_departement, {
    req(rv$main_data, rv$user)
    df <- ensure_unique_names(filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db))
    if (nrow(df) == 0) {
      updateSelectInput(session, "mon_commune", choices = c("Toutes" = "toutes"), selected = "toutes")
      return(NULL)
    }
    dep_sel <- input$mon_departement
    updateSelectInput(session, "mon_commune", choices = get_commune_choices_from_data(df, dep_sel), selected = "toutes")
  }, ignoreInit = TRUE)

  # ============================================================
  # AUTO-REFRESH (5 min)
  # ============================================================
  auto_refresh <- reactiveTimer(300000)
  observe({
    auto_refresh()
    if (rv$connected && !is.null(input$config_url)) {
      asset_uid <- isolate(input$config_questionnaire)
      if (!is.null(asset_uid) && nchar(asset_uid) > 0) {
        result <- tryCatch(fetch_kobo_data(
          base_url = isolate(input$config_url),
          token   = isolate(input$config_token),
          asset_uid = asset_uid
        ), error = function(e) NULL)
        if (!is.null(result) && result$success) {
          rv$main_data <- ensure_unique_names(result$main_data)
          rv$repeat_data <- ensure_unique_names(result$repeat_data)
          rv$flat_data <- ensure_unique_names(result$flat_data)
          rv$last_refresh <- Sys.time()
        }
      }
    }
  })
  
  observeEvent(input$dark_mode_switch, {
    session$sendCustomMessage("toggleDarkMode", input$dark_mode_switch)
  })
  
  server_auth(input, output, session, rv)
  server_accueil(input, output, session, rv)
  server_monitoring(input, output, session, rv)
  server_cartographie(input, output, session, rv)
  server_qualite(input, output, session, rv)
  server_alertes(input, output, session, rv)
  server_extraction(input, output, session, rv)
  server_donnees(input, output, session, rv)
  server_configuration(input, output, session, rv)
  
  session$onSessionEnded(function() { })
}
