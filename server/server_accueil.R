# ============================================================
# Serveur : Page d'accueil
# KPIs résumés et navigation rapide
# ============================================================

server_accueil <- function(input, output, session, rv) {
  
  # --- Carte de bienvenue ---
  output$accueil_welcome_card <- renderUI({
    req(rv$user)
    u <- rv$user
    role_color <- get_role_color(u$role)
    role_label <- get_role_label(u$role)
    role_icon  <- get_role_icon(u$role)
    
    # Nombre d'agents sous supervision / contrôle
    team_info <- if (u$role == "superviseur") {
      agents <- get_agents_for_supervisor(u$code, rv$users_db)
      sprintf(" &middot; %d agent(s) sous votre supervision", length(agents))
    } else if (u$role == "controleur") {
      agents <- get_agents_for_controleur(u$code, rv$users_db)
      sprintf(" &middot; %d enquêteur(s) sous votre contrôle", length(agents))
    } else if (u$role == "administrateur") {
      sprintf(" &middot; Vue globale de toute la collecte")
    } else {
      ""
    }
    
    tags$div(class = "welcome-banner",
      tags$div(class = "welcome-avatar",
        style = sprintf("background: %s;", role_color),
        tags$i(class = paste0("fas fa-", role_icon))
      ),
      tags$div(class = "welcome-text",
        tags$h3(
          HTML(sprintf("Bienvenue, <strong>%s</strong>", get_user_display_name(u)))
        ),
        tags$p(
          HTML(sprintf(
            '<span class="welcome-role-badge" style="background:%s;">%s</span>%s',
            role_color, role_label, team_info
          ))
        )
      ),
      tags$div(class = "welcome-date",
        tags$i(class = "fas fa-calendar-day"),
        format(Sys.Date(), " %A %d %B %Y")
      )
    )
  })
  
  # --- KPI Soumissions ---
  output$accueil_kpi_soumissions <- renderUI({
    req(rv$main_data, rv$user)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    tags$span(class = "stat-value", format_number(nrow(df)))
  })
  
  # --- KPI Commerçants ---
  output$accueil_kpi_commercants <- renderUI({
    req(rv$main_data, rv$user)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    id_cols <- intersect(names(df), c("id", "a06a_raison_sociale", "nom_commercant", "instance_id"))
    n <- if (length(id_cols) > 0) n_distinct(df[[id_cols[1]]]) else nrow(df)
    tags$span(class = "stat-value", format_number(n))
  })
  
  # --- KPI Enquêteurs ---
  output$accueil_kpi_enqueteurs <- renderUI({
    req(rv$main_data, rv$user)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    col_enq <- get_enqueteur_column(df)
    n <- if (!is.null(col_enq)) n_distinct(df[[col_enq]]) else 0
    tags$span(class = "stat-value", format_number(n))
  })
  
  # --- KPI Qualité ---
  output$accueil_kpi_qualite <- renderUI({
    req(rv$main_data, rv$user)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    if (nrow(df) > 0) {
      char_cols <- sapply(df, is.character)
      if (any(char_cols)) {
        pct <- round(mean(!is.na(as.matrix(df[, char_cols, drop = FALSE]))) * 100, 1)
      } else { pct <- 100 }
    } else { pct <- 0 }
    tags$span(class = "stat-value", paste0(pct, "%"))
  })
  
  # --- Téléchargement du manuel utilisateur ---
  output$accueil_download_manual <- downloadHandler(
    filename = function() {
      paste0("Manuel_Utilisateur_Tableau_Bord_Collecte_", format(Sys.Date(), "%Y%m%d"), ".html")
    },
    content = function(file) {
      # Chemin absolu du logo pour que le manuel le trouve quel que soit le répertoire de travail
      logo_path <- file.path(getwd(), "www", "image", "ansd.png")
      writeLines(get_manual_html(logo_path = logo_path), file, useBytes = TRUE)
    },
    contentType = "text/html; charset=UTF-8"
  )

  # --- Liens rapides : afficher uniquement les onglets autorisés pour le rôle ---
  allowed_tabs <- reactive({
    role <- req(rv$user)$role
    pt <- ROLE_PERMISSIONS[[role]]
    if (is.null(pt)) character(0) else pt
  })
  output$accueil_quicklinks_col3 <- renderUI({
    if ("tab_qualite" %in% allowed_tabs()) {
      column(4,
        actionLink("goto_qualite",
          tags$div(class = "quicklink-card ql-qualite",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-clipboard-check")),
            tags$h5("Contrôle Qualité"),
            tags$p("Détectez les erreurs de saisie, les doublons et les anomalies dans les données."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      )
    } else {
      column(4, tags$div())
    }
  })
  output$accueil_quicklinks_row2 <- renderUI({
    at <- allowed_tabs()
    cards <- list()
    if ("tab_extraction" %in% at) {
      cards[[length(cards) + 1]] <- column(4,
        actionLink("goto_extraction",
          tags$div(class = "quicklink-card ql-extraction",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-download")),
            tags$h5("Extraction"),
            tags$p("Exportez les données au format Excel ou CSV."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      )
    }
    if ("tab_donnees" %in% at) {
      cards[[length(cards) + 1]] <- column(4,
        actionLink("goto_donnees",
          tags$div(class = "quicklink-card ql-donnees",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-table")),
            tags$h5("Données"),
            tags$p("Consultez et gérez les questionnaires (modifier, rejeter)."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      )
    }
    if ("tab_configuration" %in% at) {
      cards[[length(cards) + 1]] <- column(4,
        actionLink("goto_config",
          tags$div(class = "quicklink-card ql-config",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-cog")),
            tags$h5("Configuration"),
            tags$p("Connexion KOBO Toolbox et sources de données."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      )
    }
    if (length(cards) == 0) return(tags$div())
    do.call(fluidRow, c(list(class = "accueil-quicklinks px-3 mb-4"), cards))
  })

  # --- Navigation rapide ---
  observeEvent(input$goto_monitoring,   { updateNavbarPage(session, "main_nav", selected = "tab_monitoring") })
  observeEvent(input$goto_cartographie, { updateNavbarPage(session, "main_nav", selected = "tab_cartographie") })
  observeEvent(input$goto_qualite,      { updateNavbarPage(session, "main_nav", selected = "tab_qualite") })
  observeEvent(input$goto_extraction,   { updateNavbarPage(session, "main_nav", selected = "tab_extraction") })
  observeEvent(input$goto_donnees,     { updateNavbarPage(session, "main_nav", selected = "tab_donnees") })
  observeEvent(input$goto_config,       { updateNavbarPage(session, "main_nav", selected = "tab_configuration") })
}
