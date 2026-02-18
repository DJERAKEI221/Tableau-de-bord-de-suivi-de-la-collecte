# ============================================================
# Serveur : Monitoring
# KPIs, graphiques d'évolution, répartition, enquêteurs
# Données filtrées selon le rôle de l'utilisateur
# ============================================================

server_monitoring <- function(input, output, session, rv) {

  # --- Message périmètre (enquêteur / contrôleur / superviseur) ---
  output$mon_perimetre_message <- renderUI({
    req(rv$user)
    role <- trimws(tolower(as.character(rv$user$role)))
    if (role == "administrateur") return(tags$div())
    msg <- switch(role,
      enqueteur   = "Vous consultez uniquement vos propres soumissions.",
      controleur  = "Vous consultez les données des enquêteurs sous votre contrôle.",
      superviseur = "Vous consultez les données de votre équipe.",
      NULL
    )
    if (is.null(msg)) return(tags$div())
    tags$div(class = "alert alert-info mb-3 py-2", role = "alert", style = "font-size: 0.9rem;",
      tags$i(class = "fas fa-info-circle me-2"), msg
    )
  })

  # --- Données filtrées par rôle PUIS par filtres UI ---
  # Noms des colonnes récupérés dynamiquement depuis la base connectée (get_filter_columns_from_data)
  mon_data <- reactive({
    req(rv$main_data, rv$user)
    
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    df <- ensure_unique_names(df)
    cols <- get_filter_columns_from_data(df)
    
    # Filtre date (colonne date détectée)
    if (!is.null(cols$date_soumission) && !is.null(input$mon_date_range)) {
      dates <- as.Date(df[[cols$date_soumission]])
      df <- df[!is.na(dates) & dates >= input$mon_date_range[1] & dates <= input$mon_date_range[2], ]
    }
    
    # Filtre région (colonne peut contenir code 01 ou libellé Dakar)
    if (!is.null(cols$region) && !is.null(input$mon_region) && input$mon_region != "toutes") {
      reg_sel <- as.character(input$mon_region)
      reg_code <- resolve_region_code(input$mon_region)
      vals <- as.character(df[[cols$region]])
      keep <- !is.na(vals) & (trimws(vals) == trimws(reg_sel) | (nzchar(trimws(reg_code)) & trimws(vals) == trimws(reg_code)))
      if (exists("CHOICES_REGION") && !is.null(reg_code) && reg_code %in% names(CHOICES_REGION))
        keep <- keep | (!is.na(vals) & trimws(vals) == trimws(as.character(CHOICES_REGION[reg_code])))
      df <- df[keep, , drop = FALSE]
    }
    
    # Filtre département (colonne peut contenir code ou libellé)
    if (!is.null(cols$departement) && !is.null(input$mon_departement) && input$mon_departement != "tous") {
      dept_sel <- as.character(input$mon_departement)
      dept_code <- resolve_departement_code(input$mon_departement)
      vals <- as.character(df[[cols$departement]])
      keep <- !is.na(vals) & (trimws(vals) == trimws(dept_sel) | (nzchar(trimws(dept_code)) & trimws(vals) == trimws(dept_code)))
      df <- df[keep, , drop = FALSE]
    }
    
    # Filtre commune (colonne peut contenir code ou libellé, même approche que région/département)
    if (!is.null(cols$commune) && !is.null(input$mon_commune) && input$mon_commune != "toutes") {
      comm_sel <- as.character(input$mon_commune)
      comm_code <- resolve_commune_code(input$mon_commune)
      vals <- as.character(df[[cols$commune]])
      keep <- !is.na(vals) & (trimws(vals) == trimws(comm_sel) | (nzchar(trimws(comm_code)) & trimws(vals) == trimws(comm_code)))
      if (exists("CHOICES_COMMUNE") && !is.null(comm_code) && comm_code %in% names(CHOICES_COMMUNE))
        keep <- keep | (!is.na(vals) & trimws(vals) == trimws(as.character(CHOICES_COMMUNE[comm_code])))
      df <- df[keep, , drop = FALSE]
    }
    
    # Filtre milieu (colonne détectée)
    if (!is.null(input$mon_milieu) && input$mon_milieu != "tous" && !is.null(cols$milieu)) {
      df <- df[tolower(trimws(as.character(df[[cols$milieu]]))) == tolower(trimws(input$mon_milieu)), , drop = FALSE]
    }
    
    # Filtre Enquêteur : si un ID est choisi, on filtre sur cet identifiant
    if (!is.null(cols$enqueteur) && !is.null(input$mon_filtre_enqueteur) && input$mon_filtre_enqueteur != "tous") {
      df <- df[!is.na(df[[cols$enqueteur]]) & as.character(df[[cols$enqueteur]]) == as.character(input$mon_filtre_enqueteur), , drop = FALSE]
    }
    
    df
  })
  
  # --- KPI : Total soumissions ---
  output$kpi_total_soumissions <- renderUI({
    n <- nrow(mon_data())
    create_kpi_card("paper-plane", format_number(n), "Soumissions totales", "card-primary",
                    trend_text = "temps réel", trend_dir = "up")
  })
  
  # --- KPI : Total commerçants ---
  output$kpi_total_commercants <- renderUI({
    df <- mon_data()
    id_cols <- intersect(names(df), c("id", "a06a_raison_sociale", "nom_commercant", "instance_id"))
    n <- if (length(id_cols) > 0) n_distinct(df[[id_cols[1]]]) else nrow(df)
    create_kpi_card("store", format_number(n), "Commerçants enquêtés", "card-success")
  })
  
  # --- KPI : Total commandes ---
  output$kpi_total_commandes <- renderUI({
    req(rv$user)
    rp <- rv$repeat_data
    if (!is.null(rp)) {
      # Filtrer repeat_data aussi selon le rôle via les IDs du main_data filtré
      main_ids <- mon_data()$id
      parent_cols <- intersect(names(rp), c("parent_id", "interview__id"))
      if (length(parent_cols) > 0) {
        rp <- rp[rp[[parent_cols[1]]] %in% main_ids, ]
      }
      n <- nrow(rp)
    } else {
      n <- 0
    }
    create_kpi_card("shopping-cart", format_number(n), "Commandes détaillées", "card-warning")
  })
  
  # --- KPI : Taux de complétion ---
  output$kpi_taux_completion <- renderUI({
    df <- mon_data()
    if (nrow(df) > 0) {
      char_cols <- sapply(df, is.character)
      if (any(char_cols)) {
        pct <- round(mean(!is.na(as.matrix(df[, char_cols, drop = FALSE]))) * 100, 1)
      } else {
        pct <- 100
      }
    } else {
      pct <- 0
    }
    create_kpi_card("check-circle", paste0(pct, "%"), "Taux de complétion", "card-danger")
  })
  
  # --- Graphique : Évolution journalière ---
  output$chart_evolution <- renderEcharts4r({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) {
      return(data.frame(.date = Sys.Date(), n = 0L, cumul = 0L) %>%
        e_charts(.date) %>% e_bar(n, name = "Soumissions/jour") %>% e_line(cumul, name = "Cumul", y_index = 1) %>%
        e_theme("walden") %>% e_title("Aucune donnée"))
    }
    cols <- get_filter_columns_from_data(df)
    if (is.null(cols$date_soumission)) {
      return(data.frame(.date = Sys.Date(), n = 0L, cumul = 0L) %>%
        e_charts(.date) %>% e_bar(n, name = "Soumissions/jour") %>% e_theme("walden") %>% e_title("Colonne date absente"))
    }
    daily <- tryCatch({
      df %>%
        mutate(.date = as.Date(.data[[cols$date_soumission]])) %>%
        filter(!is.na(.date)) %>%
        count(.date, name = "n") %>%
        arrange(.date) %>%
        mutate(cumul = cumsum(n))
    }, error = function(e) data.frame(.date = Sys.Date(), n = 0L, cumul = 0L))
    if (is.null(daily) || nrow(daily) == 0) daily <- data.frame(.date = Sys.Date(), n = 0L, cumul = 0L)
    daily %>%
      e_charts(.date) %>%
      e_bar(n, name = "Soumissions/jour",
            itemStyle = list(
              color = htmlwidgets::JS(sprintf(
                "new echarts.graphic.LinearGradient(0, 0, 0, 1, 
                  [{offset: 0, color: '%s'}, {offset: 1, color: '%s'}])",
                COLORS$secondary, COLORS$accent
              )),
              borderRadius = c(4, 4, 0, 0)
            )) %>%
      e_line(cumul, name = "Cumul", y_index = 1,
             lineStyle = list(width = 3),
             itemStyle = list(color = COLORS$danger),
             smooth = TRUE) %>%
      e_y_axis(index = 1, show = TRUE, name = "Cumul") %>%
      e_y_axis(name = "Par jour") %>%
      e_x_axis(name = "Date", axisLabel = list(rotate = 30)) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(bottom = 0) %>%
      e_grid(left = "8%", right = "8%", bottom = "15%") %>%
      e_animation(duration = 1000) %>%
      e_datazoom(type = "slider", start = 0, end = 100) %>%
      e_toolbox_feature(feature = "saveAsImage") %>%
      e_theme("walden")
  })
  
  # --- Graphique : Répartition par type ---
  output$chart_type_commercant <- renderEcharts4r({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) {
      return(data.frame(type = "Aucune donnée", n = 0L) %>% e_charts(type) %>% e_pie(n, radius = c("45%", "75%")) %>% e_theme("walden"))
    }
    cols <- get_filter_columns_from_data(df)
    if (is.null(cols$type_commercant)) {
      return(data.frame(type = "Colonne type absente", n = 0L) %>% e_charts(type) %>% e_pie(n, radius = c("45%", "75%")) %>% e_theme("walden"))
    }
    type_data <- tryCatch({
      df %>%
        count(type = .data[[cols$type_commercant]], name = "n") %>%
        filter(!is.na(type))
    }, error = function(e) data.frame(type = character(), n = integer()))
    if (is.null(type_data) || nrow(type_data) == 0) type_data <- data.frame(type = "Aucune modalité", n = 0L)
    type_data %>%
      e_charts(type) %>%
      e_pie(n, radius = c("45%", "75%"),
            label = list(show = TRUE, formatter = "{b}\n{d}%", fontSize = 11),
            itemStyle = list(borderRadius = 8, borderColor = "#fff", borderWidth = 2),
            emphasis = list(itemStyle = list(shadowBlur = 10, shadowColor = "rgba(0,0,0,0.3)"))) %>%
      e_color(c(COLORS$accent, COLORS$secondary, COLORS$warning, COLORS$danger, "#9B59B6")) %>%
      e_tooltip(formatter = htmlwidgets::JS(
        "function(params) { return params.name + ': ' + params.value + ' (' + params.percent + '%)'; }"
      )) %>%
      e_legend(orient = "vertical", right = "5%", top = "center") %>%
      e_animation(duration = 800)
  })
  
  # --- Graphique : Soumissions par enquêteur ---
  output$chart_par_enqueteur <- renderEcharts4r({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) {
      return(data.frame(enqueteur = "Aucune donnée", n = 0L) %>%
        e_charts(enqueteur) %>% e_bar(n, name = "Soumissions") %>% e_theme("walden"))
    }
    col_enq <- get_filter_columns_from_data(df)$enqueteur
    if (is.null(col_enq)) {
      return(data.frame(enqueteur = "Aucune colonne enquêteur", n = 0L) %>%
        e_charts(enqueteur) %>% e_bar(n, name = "Soumissions") %>% e_theme("walden"))
    }
    enq_data <- tryCatch({
      df %>%
        count(enqueteur = .data[[col_enq]], name = "n") %>%
        filter(!is.na(enqueteur) & nzchar(trimws(as.character(enqueteur)))) %>%
        arrange(desc(n)) %>%
        head(15)
    }, error = function(e) data.frame(enqueteur = character(), n = integer()))
    if (is.null(enq_data) || nrow(enq_data) == 0) {
      return(data.frame(enqueteur = "Aucun enquêteur", n = 0L) %>%
        e_charts(enqueteur) %>% e_bar(n, name = "Soumissions") %>% e_theme("walden"))
    }
    enq_data %>%
      e_charts(enqueteur) %>%
      e_bar(n, name = "Soumissions",
            itemStyle = list(
              color = htmlwidgets::JS(sprintf(
                "new echarts.graphic.LinearGradient(0, 0, 1, 0, 
                  [{offset: 0, color: '%s'}, {offset: 1, color: '%s'}])",
                COLORS$accent, COLORS$secondary
              )),
              borderRadius = c(0, 4, 4, 0)
            )) %>%
      e_flip_coords() %>%
      e_y_axis(inverse = TRUE) %>%
      e_x_axis(name = "Nombre") %>%
      e_tooltip() %>%
      e_grid(left = "25%") %>%
      e_animation(duration = 600) %>%
      e_theme("walden")
  })
  
  # --- Graphique : Progression horaire ---
  output$chart_progression_horaire <- renderEcharts4r({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) {
      hour_data <- data.frame(.heure = 8:17, n = 0L)
    } else {
      hour_cols <- intersect(names(df), c("heure_debut", "start_time", "start", "submission_time", "submission_date"))
      hour_data <- if (length(hour_cols) == 0) {
        data.frame(.heure = 8:17, n = 0L)
      } else {
        tryCatch({
          col_h <- hour_cols[1]
          if (col_h %in% c("heure_debut", "start_time", "start") && is.character(df[[col_h]][1])) {
            df %>% mutate(.heure = as.integer(substr(as.character(.data[[col_h]]), 1, 2))) %>%
              filter(!is.na(.heure), .heure >= 0, .heure <= 23) %>% count(.heure, name = "n")
          } else {
            dt <- as.POSIXct(df[[col_h]], tz = "UTC")
            h <- as.integer(format(dt, "%H"))
            data.frame(.heure = h[!is.na(h) & h >= 0 & h <= 23]) %>% count(.heure, name = "n")
          }
        }, error = function(e) data.frame(.heure = 8:17, n = 0L))
      }
    }
    if (is.null(hour_data) || nrow(hour_data) == 0) hour_data <- data.frame(.heure = 8L, n = 0L)
    hour_data %>%
      e_charts(.heure) %>%
      e_area(n, name = "Soumissions", smooth = TRUE,
             areaStyle = list(color = htmlwidgets::JS(
               "new echarts.graphic.LinearGradient(0,0,0,1,[{offset:0,color:'rgba(24,188,156,0.5)'},{offset:1,color:'rgba(24,188,156,0.05)'}])"
             )),
             lineStyle = list(width = 3, color = COLORS$secondary)) %>%
      e_x_axis(name = "Heure", min = 6, max = 20) %>%
      e_y_axis(name = "Soumissions") %>%
      e_tooltip(trigger = "axis") %>%
      e_mark_line(data = list(type = "average"), title = "Moyenne") %>%
      e_grid(left = "10%", right = "5%") %>%
      e_animation(duration = 800) %>%
      e_theme("walden")
  })
  
  # --- Tableau : Dernières soumissions ---
  output$table_dernieres_soumissions <- renderDT({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) {
      return(datatable(data.frame(Message = "Aucune donnée à afficher. Modifiez les filtres ou chargez les données."), rownames = FALSE, options = list(dom = "t")))
    }
    cols <- get_filter_columns_from_data(df)
    show_cols <- c(cols$date_soumission, cols$nom_commercant, cols$type_commercant,
      cols$region, cols$departement, cols$commune, cols$milieu, cols$enqueteur)
    show_cols <- show_cols[!sapply(show_cols, is.null)]
    show_cols <- intersect(names(df), show_cols)
    if (length(show_cols) == 0) show_cols <- names(df)
    if (length(show_cols) > 15) show_cols <- show_cols[1:15]
    display_df <- df[, show_cols, drop = FALSE]
    if (!is.null(cols$date_soumission) && cols$date_soumission %in% names(display_df)) {
      display_df <- display_df %>% arrange(desc(.data[[cols$date_soumission]]))
    }
    display_df <- head(display_df, 50)
    
    datatable(display_df, rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "frtip",
        language = list(search = "Rechercher :", info = "_START_ à _END_ sur _TOTAL_",
          paginate = list(previous = "Précédent", `next` = "Suivant"),
          emptyTable = "Aucune donnée disponible")),
      class = "display compact stripe hover"
    )
  })
  
  # ===========================================================
  # LEADERBOARD : Classement gamifié des enquêteurs
  # ===========================================================
  output$mon_leaderboard <- renderUI({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) return(tags$p(class = "text-muted", "Aucune donnée."))
    col_enq <- get_filter_columns_from_data(df)$enqueteur
    if (is.null(col_enq) || !col_enq %in% names(df)) return(tags$p(class = "text-muted", "Colonne enquêteur absente."))
    
    objectif <- 10  # fiches/jour par défaut
    leaderboard <- tryCatch({
      df %>%
        count(enqueteur = .data[[col_enq]], name = "total") %>%
        filter(!is.na(enqueteur) & nzchar(trimws(as.character(enqueteur)))) %>%
        arrange(desc(total))
    }, error = function(e) data.frame(enqueteur = character(), total = integer()))
    
    if (is.null(leaderboard) || nrow(leaderboard) == 0) return(tags$p(class = "text-muted", "Aucun enquêteur dans les données filtrées."))
    
    max_val <- max(leaderboard$total, na.rm = TRUE)
    if (!is.finite(max_val) || max_val <= 0) max_val <- 1
    medals <- c("gold" = "#FFD700", "silver" = "#C0C0C0", "bronze" = "#CD7F32")
    
    lb_items <- lapply(seq_len(nrow(leaderboard)), function(i) {
      enq   <- as.character(leaderboard$enqueteur[i])
      total <- as.integer(leaderboard$total[i])
      pct   <- round(total / max_val * 100)
      
      # Médaille
      medal_html <- if (i == 1) {
        sprintf('<span class="lb-medal" style="color:%s;"><i class="fas fa-trophy"></i></span>', medals["gold"])
      } else if (i == 2) {
        sprintf('<span class="lb-medal" style="color:%s;"><i class="fas fa-medal"></i></span>', medals["silver"])
      } else if (i == 3) {
        sprintf('<span class="lb-medal" style="color:%s;"><i class="fas fa-medal"></i></span>', medals["bronze"])
      } else {
        sprintf('<span class="lb-rank">#%d</span>', i)
      }
      
      bar_color <- if (pct >= 75) COLORS$secondary else if (pct >= 50) COLORS$accent else COLORS$warning
      
      tags$div(class = "lb-row", 
        style = if (i <= 3) "background:rgba(255,215,0,0.04);" else "",
        HTML(medal_html),
        tags$span(class = "lb-name", enq),
        tags$div(class = "lb-bar-wrap",
          tags$div(class = "lb-bar", 
            style = sprintf("width:%s%%;background:%s;", pct, bar_color))
        ),
        tags$span(class = "lb-count", total)
      )
    })
    
    tags$div(class = "leaderboard-list", lb_items)
  })
  
  # ===========================================================
  # COMPARAISON TEMPORELLE : Période 1 vs Période 2
  # ===========================================================
  output$mon_comparison_cards <- renderUI({
    df <- mon_data()
    if (is.null(df) || nrow(df) == 0) return(tags$p(class = "text-muted small", "Aucune donnée pour comparer."))
    cols <- get_filter_columns_from_data(df)
    if (is.null(cols$date_soumission)) return(tags$p(class = "text-muted small", "Colonne date absente."))
    
    p1 <- input$mon_compare_p1
    p2 <- input$mon_compare_p2
    if (is.null(p1) || is.null(p2) || length(p1) < 2 || length(p2) < 2) return(tags$p(class = "text-muted small", "Choisir les deux périodes."))
    p1_start <- as.Date(p1[1]); p1_end <- as.Date(p1[2])
    p2_start <- as.Date(p2[1]); p2_end <- as.Date(p2[2])
    if (is.na(p1_start) || is.na(p1_end) || is.na(p2_start) || is.na(p2_end)) return(tags$p(class = "text-muted small", "Dates invalides."))

    dates <- as.Date(df[[cols$date_soumission]])
    df_p1 <- df[!is.na(dates) & dates >= p1_start & dates <= p1_end, ]
    df_p2 <- df[!is.na(dates) & dates >= p2_start & dates <= p2_end, ]
    
    n1 <- nrow(df_p1); n2 <- nrow(df_p2)
    delta_n <- n2 - n1
    pct_n   <- if (n1 > 0 && is.finite(delta_n / n1)) round((delta_n / n1) * 100, 1) else 0
    if (!is.finite(pct_n)) pct_n <- 0

    # Durée moyenne (éviter NA/NaN)
    dur_cols <- intersect(names(df), c("duree_minutes", "duration"))
    if (length(dur_cols) > 0) {
      d1 <- mean(as.numeric(df_p1[[dur_cols[1]]]), na.rm = TRUE)
      d2 <- mean(as.numeric(df_p2[[dur_cols[1]]]), na.rm = TRUE)
      d1 <- if (is.na(d1) || !is.finite(d1)) 0 else d1
      d2 <- if (is.na(d2) || !is.finite(d2)) 0 else d2
      delta_d <- round(d2 - d1, 1)
      if (!is.finite(delta_d)) delta_d <- 0
    } else { d1 <- 0; d2 <- 0; delta_d <- 0 }

    make_compare_card <- function(label, val1, val2, delta, pct_change, icon) {
      delta      <- if (is.na(delta) || !is.finite(delta)) 0 else delta
      pct_change <- if (is.na(pct_change) || !is.finite(pct_change)) 0 else pct_change
      is_up      <- delta > 0
      color      <- if (is_up) COLORS$success else COLORS$danger
      arrow      <- if (is_up) "arrow-up" else "arrow-down"
      sign_ch    <- if (pct_change >= 0) "+" else ""
      
      tags$div(class = "compare-card",
        tags$div(class = "compare-icon", tags$i(class = paste0("fas fa-", icon))),
        tags$div(class = "compare-label", label),
        tags$div(class = "compare-values",
          tags$span(class = "cv-old", val1),
          tags$i(class = "fas fa-arrow-right", style = "color:#95A5A6;margin:0 6px;font-size:0.7rem;"),
          tags$span(class = "cv-new", val2)
        ),
        tags$div(class = "compare-delta", style = sprintf("color:%s;", color),
          tags$i(class = paste0("fas fa-", arrow)),
          sprintf(" %s%s%%", sign_ch, pct_change)
        )
      )
    }
    
    tagList(
      make_compare_card("Soumissions", n1, n2, delta_n, pct_n, "paper-plane"),
      make_compare_card("Durée moy. (min)", round(d1,1), round(d2,1), delta_d,
        if (d1 > 0) round((delta_d/d1)*100,1) else 0, "clock")
    )
  })
}
