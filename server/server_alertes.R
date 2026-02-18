# ============================================================
# Serveur : Alertes Intelligentes
# Détection anomalies, règles configurables
# ============================================================

server_alertes <- function(input, output, session, rv) {
  
  # --- Moteur d'alertes ---
  alerts_data <- reactive({
    input$alert_refresh  # Dépendance au bouton
    req(rv$main_data, rv$user)
    
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    df <- ensure_unique_names(df)
    if (nrow(df) == 0) return(data.frame(type = character(), severite = character(), enqueteur = character(), detail = character(), stringsAsFactors = FALSE))
    
    alerts <- data.frame(
      type = character(), severite = character(), enqueteur = character(),
      detail = character(), stringsAsFactors = FALSE
    )
    
    seuil_inactif <- if (!is.null(input$alert_inactif_heures)) input$alert_inactif_heures else 6
    seuil_erreur  <- if (!is.null(input$alert_taux_erreur_seuil)) input$alert_taux_erreur_seuil else 15
    seuil_sigma   <- if (!is.null(input$alert_prix_sigma)) input$alert_prix_sigma else 3
    objectif_jour <- if (!is.null(input$alert_objectif_jour)) input$alert_objectif_jour else 10
    
    col_enq   <- get_enqueteur_column(df)
    date_cols <- intersect(names(df), c("submission_date", "submission_time", "date_enquete"))
    name_cols <- intersect(names(df), c("a06a_raison_sociale", "nom_commercant", "nom"))
    
    # --- 1. Enquêteurs inactifs ---
    if (!is.null(col_enq) && length(date_cols) > 0) {
      enq_last <- df %>%
        group_by(enq = .data[[col_enq]]) %>%
        summarise(last_date = max(as.Date(.data[[date_cols[1]]]), na.rm = TRUE), .groups = "drop")
      
      heures_depuis <- as.numeric(difftime(Sys.Date(), enq_last$last_date, units = "hours"))
      inactifs <- enq_last[heures_depuis > seuil_inactif, ]
      
      if (nrow(inactifs) > 0) {
        alerts <- rbind(alerts, data.frame(
          type = "Enquêteur inactif",
          severite = ifelse(heures_depuis[heures_depuis > seuil_inactif] > seuil_inactif * 2, "Critique", "Attention"),
          enqueteur = inactifs$enq,
          detail = paste0("Inactif depuis ", round(heures_depuis[heures_depuis > seuil_inactif] / 24, 1), " jour(s)"),
          stringsAsFactors = FALSE
        ))
      }
    }
    
    # --- 2. Taux d'erreur élevé par enquêteur ---
    if (!is.null(col_enq)) {
      dur_cols <- intersect(names(df), c("duree_minutes", "duration"))
      if (length(dur_cols) > 0) {
        enq_stats <- df %>%
          group_by(enq = .data[[col_enq]]) %>%
          summarise(
            n = n(),
            n_erreur = sum(as.numeric(.data[[dur_cols[1]]]) < 5 | as.numeric(.data[[dur_cols[1]]]) > 120, na.rm = TRUE),
            taux = round(n_erreur / n * 100, 1),
            .groups = "drop"
          )
        
        haut_erreur <- enq_stats[enq_stats$taux > seuil_erreur, ]
        if (nrow(haut_erreur) > 0) {
          alerts <- rbind(alerts, data.frame(
            type = "Taux d'erreur élevé",
            severite = ifelse(haut_erreur$taux > seuil_erreur * 1.5, "Critique", "Attention"),
            enqueteur = haut_erreur$enq,
            detail = paste0(haut_erreur$taux, "% d'erreurs (", haut_erreur$n_erreur, "/", haut_erreur$n, ")"),
            stringsAsFactors = FALSE
          ))
        }
      }
    }
    
    # --- 3. Prix aberrants (> N sigma) ---
    if (!is.null(rv$repeat_data) && nrow(rv$repeat_data) > 0) {
      rp <- ensure_unique_names(rv$repeat_data)
      prix_cols <- intersect(names(rp), c("prix_unitaire", "prix", "price"))
      if (length(prix_cols) > 0) {
        prix <- as.numeric(rp[[prix_cols[1]]])
        prix_mean <- mean(prix, na.rm = TRUE)
        prix_sd   <- sd(prix, na.rm = TRUE)
        aberrants  <- which(!is.na(prix) & abs(prix - prix_mean) > seuil_sigma * prix_sd)
        
        if (length(aberrants) > 0) {
          prod_cols <- intersect(names(rp), c("produit", "product"))
          for (idx in head(aberrants, 10)) {
            produit <- if (length(prod_cols) > 0) rp[[prod_cols[1]]][idx] else "?"
            alerts <- rbind(alerts, data.frame(
              type = "Prix aberrant",
              severite = "Attention",
              enqueteur = "-",
              detail = sprintf("%s : %s FCFA (moy: %s)", produit, format_number(prix[idx]), format_number(prix_mean)),
              stringsAsFactors = FALSE
            ))
          }
        }
      }
    }
    
    # --- 4. Doublons automatiques ---
    if (length(name_cols) > 0) {
      dup_names <- df[[name_cols[1]]][duplicated(df[[name_cols[1]]])]
      dup_names <- unique(dup_names[!is.na(dup_names)])
      
      if (length(dup_names) > 0) {
        for (dn in head(dup_names, 8)) {
          count <- sum(df[[name_cols[1]]] == dn, na.rm = TRUE)
          alerts <- rbind(alerts, data.frame(
            type = "Doublon détecté",
            severite = "Attention",
            enqueteur = "-",
            detail = sprintf("\"%s\" apparaît %d fois", dn, count),
            stringsAsFactors = FALSE
          ))
        }
      }
    }
    
    # --- 5. Objectif non atteint (aujourd'hui) ---
    if (!is.null(col_enq) && length(date_cols) > 0) {
      today_data <- df[as.Date(df[[date_cols[1]]]) == Sys.Date(), , drop = FALSE]
      today_data <- ensure_unique_names(today_data)
      if (nrow(today_data) > 0) {
        today_counts <- today_data %>%
          count(enq = .data[[col_enq]], name = "n")
        
        sous_objectif <- today_counts[today_counts$n < objectif_jour, ]
        if (nrow(sous_objectif) > 0) {
          alerts <- rbind(alerts, data.frame(
            type = "Objectif non atteint",
            severite = "Info",
            enqueteur = sous_objectif$enq,
            detail = paste0(sous_objectif$n, "/", objectif_jour, " fiches aujourd'hui"),
            stringsAsFactors = FALSE
          ))
        }
      }
    }
    
    # --- 6. Zones non couvertes ---
    reg_cols <- intersect(names(df), c("region", "zone"))
    if (length(reg_cols) > 0 && length(date_cols) > 0) {
      all_regions <- unique(df[[reg_cols[1]]])
      recent <- df[as.Date(df[[date_cols[1]]]) >= Sys.Date() - 7, ]
      recent_regions <- unique(recent[[reg_cols[1]]])
      non_couvertes <- setdiff(all_regions, recent_regions)
      
      if (length(non_couvertes) > 0) {
        for (zone in non_couvertes) {
          alerts <- rbind(alerts, data.frame(
            type = "Zone non couverte",
            severite = "Attention",
            enqueteur = "-",
            detail = paste0(zone, " : aucune soumission depuis 7 jours"),
            stringsAsFactors = FALSE
          ))
        }
      }
    }
    
    alerts
  })
  
  # --- KPIs ---
  output$alert_kpi_critical <- renderUI({
    df <- alerts_data()
    n <- sum(df$severite == "Critique")
    create_kpi_card("radiation", format_number(n), "Alertes critiques", "card-danger")
  })
  output$alert_kpi_warning <- renderUI({
    df <- alerts_data()
    n <- sum(df$severite == "Attention")
    create_kpi_card("exclamation-triangle", format_number(n), "Alertes attention", "card-warning")
  })
  output$alert_kpi_zones <- renderUI({
    df <- alerts_data()
    n <- sum(df$type == "Zone non couverte")
    create_kpi_card("map-marked-alt", format_number(n), "Zones non couvertes", "card-primary")
  })
  output$alert_kpi_doublons <- renderUI({
    df <- alerts_data()
    n <- sum(df$type == "Doublon détecté")
    create_kpi_card("clone", format_number(n), "Doublons détectés", "card-success")
  })
  
  # --- Tableau des alertes ---
  output$alert_table <- renderDT({
    df <- alerts_data()
    req(nrow(df) > 0)
    datatable(df, rownames = FALSE, filter = "top",
      colnames = c("Type", "Sévérité", "Enquêteur", "Détail"),
      options = list(pageLength = 15, scrollX = TRUE, dom = "frtip",
        order = list(list(1, "desc")),
        language = list(search = "Rechercher :", emptyTable = "Aucune alerte")),
      class = "display compact stripe hover") %>%
      formatStyle("severite",
        backgroundColor = styleEqual(c("Critique", "Attention", "Info"),
          c("rgba(231,76,60,0.15)", "rgba(243,156,18,0.15)", "rgba(52,152,219,0.1)")),
        color = styleEqual(c("Critique", "Attention", "Info"), c("#C0392B", "#E67E22", "#2980B9")),
        fontWeight = "bold")
  })
  
  # --- Graphique par type ---
  output$alert_chart_type <- renderEcharts4r({
    df <- alerts_data(); req(nrow(df) > 0)
    type_counts <- df %>% count(type, name = "n") %>% arrange(desc(n))
    type_counts %>% e_charts(type) %>%
      e_bar(n, itemStyle = list(borderRadius = c(0,4,4,0),
        color = htmlwidgets::JS("new echarts.graphic.LinearGradient(0,0,1,0,[{offset:0,color:'#E74C3C'},{offset:1,color:'#F39C12'}])"))) %>%
      e_flip_coords() %>% e_y_axis(inverse = TRUE) %>% e_tooltip() %>%
      e_grid(left = "35%") %>% e_theme("walden")
  })
  
  # --- Graphique par enquêteur ---
  output$alert_chart_enqueteur <- renderEcharts4r({
    df <- alerts_data(); req(nrow(df) > 0)
    enq_counts <- df %>% filter(enqueteur != "-") %>% count(enqueteur, name = "n") %>% arrange(desc(n))
    if (nrow(enq_counts) == 0) return(data.frame(x = "Aucun", n = 0) %>% e_charts(x) %>% e_bar(n))
    enq_counts %>% e_charts(enqueteur) %>%
      e_bar(n, itemStyle = list(color = COLORS$warning, borderRadius = c(4,4,0,0))) %>%
      e_tooltip() %>% e_x_axis(axisLabel = list(rotate = 30)) %>% e_theme("walden")
  })
}
