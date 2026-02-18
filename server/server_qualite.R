# ============================================================
# Serveur : Contrôle Qualité
# Détection d'erreurs, doublons - filtrage par rôle
# ============================================================

server_qualite <- function(input, output, session, rv) {
  
  # --- Filtres appliqués au clic sur "Filtrer" (sinon réinitialisés avec les données) ---
  qc_applied <- reactiveVal(list(statut = "tous", type = "tous", enqueteur = "tous", erreur_type = "toutes"))
  observeEvent(rv$main_data, {
    if (!is.null(rv$main_data)) qc_applied(list(statut = "tous", type = "tous", enqueteur = "tous", erreur_type = "toutes"))
  })
  observeEvent(input$qc_appliquer_filtres, {
    qc_applied(list(
      statut     = input$qc_filtre_statut,
      type       = input$qc_filtre_type,
      enqueteur  = input$qc_filtre_enqueteur,
      erreur_type = input$qc_filtre_erreur_type
    ))
  })

  # --- Contrôle qualité : noms de colonnes récupérés depuis la base connectée ---
  run_quality_checks <- reactive({
    req(rv$main_data, rv$user)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    n <- nrow(df)
    if (n == 0) return(NULL)
    cols <- get_filter_columns_from_data(df)
    
    df$qc_statut <- "Valide"
    df$qc_erreurs <- ""
    
    # GPS manquant (colonnes lat/lon dans la base)
    lat_cols <- intersect(names(df), c("latitude", "lat", "gps_boutique_latitude", "gps_latitude"))
    lon_cols <- intersect(names(df), c("longitude", "lon", "gps_boutique_longitude", "gps_longitude"))
    if (length(lat_cols) > 0 && length(lon_cols) > 0) {
      gps_missing <- is.na(df[[lat_cols[1]]]) | is.na(df[[lon_cols[1]]])
      df$qc_statut[gps_missing] <- "Erreur"
      df$qc_erreurs[gps_missing] <- paste0(df$qc_erreurs[gps_missing], "GPS manquant; ")
    }
    
    # Durée anormale
    dur_cols <- intersect(names(df), c("duree_minutes", "duration", "duree"))
    if (length(dur_cols) > 0) {
      duree <- as.numeric(df[[dur_cols[1]]])
      trop_court <- !is.na(duree) & duree < 5
      trop_long <- !is.na(duree) & duree > 120
      df$qc_statut[trop_court | trop_long] <- ifelse(df$qc_statut[trop_court | trop_long] == "Erreur", "Erreur", "Attention")
      df$qc_erreurs[trop_court] <- paste0(df$qc_erreurs[trop_court], "Durée trop courte; ")
      df$qc_erreurs[trop_long] <- paste0(df$qc_erreurs[trop_long], "Durée trop longue; ")
    }
    
    # Doublons (nom commerçant depuis la base)
    if (!is.null(cols$nom_commercant)) {
      dups <- duplicated(df[[cols$nom_commercant]]) | duplicated(df[[cols$nom_commercant]], fromLast = TRUE)
      df$qc_statut[dups & df$qc_statut == "Valide"] <- "Attention"
      df$qc_erreurs[dups] <- paste0(df$qc_erreurs[dups], "Doublon potentiel; ")
    }
    
    # Champs vides (colonnes requises détectées dans la base)
    required_cols <- c(cols$nom_commercant, cols$type_commercant, cols$region)
    required_cols <- required_cols[!sapply(required_cols, is.null)]
    for (col in required_cols) {
      if (col %in% names(df)) {
        missing <- is.na(df[[col]]) | df[[col]] == ""
        df$qc_statut[missing] <- "Erreur"
        df$qc_erreurs[missing] <- paste0(df$qc_erreurs[missing], col, " vide; ")
      }
    }
    
    df$qc_erreurs <- trimws(gsub(";\\s*$", "", df$qc_erreurs))
    df$qc_erreurs[df$qc_erreurs == ""] <- "-"
    df
  })
  
  qc_filtered <- reactive({
    df <- run_quality_checks()
    req(df)
    f <- qc_applied()
    if (is.null(f)) f <- list(statut = "tous", type = "tous", enqueteur = "tous", erreur_type = "toutes")
    cols <- get_filter_columns_from_data(df)
    if (!is.null(f$statut) && f$statut != "tous") {
      statut_map <- c("valide" = "Valide", "erreur" = "Erreur", "attention" = "Attention", "doublon" = "Attention")
      target <- statut_map[[f$statut]]
      if (!is.na(target)) df <- df[df$qc_statut == target, , drop = FALSE]
    }
    if (!is.null(f$type) && f$type != "tous" && !is.null(cols$type_commercant)) {
      df <- df[grepl(f$type, tolower(df[[cols$type_commercant]]), fixed = FALSE), , drop = FALSE]
    }
    if (!is.null(f$enqueteur) && f$enqueteur != "tous" && !is.null(cols$enqueteur)) {
      df <- df[as.character(df[[cols$enqueteur]]) == as.character(f$enqueteur), , drop = FALSE]
    }
    if (!is.null(f$erreur_type) && f$erreur_type != "toutes") {
      err_map <- c(
        gps_manquant = "GPS manquant",
        prix_aberrant = "Prix aberrant",
        quantite_aberrante = "Quantité aberrante",
        champ_vide = " vide",
        duree_anormale = "Durée trop",
        doublon = "Doublon potentiel"
      )
      search_str <- err_map[f$erreur_type]
      if (!is.na(search_str)) df <- df[grepl(search_str, df$qc_erreurs, fixed = TRUE), , drop = FALSE]
    }
    df
  })
  
  output$qc_kpi_total <- renderUI({
    df <- run_quality_checks(); n <- if (!is.null(df)) nrow(df) else 0
    create_kpi_card("database", format_number(n), "Fiches analysées", "card-primary")
  })
  output$qc_kpi_erreurs <- renderUI({
    df <- run_quality_checks(); n <- if (!is.null(df)) sum(df$qc_statut == "Erreur") else 0
    create_kpi_card("times-circle", format_number(n), "Erreurs détectées", "card-danger")
  })
  output$qc_kpi_doublons <- renderUI({
    df <- run_quality_checks(); n <- if (!is.null(df)) sum(grepl("Doublon", df$qc_erreurs)) else 0
    create_kpi_card("clone", format_number(n), "Doublons potentiels", "card-warning")
  })
  output$qc_kpi_taux_erreur <- renderUI({
    df <- run_quality_checks()
    pct <- if (!is.null(df) && nrow(df) > 0) round(sum(df$qc_statut != "Valide") / nrow(df) * 100, 1) else 0
    card_class <- if (pct > 15) "card-danger" else if (pct > 5) "card-warning" else "card-success"
    create_kpi_card("percentage", paste0(pct, "%"), "Taux d'erreur", card_class)
  })
  
  output$chart_erreurs_type <- renderEcharts4r({
    df <- run_quality_checks(); req(df, nrow(df) > 0)
    all_errors <- unlist(strsplit(df$qc_erreurs[df$qc_erreurs != "-"], ";\\s*"))
    if (length(all_errors) == 0) return(data.frame(type = "Aucune", n = 0) %>% e_charts(type) %>% e_bar(n))
    error_counts <- as.data.frame(table(all_errors), stringsAsFactors = FALSE)
    names(error_counts) <- c("type", "n"); error_counts <- error_counts %>% arrange(desc(n))
    error_counts %>% e_charts(type) %>%
      e_bar(n, name = "Nombre", itemStyle = list(color = htmlwidgets::JS(sprintf(
        "new echarts.graphic.LinearGradient(0,0,1,0,[{offset:0,color:'%s'},{offset:1,color:'%s'}])", COLORS$danger, COLORS$warning
      )), borderRadius = c(0, 4, 4, 0))) %>%
      e_flip_coords() %>% e_y_axis(inverse = TRUE) %>% e_tooltip() %>% e_grid(left = "40%") %>% e_theme("walden")
  })
  
  output$chart_erreurs_enqueteur <- renderEcharts4r({
    df <- run_quality_checks()
    if (is.null(df) || nrow(df) == 0) return(data.frame(enqueteur = "Aucune donnée", erreurs = 0L) %>% e_charts(enqueteur) %>% e_bar(erreurs) %>% e_theme("walden"))
    col_enq <- get_filter_columns_from_data(df)$enqueteur
    if (is.null(col_enq)) return(data.frame(enqueteur = "Colonne enquêteur absente", erreurs = 0L) %>% e_charts(enqueteur) %>% e_bar(erreurs) %>% e_theme("walden"))
    enq_errors <- tryCatch({
      df %>% filter(qc_statut != "Valide") %>% count(enqueteur = .data[[col_enq]], name = "erreurs") %>% arrange(desc(erreurs))
    }, error = function(e) data.frame(enqueteur = character(), erreurs = integer()))
    if (is.null(enq_errors) || nrow(enq_errors) == 0) return(data.frame(enqueteur = "Aucune erreur par enquêteur", erreurs = 0L) %>% e_charts(enqueteur) %>% e_bar(erreurs) %>% e_theme("walden"))
    enq_errors %>% e_charts(enqueteur) %>%
      e_bar(erreurs, name = "Erreurs", itemStyle = list(color = COLORS$warning, borderRadius = c(4, 4, 0, 0))) %>%
      e_tooltip() %>% e_x_axis(axisLabel = list(rotate = 30)) %>% e_theme("walden")
  })
  
  output$table_controle_qualite <- renderDT({
    df <- qc_filtered()
    if (is.null(df) || nrow(df) == 0) return(datatable(data.frame(Message = "Aucune donnée à afficher."), rownames = FALSE, options = list(dom = "t")))
    cols <- get_filter_columns_from_data(df)
    show_cols <- c(cols$nom_commercant, cols$type_commercant, cols$region, cols$enqueteur, cols$date_soumission, "duree_minutes", "qc_statut", "qc_erreurs")
    show_cols <- show_cols[!sapply(show_cols, is.null)]
    show_cols <- intersect(names(df), show_cols)
    datatable(df[, show_cols, drop = FALSE], rownames = FALSE, filter = "top", escape = FALSE,
      options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip",
        language = list(search = "Rechercher :", info = "_START_ à _END_ sur _TOTAL_",
          paginate = list(previous = "Précédent", `next` = "Suivant"), emptyTable = "Aucune erreur")),
      class = "display compact stripe hover") %>%
      formatStyle("qc_statut", backgroundColor = styleEqual(
        c("Valide", "Erreur", "Attention"),
        c("rgba(24,188,156,0.15)", "rgba(231,76,60,0.15)", "rgba(243,156,18,0.15)")), fontWeight = "bold")
  })
  
  output$qc_download_rapport <- downloadHandler(
    filename = function() paste0("rapport_qc_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      df <- qc_filtered(); wb <- createWorkbook()
      addWorksheet(wb, "Contrôle Qualité"); writeData(wb, "Contrôle Qualité", df)
      hs <- createStyle(fontColour = "#FFFFFF", fgFill = "#2C3E50", halign = "center", textDecoration = "bold")
      addStyle(wb, "Contrôle Qualité", hs, rows = 1, cols = 1:ncol(df))
      setColWidths(wb, "Contrôle Qualité", cols = 1:ncol(df), widths = "auto")
      saveWorkbook(wb, file, overwrite = TRUE)
    })
  
  # ===========================================================
  # PARADATA : Durée des enquêtes
  # ===========================================================
  output$qc_paradata_duree <- renderEcharts4r({
    df <- run_quality_checks(); req(df, nrow(df) > 0)
    dur_cols <- intersect(names(df), c("duree_minutes", "duration", "duree"))  # duree_minutes dérivée de start/end si absente
    if (length(dur_cols) == 0) {
      return(data.frame(tranche = "—", n = 0) %>% e_charts(tranche) %>% e_bar(n, name = "Enquêtes") %>%
        e_title("Aucune donnée de durée", subtext = "Le formulaire doit contenir les champs start et end (début et fin d'entretien) pour afficher les paradata.") %>%
        e_theme("walden"))
    }
    df$dur <- as.numeric(df[[dur_cols[1]]])
    duree_dist <- df %>% filter(!is.na(dur)) %>%
      mutate(tranche = cut(dur, breaks = c(0, 5, 15, 30, 45, 60, 120, Inf),
        labels = c("<5min", "5-15min", "15-30min", "30-45min", "45-60min", "1-2h", ">2h"),
        include.lowest = TRUE)) %>%
      count(tranche, name = "n")
    if (nrow(duree_dist) == 0) {
      return(data.frame(tranche = "—", n = 0) %>% e_charts(tranche) %>% e_bar(n, name = "Enquêtes") %>%
        e_title("Aucune durée renseignée", subtext = "Vérifiez que start et end sont bien remplis dans les soumissions.") %>%
        e_theme("walden"))
    }
    duree_dist %>% e_charts(tranche) %>%
      e_bar(n, name = "Enquêtes",
        itemStyle = list(borderRadius = c(4,4,0,0),
          color = htmlwidgets::JS("function(p){var c=['#E74C3C','#18BC9C','#3498DB','#3498DB','#18BC9C','#F39C12','#E74C3C'];return c[p.dataIndex]||'#95A5A6';}"))) %>%
      e_tooltip() %>% e_x_axis(axisLabel = list(rotate = 30)) %>%
      e_mark_line(data = list(list(xAxis = "<5min", lineStyle = list(color = "#E74C3C", type = "dashed")),
                              list(xAxis = ">2h", lineStyle = list(color = "#E74C3C", type = "dashed")))) %>%
      e_theme("walden")
  })
  
  # --- Performance par enquêteur ---
  output$qc_paradata_perf <- renderEcharts4r({
    df <- run_quality_checks()
    if (is.null(df) || nrow(df) == 0) return(data.frame(enqueteur = "Aucune donnée", moy = 0, med = 0) %>% e_charts(enqueteur) %>% e_bar(moy) %>% e_theme("walden"))
    dur_cols <- intersect(names(df), c("duree_minutes", "duration", "duree"))
    col_enq <- get_filter_columns_from_data(df)$enqueteur
    if (length(dur_cols) == 0) return(data.frame(enqueteur = "—", moy = 0, med = 0) %>% e_charts(enqueteur) %>% e_bar(moy) %>%
      e_title("Aucune donnée de durée", subtext = "Champs start et end requis pour la performance par enquêteur.") %>% e_theme("walden"))
    if (is.null(col_enq)) return(data.frame(enqueteur = "Colonne enquêteur absente", moy = 0, med = 0) %>% e_charts(enqueteur) %>% e_bar(moy) %>% e_theme("walden"))
    perf <- tryCatch({
      df %>%
        group_by(enqueteur = .data[[col_enq]]) %>%
        summarise(
          moy = round(mean(as.numeric(.data[[dur_cols[1]]]), na.rm = TRUE), 1),
          med = round(median(as.numeric(.data[[dur_cols[1]]]), na.rm = TRUE), 1),
          .groups = "drop") %>%
        filter(!is.na(enqueteur)) %>% arrange(moy)
    }, error = function(e) data.frame(enqueteur = character(), moy = numeric(), med = numeric()))
    if (is.null(perf) || nrow(perf) == 0) return(data.frame(enqueteur = "Aucun enquêteur", moy = 0, med = 0) %>% e_charts(enqueteur) %>% e_bar(moy) %>% e_theme("walden"))
    perf %>% e_charts(enqueteur) %>%
      e_bar(moy, name = "Moyenne (min)", itemStyle = list(color = COLORS$accent, borderRadius = c(0,4,4,0))) %>%
      e_bar(med, name = "Médiane (min)", itemStyle = list(color = COLORS$secondary, borderRadius = c(0,4,4,0))) %>%
      e_flip_coords() %>% e_y_axis(inverse = TRUE) %>%
      e_tooltip(trigger = "axis") %>% e_legend(bottom = 0) %>%
      e_grid(left = "25%") %>% e_theme("walden")
  })
  
  # --- Enquêtes suspectes (< 5 min ou > 2h) ---
  output$qc_paradata_suspects <- renderDT({
    df <- run_quality_checks(); req(df, nrow(df) > 0)
    dur_cols <- intersect(names(df), c("duree_minutes", "duration", "duree"))
    if (length(dur_cols) == 0) {
      return(datatable(data.frame(Message = "Aucune donnée de durée. Le formulaire doit contenir les champs start et end (début et fin d'entretien) pour afficher les enquêtes suspectes (< 5 min ou > 2h)."),
        rownames = FALSE, options = list(dom = "t", paging = FALSE),
        class = "display compact stripe") %>% formatStyle("Message", color = "#7F8C8D"))
    }
    df$dur <- as.numeric(df[[dur_cols[1]]])
    suspects <- df[!is.na(df$dur) & (df$dur < 5 | df$dur > 120), ]
    show_cols <- intersect(names(suspects), c("a06a_raison_sociale", "nom_commercant", "enqueteur", "region",
      "submission_date", "duree_minutes", "duration", "duree", "qc_statut"))
    if (nrow(suspects) == 0) {
      return(datatable(data.frame(Message = "Aucune enquête suspecte (toutes les durées sont entre 5 min et 2 h)."),
        rownames = FALSE, options = list(dom = "t", paging = FALSE), class = "display compact stripe"))
    }
    dur_display <- dur_cols[1]
    datatable(suspects[, show_cols, drop = FALSE], rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "frtip",
        language = list(search = "Rechercher :", emptyTable = "Aucune enquête suspecte")),
      class = "display compact stripe hover") %>%
      formatStyle(dur_display,
        backgroundColor = styleInterval(c(5, 120), c("rgba(231,76,60,0.15)", "white", "rgba(231,76,60,0.15)")),
        fontWeight = "bold")
  })
}
