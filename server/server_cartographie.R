# ============================================================
# Serveur : Cartographie
# Visualisation géographique - filtrage par rôle
# ============================================================

server_cartographie <- function(input, output, session, rv) {

  output$carto_perimetre_message <- renderUI({
    req(rv$user)
    role <- trimws(tolower(as.character(rv$user$role)))
    if (role == "administrateur") return(tags$div())
    msg <- switch(role,
      enqueteur   = "Carte limitée à vos propres soumissions.",
      controleur  = "Carte limitée aux enquêteurs sous votre contrôle.",
      superviseur = "Carte limitée à votre équipe.",
      NULL
    )
    if (is.null(msg)) return(tags$div())
    tags$div(class = "alert alert-info mb-3 py-2", role = "alert", style = "font-size: 0.9rem;",
      tags$i(class = "fas fa-info-circle me-2"), msg
    )
  })

  # --- Données filtrées pour la carto (rôle + filtres) ---
  carto_data <- reactive({
    req(rv$main_data, rv$user)
    
    # Filtrage par rôle (questionnaires rejetés exclus)
    df <- filter_data_by_role(get_display_main_data(rv), rv$user, rv$users_db)
    
    # Colonnes GPS : priorité latitude/longitude (après normalisation), puis noms courants KOBO
    nms <- names(df)
    nms_low <- tolower(nms)
    lat_cols <- intersect(nms, c("latitude", "lat", "gps_boutique_latitude", "gps_latitude", "location_latitude", "boutique)_latitude", "BOUTIQUE)_LATITUDE"))
    if (length(lat_cols) == 0) {
      idx <- grep("latitude", nms_low, fixed = TRUE)
      if (length(idx) > 0) lat_cols <- nms[idx[1]]
    }
    lon_cols <- intersect(nms, c("longitude", "lon", "lng", "gps_boutique_longitude", "gps_longitude", "location_longitude", "boutique)_longitude", "BOUTIQUE)_LONGITUDE"))
    if (length(lon_cols) == 0) {
      idx <- grep("longitude", nms_low, fixed = TRUE)
      if (length(idx) > 0) lon_cols <- nms[idx[1]]
    }
    if (length(lat_cols) == 0 || length(lon_cols) == 0) return(NULL)
    
    df$lat_val <- as.numeric(df[[lat_cols[1]]])
    df$lon_val <- as.numeric(df[[lon_cols[1]]])
    df <- df %>% filter(!is.na(lat_val), !is.na(lon_val), abs(lat_val) <= 90, abs(lon_val) <= 180)
    
    # Filtre par type
    if (!is.null(input$carto_type) && input$carto_type != "tous") {
      type_cols <- intersect(names(df), c("a11_nature_entreprise", "nature_ent", "type_commercant", "type", "categorie"))
      if (length(type_cols) > 0) {
        df <- df[grepl(input$carto_type, tolower(df[[type_cols[1]]]), fixed = FALSE), ]
      }
    }
    
    # Filtre temporel (slider animation)
    if (!is.null(input$carto_date_slider)) {
      date_cols <- intersect(names(df), c("submission_date", "date_enquete", "today"))
      if (length(date_cols) > 0) {
        dates <- as.Date(df[[date_cols[1]]])
        df <- df[!is.na(dates) & dates <= input$carto_date_slider, ]
      }
    }
    
    df
  })
  
  type_palette <- c(
    "Détaillant" = "#3498DB", "Grossiste" = "#18BC9C",
    "Importateur" = "#F39C12", "Exportateur" = "#E74C3C"
  )
  
  output$carte_commercants <- renderLeaflet({
    leaflet() %>%
      setView(lng = -14.5, lat = 14.5, zoom = 7) %>%
      addProviderTiles(providers$CartoDB.Positron, group = "Standard") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$CartoDB.DarkMatter, group = "Sombre") %>%
      addLayersControl(baseGroups = c("Standard", "Satellite", "Sombre"),
                       options = layersControlOptions(collapsed = TRUE)) %>%
      addScaleBar(position = "bottomleft") %>%
      addMiniMap(toggleDisplay = TRUE, position = "bottomright") %>%
      addMeasure(position = "topleft", primaryLengthUnit = "kilometers",
                 secondaryLengthUnit = "miles", primaryAreaUnit = "hectares")
  })
  
  observe({
    df <- carto_data()
    proxy <- leafletProxy("carte_commercants") %>%
      clearMarkerClusters() %>% clearMarkers() %>% clearHeatmap()
    
    if (is.null(df) || nrow(df) == 0) return()
    
    type_col <- intersect(names(df), c("a11_nature_entreprise", "nature_ent", "type_commercant", "type", "categorie"))
    if (length(type_col) > 0) {
      df$marker_color <- sapply(df[[type_col[1]]], function(t) {
        matched <- type_palette[names(type_palette) %in% t]
        if (length(matched) > 0) matched[1] else "#95A5A6"
      })
    } else {
      df$marker_color <- COLORS$accent
    }
    
    name_col <- intersect(names(df), c("a06a_raison_sociale", "nom_commercant", "nom", "name"))
    enq_col <- get_filter_columns_from_data(df)$enqueteur
    date_col <- get_filter_columns_from_data(df)$date_soumission
    nom_aff <- if (length(name_col) > 0) as.character(df[[name_col[1]]]) else rep("Questionnaire", nrow(df))
    type_aff <- if (length(type_col) > 0) as.character(df[[type_col[1]]]) else rep("", nrow(df))
    enq_aff <- if (!is.null(enq_col) && enq_col %in% names(df)) as.character(df[[enq_col]]) else rep("", nrow(df))
    date_aff <- if (!is.null(date_col) && date_col %in% names(df)) as.character(df[[date_col]]) else rep("", nrow(df))
    badge_part <- ifelse(nzchar(trimws(type_aff)), sprintf("<span class='badge-status badge-progress'>%s</span>", gsub("<", "&lt;", type_aff)), "")
    popup_content <- sprintf(
      "<div style='font-family:Roboto;min-width:220px;'>
         <h6 style='color:#2C3E50;margin-bottom:6px;'><i class='fas fa-map-pin'></i> Zone enquêtée</h6>
         <p style='margin:4px 0;'><b>%s</b></p>
         %s
         <hr style='margin:6px 0;'/>
         <p style='margin:4px 0;font-size:12px;'><i class='fas fa-user'></i> %s</p>
         <p style='margin:4px 0;font-size:12px;'><i class='fas fa-calendar'></i> %s</p>
         <p style='margin:4px 0;font-size:12px;'><i class='fas fa-map-marker-alt'></i> <b>Lat:</b> %.4f | <b>Lon:</b> %.4f</p>
       </div>",
      gsub("<", "&lt;", gsub(">", "&gt;", nom_aff)),
      badge_part,
      gsub("<", "&lt;", enq_aff),
      gsub("<", "&lt;", date_aff),
      df$lat_val, df$lon_val
    )
    
    use_cluster <- if (!is.null(input$carto_cluster)) input$carto_cluster else TRUE
    use_heatmap <- if (!is.null(input$carto_heatmap)) input$carto_heatmap else FALSE
    
    if (use_heatmap) {
      proxy %>% addHeatmap(data = df, lng = ~lon_val, lat = ~lat_val, blur = 20, max = 0.6, radius = 15)
    } else if (use_cluster) {
      proxy %>% addCircleMarkers(data = df, lng = ~lon_val, lat = ~lat_val,
        radius = 7, color = ~marker_color, fillColor = ~marker_color, fillOpacity = 0.8,
        stroke = TRUE, weight = 2, opacity = 1, popup = popup_content,
        clusterOptions = markerClusterOptions(
          iconCreateFunction = htmlwidgets::JS(
            "function(cluster){var c=cluster.getChildCount();var s=c<10?'small':c<50?'medium':'large';var sz={small:35,medium:45,large:55};return new L.DivIcon({html:'<div style=\"background:linear-gradient(135deg,#18BC9C,#3498DB);color:white;border-radius:50%;width:'+sz[s]+'px;height:'+sz[s]+'px;display:flex;align-items:center;justify-content:center;font-weight:bold;font-size:14px;box-shadow:0 4px 12px rgba(0,0,0,0.3);\">'+c+'</div>',className:'custom-cluster',iconSize:new L.Point(sz[s],sz[s])});}"
          )))
    } else {
      proxy %>% addCircleMarkers(data = df, lng = ~lon_val, lat = ~lat_val,
        radius = 7, color = ~marker_color, fillColor = ~marker_color, fillOpacity = 0.8,
        stroke = TRUE, weight = 2, opacity = 1, popup = popup_content)
    }
  })
  
  # --- Données dans la zone visible (bounds de la carte) : rend la carto dynamique ---
  carto_data_in_bounds <- reactive({
    df <- carto_data()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    bounds <- input$carte_commercants_bounds
    if (is.null(bounds)) return(df)
    # Filtrer aux points dans le viewport (north, south, east, west)
    df %>%
      filter(
        lat_val >= bounds$south, lat_val <= bounds$north,
        lon_val >= bounds$west,  lon_val <= bounds$east
      )
  })

  output$carto_stats_panel <- renderUI({
    df <- carto_data()
    if (is.null(df) || nrow(df) == 0) return(tags$p(class = "text-muted", "Aucune donnée."))
    type_col <- intersect(names(df), c("a11_nature_entreprise", "nature_ent", "type_commercant", "type", "categorie"))
    tagList(
      tags$div(class = "mb-2", tags$strong(format_number(nrow(df))), " points affichés"),
      if (length(type_col) > 0) {
        type_counts <- table(df[[type_col[1]]])
        tagList(lapply(names(type_counts), function(t) {
          color <- ifelse(t %in% names(type_palette), type_palette[[t]], "#95A5A6")
          tags$div(class = "d-flex justify-content-between align-items-center mb-1",
            tags$span(tags$span(style = sprintf("display:inline-block;width:10px;height:10px;border-radius:50%%;background:%s;margin-right:6px;", color)), t),
            tags$span(class = "badge bg-secondary", type_counts[[t]]))
        }))
      }
    )
  })

  # --- Tableau dynamique : uniquement les commerçants dans la zone visible (mise à jour au pan/zoom) ---
  output$carto_table_zone <- renderDT({
    df <- carto_data_in_bounds()
    if (is.null(df) || nrow(df) == 0) {
      return(datatable(
        data.frame(Message = "Déplacez ou zoomez sur la carte pour voir les questionnaires dans la zone visible."),
        rownames = FALSE,
        options = list(dom = "t", language = list(emptyTable = "")),
        class = "display compact stripe"
      ))
    }
    cols <- get_filter_columns_from_data(df)
    cand <- c(
      cols$nom_commercant, cols$type_commercant, cols$region, cols$departement, cols$commune,
      cols$enqueteur, cols$date_soumission, "lat_val", "lon_val",
      "a06a_raison_sociale", "nom_commercant", "a11_nature_entreprise", "type_commercant",
      "region", "enqueteur", "a06b_tel", "telephone", "submission_date"
    )
    show_cols <- unique(intersect(names(df), cand))
    if (length(show_cols) == 0) show_cols <- names(df)[1:min(8, ncol(df))]
    datatable(df[, show_cols, drop = FALSE], rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "ftip",
        language = list(search = "Rechercher :", emptyTable = "Aucun point dans la zone visible.")),
      class = "display compact stripe")
  })
}
