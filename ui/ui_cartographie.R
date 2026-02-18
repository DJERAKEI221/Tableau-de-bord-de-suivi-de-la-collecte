# ============================================================
# UI : Onglet Cartographie
# Visualisation géographique des commerçants avec Leaflet
# ============================================================

ui_cartographie <- function() {
  tagList(
    uiOutput("carto_perimetre_message"),
    fluidRow(
      # --- Panneau de filtres (sidebar) ---
      column(3,
        div(class = "well-panel",
          tags$h4(fa_icon("sliders-h"), " Filtres cartographiques"),
          
          selectInput("carto_type",
            label = "Type de commerçant",
            choices = TYPES_COMMERCANTS,
            selected = "tous",
            width = "100%"
          ),
          
          hr(),
          
          radioGroupButtons(
            inputId = "carto_style",
            label = "Style de carte",
            choices = c(
              "Standard"  = "standard",
              "Satellite" = "satellite",
              "Sombre"    = "dark"
            ),
            justified = TRUE,
            size = "sm",
            status = "primary"
          ),
          
          hr(),
          
          switchInput(
            inputId = "carto_cluster",
            label = "Regroupement (Clusters)",
            value = TRUE,
            onLabel = "OUI",
            offLabel = "NON",
            onStatus = "success",
            offStatus = "danger",
            size = "small",
            width = "100%"
          ),
          
          switchInput(
            inputId = "carto_heatmap",
            label = "Carte de chaleur",
            value = FALSE,
            onLabel = "OUI",
            offLabel = "NON",
            onStatus = "warning",
            offStatus = "default",
            size = "small",
            width = "100%"
          ),
          
          hr(),
          
          # --- Slider temporel ---
          tags$h4(fa_icon("calendar-alt"), " Animation temporelle"),
          sliderInput("carto_date_slider",
            label = NULL,
            min = Sys.Date() - 45,
            max = Sys.Date(),
            value = Sys.Date(),
            step = 1,
            width = "100%",
            animate = animationOptions(interval = 800, loop = FALSE)
          ),
          tags$small(class = "text-muted",
            fa_icon("play-circle"), " Appuyez sur Play pour voir la progression"
          ),
          
          hr(),
          
          # --- Statistiques spatiales ---
          tags$h4(fa_icon("info-circle"), " Résumé spatial"),
          uiOutput("carto_stats_panel")
        )
      ),
      
      # --- Carte principale : points = questionnaires remplis (zones enquêtées) ---
      column(9,
        div(class = "chart-container", style = "padding: 0; overflow: hidden; border-radius: 12px;",
          div(class = "chart-title mb-2",
            fa_icon("map-marked-alt"), " Zones enquêtées — Coordonnées des questionnaires remplis"
          ),
          leafletOutput("carte_commercants", height = "600px") |>
            withSpinner(type = 8, color = COLORS$secondary)
        ),
        
        # --- Tableau dynamique : mis à jour selon la zone visible (pan/zoom) ---
        div(class = "chart-container mt-3",
          div(class = "chart-title",
            fa_icon("table"), " Commerçants dans la zone visible",
            tags$small(class = "text-muted ms-2", "(déplacez ou zoomez la carte pour mettre à jour)")
          ),
          DTOutput("carto_table_zone", height = "280px")
        )
      )
    )
  )
}
