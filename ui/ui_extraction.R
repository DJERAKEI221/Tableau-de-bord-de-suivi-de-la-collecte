# ============================================================
# UI : Onglet Extraction
# Interface pour exporter les données propres en Excel
# ============================================================

ui_extraction <- function() {
  tagList(
    fluidRow(
      # --- Options d'extraction ---
      column(4,
        div(class = "well-panel",
          tags$h4(fa_icon("cogs"), " Options d'extraction"),
          
          selectInput("ext_type_commercant",
            label = "Type de commerçant",
            choices = TYPES_COMMERCANTS,
            selected = "tous",
            width = "100%"
          ),
          
          checkboxInput("ext_toutes_dates",
            label = tags$span(fa_icon("calendar-check"), " Toutes les dates (ignorer la période)"),
            value = TRUE,
            width = "100%"
          ),
          dateRangeInput("ext_date_range",
            label = "Période d'extraction",
            start  = Sys.Date() - 365,
            end    = Sys.Date(),
            format = "dd/mm/yyyy",
            language = "fr",
            separator = " à ",
            width = "100%"
          ),
          
          hr(),
          
          tags$p(class = "text-muted small",
            fa_icon("database"),
            " L'export inclut toutes les variables de la base (toutes les colonnes)."
          ),
          hr(),
          
          radioGroupButtons(
            inputId = "ext_format",
            label = "Format de sortie",
            choices = c(
              "Excel (.xlsx)" = "xlsx",
              "CSV (.csv)"    = "csv"
            ),
            justified = TRUE,
            status = "primary",
            size = "sm"
          ),
          
          switchInput(
            inputId = "ext_nettoyer",
            label = "Nettoyer les données",
            value = TRUE,
            onLabel = "OUI",
            offLabel = "NON",
            onStatus = "success",
            offStatus = "danger",
            size = "small",
            width = "100%"
          ),
          
          tags$small(class = "text-muted",
            fa_icon("info-circle"),
            " Le nettoyage supprime les doublons et corrige les formats."
          )
        )
      ),
      
      # --- Zone de prévisualisation et téléchargement ---
      column(8,
        # Résumé de l'extraction
        fluidRow(
          class = "mb-3",
          column(4, uiOutput("ext_kpi_lignes")),
          column(4, uiOutput("ext_kpi_colonnes")),
          column(4, uiOutput("ext_kpi_taille"))
        ),
        
        # Zone de téléchargement
        div(class = "extraction-zone mb-4",
          tags$i(class = "fas fa-cloud-download-alt"),
          tags$h4("Télécharger les données"),
          tags$p(class = "text-muted",
            "Deux options : export des données chargées dans l'app, ou export direct depuis KOBO (toutes les colonnes du formulaire)."
          ),
          fluidRow(
            column(12,
              downloadButton("ext_download_kobo_btn",
                label = tags$span(fa_icon("cloud-download-alt"), " Export direct KOBO (toutes les colonnes)"),
                class = "btn btn-success mb-2", style = "width:100%;")
            )
          ),
          tags$small(class = "text-muted d-block mb-2",
            "Télécharge le fichier XLSX tel que généré par KOBO Toolbox (toutes les variables du formulaire)."
          ),
          fluidRow(
            column(6,
              downloadButton("ext_download_btn",
                label = tags$span(fa_icon("download"), " Export des données de l'app"),
                class = "btn btn-action btn-export", style = "width:100%;")
            ),
            column(6,
              downloadButton("ext_download_rapport",
                label = tags$span(fa_icon("file-pdf"), " Rapport"),
                class = "btn btn-action btn-primary-custom", style = "width:100%; font-size:1rem; padding:0.6rem;")
            )
          )
        ),
        
        # Prévisualisation
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("eye"), " Prévisualisation des données"
          ),
          DTOutput("ext_preview_table") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    )
  )
}
