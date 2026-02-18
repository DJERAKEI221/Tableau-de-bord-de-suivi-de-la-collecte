# ============================================================
# UI : Onglet Contrôle Qualité
# Tableau de données avec filtres pour repérer les erreurs
# ============================================================

ui_qualite <- function() {
  tagList(
    # --- KPIs Qualité ---
    fluidRow(
      class = "mb-4",
      column(3, uiOutput("qc_kpi_total")),
      column(3, uiOutput("qc_kpi_erreurs")),
      column(3, uiOutput("qc_kpi_doublons")),
      column(3, uiOutput("qc_kpi_taux_erreur"))
    ),
    
    # --- Panneau de filtres ---
    fluidRow(
      class = "mb-3",
      column(12,
        div(class = "well-panel",
          fluidRow(
            column(2,
              selectInput("qc_filtre_type",
                label = tags$span(fa_icon("filter"), " Type"),
                choices = TYPES_COMMERCANTS,
                selected = "tous",
                width = "100%"
              )
            ),
            column(2,
              selectInput("qc_filtre_statut",
                label = tags$span(fa_icon("flag"), " Statut"),
                choices = c(
                  "Tous"       = "tous",
                  "Valide"     = "valide",
                  "Erreur"     = "erreur",
                  "Attention"  = "attention",
                  "Doublon"    = "doublon"
                ),
                selected = "tous",
                width = "100%"
              )
            ),
            column(3,
              selectInput("qc_filtre_enqueteur",
                label = tags$span(fa_icon("user"), " Enquêteur"),
                choices = c("Tous" = "tous"),
                width = "100%"
              )
            ),
            column(3,
              selectInput("qc_filtre_erreur_type",
                label = tags$span(fa_icon("exclamation-triangle"), " Type d'erreur"),
                choices = c(
                  "Toutes"                     = "toutes",
                  "GPS manquant"               = "gps_manquant",
                  "Prix aberrant"              = "prix_aberrant",
                  "Quantité aberrante"         = "quantite_aberrante",
                  "Champ vide obligatoire"     = "champ_vide",
                  "Durée enquête anormale"     = "duree_anormale",
                  "Doublon potentiel"          = "doublon"
                ),
                selected = "toutes",
                width = "100%"
              )
            ),
            column(2,
              div(style = "margin-top: 32px;",
                actionButton("qc_appliquer_filtres",
                  label = tags$span(fa_icon("search"), " Filtrer"),
                  class = "btn btn-action btn-primary-custom",
                  width = "100%"
                )
              )
            )
          )
        )
      )
    ),
    
    # --- Graphique résumé des erreurs ---
    fluidRow(
      class = "mb-4",
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("chart-bar"), " Erreurs par type"
          ),
          echarts4rOutput("chart_erreurs_type", height = "280px")
        )
      ),
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("user-times"), " Erreurs par enquêteur"
          ),
          echarts4rOutput("chart_erreurs_enqueteur", height = "280px")
        )
      )
    ),
    
    # --- Tableau de données détaillé ---
    fluidRow(
      column(12,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("clipboard-check"), " Détail des fiches - Contrôle Qualité"
          ),
          div(class = "mb-2",
            downloadButton("qc_download_rapport", 
              label = tags$span(fa_icon("file-excel"), " Exporter le rapport QC"),
              class = "btn btn-action btn-success-custom btn-sm"
            )
          ),
          DTOutput("table_controle_qualite") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    
    # --- Paradata / Audit Trail ---
    fluidRow(
      class = "mt-4",
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("stopwatch"), " Paradata - Durée des enquêtes"
          ),
          echarts4rOutput("qc_paradata_duree", height = "300px")
        )
      ),
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("user-clock"), " Paradata - Performance par enquêteur"
          ),
          echarts4rOutput("qc_paradata_perf", height = "300px")
        )
      )
    ),
    
    fluidRow(
      class = "mt-3",
      column(12,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("flag"), " Enquêtes suspectes (< 5 min ou > 2h)"
          ),
          DTOutput("qc_paradata_suspects") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    )
  )
}
