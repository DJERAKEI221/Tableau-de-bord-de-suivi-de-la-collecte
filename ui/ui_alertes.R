# ============================================================
# UI : Onglet Alertes Intelligentes
# Règles configurables, détection anomalies
# ============================================================

ui_alertes <- function() {
  tagList(
    # --- Configuration des seuils ---
    fluidRow(
      class = "mb-4",
      column(12,
        div(class = "well-panel",
          div(class = "d-flex justify-content-between align-items-center mb-3",
            tags$h4(fa_icon("sliders-h"), " Seuils d'alerte configurables", 
                    style = "margin:0; border:none; padding:0;"),
            actionButton("alert_refresh", label = tags$span(fa_icon("sync-alt"), " Analyser"),
                         class = "btn btn-action btn-success-custom btn-sm")
          ),
          fluidRow(
            column(3,
              numericInput("alert_inactif_heures", 
                label = tags$span(fa_icon("user-clock"), " Inactivité (heures)"),
                value = 6, min = 1, max = 48, width = "100%")
            ),
            column(3,
              numericInput("alert_taux_erreur_seuil",
                label = tags$span(fa_icon("exclamation-triangle"), " Taux erreur max (%)"),
                value = 15, min = 1, max = 50, width = "100%")
            ),
            column(3,
              numericInput("alert_prix_sigma",
                label = tags$span(fa_icon("dollar-sign"), " Prix aberrant (sigma)"),
                value = 3, min = 2, max = 5, step = 0.5, width = "100%")
            ),
            column(3,
              numericInput("alert_objectif_jour",
                label = tags$span(fa_icon("bullseye"), " Objectif fiches/jour"),
                value = 10, min = 1, max = 50, width = "100%")
            )
          )
        )
      )
    ),
    
    # --- KPIs alertes ---
    fluidRow(
      class = "mb-4",
      column(3, uiOutput("alert_kpi_critical")),
      column(3, uiOutput("alert_kpi_warning")),
      column(3, uiOutput("alert_kpi_zones")),
      column(3, uiOutput("alert_kpi_doublons"))
    ),
    
    # --- Tableau des alertes ---
    fluidRow(
      class = "mb-4",
      column(12,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("bell"), " Alertes actives",
            tags$span(class = "ms-2", style = "font-size:0.75rem; color:#95A5A6;",
              "Mises à jour automatiquement")
          ),
          DTOutput("alert_table") |> withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    
    # --- Graphiques alertes ---
    fluidRow(
      class = "mb-4",
      column(6,
        div(class = "chart-container",
          div(class = "chart-title", fa_icon("chart-bar"), " Alertes par type"),
          echarts4rOutput("alert_chart_type", height = "300px")
        )
      ),
      column(6,
        div(class = "chart-container",
          div(class = "chart-title", fa_icon("user-times"), " Alertes par enquêteur"),
          echarts4rOutput("alert_chart_enqueteur", height = "300px")
        )
      )
    )
  )
}
