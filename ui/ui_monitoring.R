# ============================================================
# UI : Onglet Monitoring
# Vue d'ensemble des statistiques de collecte
# ============================================================

ui_monitoring <- function() {
  tagList(
    uiOutput("mon_perimetre_message"),
    # --- Barre de filtres (ligne 1) ---
    fluidRow(
      class = "mb-2",
      column(12,
        div(class = "well-panel",
          fluidRow(
            column(3,
              dateRangeInput("mon_date_range",
                label = tags$span(fa_icon("calendar-alt"), " Période"),
                start = Sys.Date() - 30, end = Sys.Date(),
                format = "dd/mm/yyyy", language = "fr",
                separator = " à ", width = "100%")
            ),
            column(2,
              selectInput("mon_region",
                label = tags$span(fa_icon("globe-africa"), " Région"),
                choices = c("Toutes" = "toutes"), width = "100%")
            ),
            column(2,
              selectInput("mon_departement",
                label = tags$span(fa_icon("map-pin"), " Département"),
                choices = c("Tous" = "tous"), width = "100%")
            ),
            column(2,
              selectInput("mon_commune",
                label = tags$span(fa_icon("building"), " Commune"),
                choices = c("Toutes" = "toutes"), width = "100%")
            ),
            column(1,
              div(style = "margin-top: 32px;",
                actionButton("mon_refresh", 
                  label = fa_icon("sync-alt"),
                  class = "btn btn-action btn-success-custom",
                  width = "100%")
              )
            )
          ),
          # Ligne 2 : Milieu + Enquêteur
          fluidRow(
            column(2,
              selectInput("mon_milieu",
                label = tags$span(fa_icon("home"), " Milieu"),
                choices = c("Tous" = "tous", "Urbain" = "urbain", "Rural" = "rural"),
                selected = "tous", width = "100%")
            ),
            column(3,
              selectInput("mon_filtre_enqueteur",
                label = tags$span(fa_icon("user"), " Enquêteur"),
                choices = c("Tous" = "tous"),
                selected = "tous", width = "100%")
            )
          )
        )
      )
    ),
    
    # --- Cartes KPI ---
    fluidRow(
      class = "mb-4",
      column(3, uiOutput("kpi_total_soumissions")),
      column(3, uiOutput("kpi_total_commercants")),
      column(3, uiOutput("kpi_total_commandes")),
      column(3, uiOutput("kpi_taux_completion"))
    ),
    
    # --- Ligne 2 : Graphiques principaux ---
    fluidRow(
      class = "mb-4",
      column(8,
        div(class = "chart-container pulse-live",
          div(class = "chart-title",
            fa_icon("chart-area"), " Évolution journalière des soumissions"
          ),
          echarts4rOutput("chart_evolution", height = "350px") |> 
            withSpinner(type = 8, color = COLORS$secondary)
        )
      ),
      column(4,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("chart-pie"), " Répartition par type de commerçant"
          ),
          echarts4rOutput("chart_type_commercant", height = "350px") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    
    # --- Ligne 3 : Graphiques secondaires ---
    fluidRow(
      class = "mb-4",
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("chart-bar"), " Soumissions par enquêteur"
          ),
          echarts4rOutput("chart_par_enqueteur", height = "320px") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      ),
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("clock"), " Progression horaire de la collecte"
          ),
          echarts4rOutput("chart_progression_horaire", height = "320px") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    
    # --- Ligne 4 : Leaderboard + Comparaison ---
    fluidRow(
      class = "mb-4",
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("trophy"), " Classement enquêteurs (Leaderboard)"
          ),
          uiOutput("mon_leaderboard") |> withSpinner(type = 8, color = COLORS$secondary)
        )
      ),
      column(6,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("exchange-alt"), " Comparaison temporelle"
          ),
          fluidRow(class = "mb-2",
            column(6, dateRangeInput("mon_compare_p1", "Période 1",
              start = Sys.Date() - 14, end = Sys.Date() - 7,
              format = "dd/mm/yyyy", language = "fr", separator = "à", width = "100%")),
            column(6, dateRangeInput("mon_compare_p2", "Période 2",
              start = Sys.Date() - 7, end = Sys.Date(),
              format = "dd/mm/yyyy", language = "fr", separator = "à", width = "100%"))
          ),
          uiOutput("mon_comparison_cards")
        )
      )
    ),
    
    # --- Ligne 5 : Tableau résumé dernières soumissions ---
    fluidRow(
      column(12,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("list-alt"), " Dernières soumissions reçues"
          ),
          DTOutput("table_dernieres_soumissions") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    )
  )
}
