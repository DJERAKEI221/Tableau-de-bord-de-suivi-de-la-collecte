# ============================================================
# UI : Onglet Données
# Aperçu ou totalité des données chargées (KOBO / démo)
# Vérification des soumissions par enquêteur
# ============================================================

ui_donnees <- function() {
  tagList(
    fluidRow(
      column(12,
        div(class = "well-panel mb-3",
          tags$p(
            fa_icon("database"),
            " Visualisez l'aperçu ou la totalité des données. ",
            "Pour vérifier les soumissions par enquêteur : choisissez un enquêteur dans la liste ci-dessous ou consultez le résumé."
          )
        )
      )
    ),
    # --- Filtre et résumé par enquêteur ---
    fluidRow(
      column(4,
        div(class = "well-panel",
          tags$h6(fa_icon("user-check"), " Vérifier par enquêteur"),
          uiOutput("donnees_colonne_enqueteur"),
          hr(),
          selectInput("donnees_filtre_enqueteur",
            label = "Enquêteur",
            choices = c("Tous" = "tous"),
            width = "100%"
          ),
          tags$small(class = "text-muted", "Filtrer le tableau pour n'afficher que les soumissions de l'enquêteur sélectionné.")
        )
      ),
      column(8,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("chart-bar"), " Soumissions par enquêteur"
          ),
          uiOutput("donnees_resume_enqueteurs") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    fluidRow(
      column(12,
        div(class = "chart-container",
          div(class = "chart-title", style = "display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 10px;",
            tags$span(
              fa_icon("table"), " Données chargées",
              tags$span(class = "badge bg-secondary ms-2", style = "font-size: 0.75rem;", textOutput("donnees_n_lignes", inline = TRUE))
            ),
            tags$span(style = "display: inline-flex; flex-wrap: wrap; align-items: center; gap: 6px;",
              actionButton("donnees_modifier_btn",
                label = tags$span(fa_icon("edit"), " Modifier"),
                class = "btn btn-primary btn-sm"
              ),
              actionButton("donnees_rejeter_btn",
                label = tags$span(fa_icon("times-circle"), " Rejeter"),
                class = "btn btn-danger btn-sm"
              ),
              actionButton("donnees_gerer_rejetes_btn",
                label = tags$span(fa_icon("list"), " Gérer rejetés"),
                class = "btn btn-outline-secondary btn-sm"
              ),
              tags$span(class = "badge bg-warning text-dark", textOutput("donnees_n_rejetes", inline = TRUE), " rejeté(s)")
            )
          ),
          DTOutput("donnees_table") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    )
  )
}
