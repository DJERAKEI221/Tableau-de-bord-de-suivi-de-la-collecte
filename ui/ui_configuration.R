# ============================================================
# UI : Onglet Configuration
# Formulaire de configuration des accès API KOBO Toolbox (KOBO Collect)
# ============================================================

ui_configuration <- function() {
  tagList(
    fluidRow(
      column(3),
      column(6,
        div(class = "config-section",
          # --- En-tête ---
          div(class = "config-header",
            tags$i(class = "fas fa-server"),
            tags$h3("Configuration KOBO Toolbox"),
            tags$p("Renseignez les paramètres de connexion à KOBO Toolbox pour le suivi des données 
                    collectées via KOBO Collect (mobile ou web).")
          ),
          
          # --- Statut de connexion ---
          div(class = "text-center mb-4",
            uiOutput("config_connection_status")
          ),
          
          hr(),
          
          # --- Formulaire ---
          textInput("config_url",
            label = tags$span(fa_icon("globe"), " URL du serveur KOBO Toolbox"),
            value = "",
            placeholder = "https://kf.kobotoolbox.org",
            width = "100%"
          ),
          
          passwordInput("config_token",
            label = tags$span(fa_icon("key"), " Clé API (Token)"),
            value = "",
            placeholder = "Votre token API (Paramètres compte > Sécurité)",
            width = "100%"
          ),
          
          hr(),
          
          # --- Sélection du projet / formulaire ---
          tags$h5(
            fa_icon("file-alt"), " Projet / formulaire",
            style = "color: #2C3E50; font-weight: 700;"
          ),
          
          fluidRow(
            column(8,
              selectInput("config_questionnaire",
                label = "Projet (asset)",
                choices = c("Charger la liste..." = ""),
                width = "100%"
              )
            ),
            column(4,
              div(style = "margin-top: 32px;",
                actionButton("config_load_quest_btn",
                  label = tags$span(fa_icon("list"), " Charger"),
                  class = "btn btn-action btn-primary-custom btn-sm",
                  width = "100%"
                )
              )
            )
          ),
          
          hr(),
          
          # --- Boutons d'action ---
          fluidRow(
            column(6,
              actionButton("config_test_btn",
                label = tags$span(fa_icon("plug"), " Tester la connexion"),
                class = "btn btn-action btn-primary-custom",
                width = "100%"
              )
            ),
            column(6,
              actionButton("config_save_btn",
                label = tags$span(fa_icon("save"), " Sauvegarder & Charger"),
                class = "btn btn-connect",
                width = "100%"
              )
            )
          ),
          
          hr(),
          
          # --- Zone d'information ---
          div(class = "glass-panel mt-3",
            tags$h6(
              fa_icon("info-circle"), " Informations"
            ),
            tags$ul(
              style = "font-size: 0.85rem; color: #7F8C8D;",
              tags$li("Serveurs courants : ", tags$code("kf.kobotoolbox.org"), " (global), ", tags$code("eu.kobotoolbox.org"), " (UE)."),
              tags$li("Votre ", tags$b("clé API"), " se trouve dans Paramètres du compte > Sécurité > Afficher."),
              tags$li("L'", tags$b("UID du projet"), " est dans l'URL du projet : ", tags$code("#/forms/[uid]/summary"), "."),
              tags$li("Cliquez sur ", tags$b("Charger"), " pour récupérer la liste de vos projets (assets)."),
              tags$li("La configuration peut être sauvegardée dans ", tags$code("config.yml"), " pour une connexion automatique au démarrage."),
              tags$li("Enquêteur : variable du questionnaire ", tags$code("IG8"), " (prioritaire), ", tags$code("code_enqueteur"), ", ", tags$code("id_enqueteur"), ", sinon KOBO ", tags$code("_submitted_by"), " → ", tags$code("enqueteur"), "."),
              tags$li("Temps de soumission : ", tags$code("_submission_time"), " (KOBO) ou ", tags$code("id3_date"), " → ", tags$code("submission_date"), " / ", tags$code("submission_time"), "."),
              tags$li("Identification entreprise : ", tags$code("a06a_raison_sociale"), ", ", tags$code("region"), ", ", tags$code("departement"), ", ", tags$code("a03_commune"), ", ", tags$code("a04_milieu"), ".")
            )
          )
        )
      ),
      column(3)
    ),
    
    # --- Aperçu des données chargées (visible une fois connecté) ---
    fluidRow(
      class = "mt-4",
      column(12,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("table"), " Aperçu des données chargées",
            tags$small(class = "text-muted ms-2", "(après « Sauvegarder & Charger », voir l'onglet Données pour la totalité)")
          ),
          DTOutput("config_data_preview") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      )
    ),
    # --- Section avancée : Logs de connexion ---
    fluidRow(
      class = "mt-4",
      column(2),
      column(8,
        div(class = "chart-container",
          div(class = "chart-title",
            fa_icon("terminal"), " Journal de connexion"
          ),
          verbatimTextOutput("config_log_output") |>
            withSpinner(type = 8, color = COLORS$secondary)
        )
      ),
      column(2)
    )
  )
}
