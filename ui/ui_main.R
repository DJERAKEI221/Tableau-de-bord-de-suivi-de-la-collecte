# ============================================================
# UI Principal : Authentification + navbarPage avec bslib
# Tableau de Bord Suivi de la Collecte
# ============================================================

# Charger les UI des onglets
source("ui/ui_auth.R", local = TRUE)
source("ui/ui_accueil.R", local = TRUE)
source("ui/ui_monitoring.R", local = TRUE)
source("ui/ui_cartographie.R", local = TRUE)
source("ui/ui_qualite.R", local = TRUE)
source("ui/ui_extraction.R", local = TRUE)
source("ui/ui_donnees.R", local = TRUE)
source("ui/ui_alertes.R", local = TRUE)
source("ui/ui_configuration.R", local = TRUE)

ui <- tagList(
  # --- Head : CSS, JS, Font Awesome ---
  tags$head(
    tags$link(rel = "stylesheet", href = "style.css"),
    tags$link(rel = "stylesheet",
      href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.1/css/all.min.css"
    ),
    tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("Tableau de Bord Suivi de la Collecte"),
    
    # JS : Connexion Entrée + Dark Mode toggle
    tags$script(HTML("
      $(document).on('keypress', '#auth_code', function(e) {
        if (e.which === 13) { $('#auth_login_btn').click(); }
      });
      
      // Dark Mode toggle
      Shiny.addCustomMessageHandler('toggleDarkMode', function(enabled) {
        if (enabled) {
          document.body.classList.add('dark-mode');
        } else {
          document.body.classList.remove('dark-mode');
        }
      });
    "))
  ),
  
  useShinyjs(),
  loading_overlay_ui("loading-overlay"),
  
  # === AUTHENTIFICATION ===
  ui_auth(),
  
  # === APPLICATION PRINCIPALE ===
  shinyjs::hidden(
    tags$div(
      id = "main-app",
      
      navbarPage(
        id = "main_nav",
        
        title = tags$span(
          class = "navbar-brand-custom",
          tags$img(src = "image/ansd.png", height = "36px",
                   onerror = "this.style.display='none'")
        ),
        
        theme = app_theme,
        windowTitle = "Tableau de Bord Suivi de la Collecte",
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-home"), " Accueil"),
                 value = "tab_accueil", ui_accueil()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-chart-line"), " Monitoring"),
                 value = "tab_monitoring", ui_monitoring()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-map-marked-alt"), " Cartographie"),
                 value = "tab_cartographie", ui_cartographie()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-clipboard-check"), " Contrôle Qualité"),
                 value = "tab_qualite", ui_qualite()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-bell"), " Alertes"),
                 value = "tab_alertes", ui_alertes()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-download"), " Extraction"),
                 value = "tab_extraction", ui_extraction()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-table"), " Données"),
                 value = "tab_donnees", ui_donnees()),
        
        tabPanel(title = tags$span(tags$i(class = "fas fa-cog"), " Configuration"),
                 value = "tab_configuration", ui_configuration()),
        
        # --- Header ---
        header = tags$div(class = "app-header-bar",
          tags$div(class = "header-user-center",
            uiOutput("user_info_bar")
          ),
          tags$div(class = "header-meta-right",
            # Dark Mode toggle
            tags$div(class = "dark-mode-toggle",
              materialSwitch("dark_mode_switch", 
                label = NULL, value = FALSE, status = "default",
                right = TRUE, inline = TRUE),
              tags$i(class = "fas fa-moon", style = "color:#F39C12; font-size:0.85rem; margin-left:-4px;")
            ),
            tags$span(class = "header-sep", "|"),
            tags$span(fa_icon("clock"), " "),
            textOutput("last_refresh_time", inline = TRUE),
            tags$span(class = "header-sep", "|"),
            tags$span(fa_icon("code-branch"), paste0(" v", APP_VERSION))
          )
        )
      )
    )
  )
)
