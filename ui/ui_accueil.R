# ============================================================
# UI : Page d'accueil
# Dashboard de bienvenue élégant
# ============================================================

ui_accueil <- function() {
  tagList(
    
    # --- Hero Section ---
    tags$div(class = "accueil-hero",
      tags$div(class = "hero-content",
        tags$div(class = "hero-logo",
          tags$img(src = "image/ansd.png", alt = "ANSD",
                   onerror = "this.src=''; this.style.display='none';"),
          tags$h1(
            HTML('TABLEAU DE BORD SUIVI <span class="hero-ise2">DE LA COLLECTE</span>'),
            class = "hero-title"
          ),
          tags$p(class = "hero-subtitle",
            HTML('<i class="fas fa-truck"></i> Enquête sur les Marges de Commerce et de Transport')
          )
        ),
        tags$div(class = "hero-badges",
          tags$span(class = "hero-badge badge-live",
            HTML('<i class="fas fa-circle"></i> Temps réel')
          ),
          tags$span(class = "hero-badge badge-secure",
            HTML('<i class="fas fa-shield-alt"></i> Sécurisé')
          ),
          tags$span(class = "hero-badge badge-api",
            HTML('<i class="fas fa-cloud"></i> KOBO Collect')
          )
        )
      )
    ),
    
    # --- Info utilisateur connecté ---
    tags$div(class = "accueil-user-welcome",
      uiOutput("accueil_welcome_card")
    ),
    
    # --- KPIs Globaux ---
    fluidRow(
      class = "accueil-kpis mb-4 px-3",
      column(3,
        tags$div(class = "accueil-stat-card stat-soumissions",
          tags$div(class = "stat-icon-wrap",
            tags$i(class = "fas fa-paper-plane")
          ),
          tags$div(class = "stat-body",
            uiOutput("accueil_kpi_soumissions"),
            tags$span(class = "stat-label", "Soumissions")
          )
        )
      ),
      column(3,
        tags$div(class = "accueil-stat-card stat-commercants",
          tags$div(class = "stat-icon-wrap",
            tags$i(class = "fas fa-store")
          ),
          tags$div(class = "stat-body",
            uiOutput("accueil_kpi_commercants"),
            tags$span(class = "stat-label", "Commerçants")
          )
        )
      ),
      column(3,
        tags$div(class = "accueil-stat-card stat-enqueteurs",
          tags$div(class = "stat-icon-wrap",
            tags$i(class = "fas fa-users")
          ),
          tags$div(class = "stat-body",
            uiOutput("accueil_kpi_enqueteurs"),
            tags$span(class = "stat-label", "Enquêteurs actifs")
          )
        )
      ),
      column(3,
        tags$div(class = "accueil-stat-card stat-qualite",
          tags$div(class = "stat-icon-wrap",
            tags$i(class = "fas fa-check-double")
          ),
          tags$div(class = "stat-body",
            uiOutput("accueil_kpi_qualite"),
            tags$span(class = "stat-label", "Taux de validité")
          )
        )
      )
    ),
    
    # --- Accès rapide aux modules ---
    tags$div(class = "accueil-section-title px-3",
      tags$h4(
        HTML('<i class="fas fa-th-large"></i> Accès rapide'),
        class = "section-heading"
      )
    ),
    
    fluidRow(
      class = "accueil-quicklinks px-3 mb-4",
      column(4,
        actionLink("goto_monitoring",
          tags$div(class = "quicklink-card ql-monitoring",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-chart-line")),
            tags$h5("Monitoring"),
            tags$p("Suivez en temps réel l'avancement de la collecte, les KPIs et la performance des équipes."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      ),
      column(4,
        actionLink("goto_cartographie",
          tags$div(class = "quicklink-card ql-carto",
            tags$div(class = "ql-icon", tags$i(class = "fas fa-map-marked-alt")),
            tags$h5("Cartographie"),
            tags$p("Visualisez la répartition géographique des commerçants et la couverture terrain."),
            tags$span(class = "ql-arrow", HTML('<i class="fas fa-arrow-right"></i>'))
          )
        )
      ),
      uiOutput("accueil_quicklinks_col3")
    ),
    uiOutput("accueil_quicklinks_row2"),
    
    # --- Téléchargement du manuel ---
    tags$div(class = "accueil-section-title px-3 mt-4",
      tags$h4(
        HTML('<i class="fas fa-book-open"></i> Documentation'),
        class = "section-heading"
      )
    ),
    fluidRow(
      class = "accueil-quicklinks px-3 mb-4",
      column(12,
        tags$div(class = "quicklink-card ql-manual",
          style = "display: flex; align-items: center; gap: 20px; padding: 20px 24px;",
          tags$div(class = "ql-icon", style = "flex-shrink: 0;",
            tags$i(class = "fas fa-book", style = "font-size: 2rem; color: #18BC9C;")
          ),
          tags$div(style = "flex: 1;",
            tags$h5(style = "margin-bottom: 6px;", "Manuel utilisateur"),
            tags$p(style = "margin: 0; color: #666; font-size: 0.95rem;",
              "Téléchargez le guide complet pour utiliser l'application : connexion, données, extraction, monitoring, cartographie, qualité et rôles.")
          ),
          tags$div(style = "flex-shrink: 0;",
            downloadButton("accueil_download_manual",
              label = HTML('<i class="fas fa-download"></i> Télécharger le manuel'),
              class = "btn btn-success"
            )
          )
        )
      )
    ),
    
    # --- Footer ---
    tags$div(class = "accueil-footer",
      tags$p(
        HTML('&copy; ANSD 2026 - Tableau de Bord Suivi de la Collecte')
      )
    )
  )
}
