# ============================================================
# UI : Écran d'authentification (plein écran)
# Login par code avec rôles granulaires
# ============================================================

ui_auth <- function() {
  tags$div(
    id = "auth-screen",
    class = "fullscreen-auth",
    
    tags$div(class = "auth-card-container",
      tags$div(class = "auth-card",
        
        # --- En-tête avec logo ---
        tags$div(class = "auth-card-header",
          tags$img(src = "image/ansd.png", alt = "Logo ANSD",
                   onerror = "this.style.display='none'"),
          tags$h2(
            HTML('TABLEAU DE BORD SUIVI<br><span style="color:#18BC9C;">DE LA COLLECTE</span>'), 
            style = "color: #2C3E50; font-weight: 900; margin: 8px 0 2px 0; font-size: 1.4rem; letter-spacing: 1.5px; line-height: 1.3; text-transform: uppercase;"),
          tags$div(class = "auth-motto",
            HTML('<div style="display:inline-flex; align-items:center; background:linear-gradient(90deg,#e3f0ff 0%,#f5faff 100%); padding:6px 16px; border-radius:14px; box-shadow:0 2px 8px rgba(44,62,80,0.07); font-size:0.95rem; font-weight:600; color:#2C3E50; margin-bottom:4px; gap:7px;">
                    <i class="fas fa-chart-line" style="color:#18BC9C; font-size:1.1em;"></i>
                    Enquête sur les Marges de Commerce et de Transport
                  </div>')
          ),
          tags$div(class = "auth-alert-info",
            HTML('<div style="background: linear-gradient(135deg, #2C3E50 0%, #3498DB 100%); padding: 10px 16px; border-radius: 14px; box-shadow: 0 4px 14px rgba(44,62,80,0.12); margin: 8px 0; color: white; display: flex; align-items: center; gap: 10px;">
                    <i class="fas fa-shield-alt" style="font-size:1.6rem; color:#18BC9C;"></i>
                    <span style="font-size:0.95rem; font-weight:600; letter-spacing:0.3px;">Plateforme sécurisée de suivi de collecte</span>
                  </div>')
          )
        ),
        
        # --- Formulaire de connexion ---
        tags$div(class = "auth-card-body",
          
          # Champ identifiant
          tags$div(class = "form-group",
            tags$label(
              HTML('<i class="fas fa-user-lock" style="color:#18BC9C; margin-right:6px;"></i>Code d\'accès'),
              class = "form-label"
            ),
            passwordInput("auth_code", NULL,
              placeholder = "Entrez votre code personnel",
              width = "100%"
            )
          ),
          
          # Message d'erreur (caché par défaut)
          tags$div(
            id = "auth-error-msg",
            class = "auth-error-message",
            style = "display: none;",
            tags$i(class = "fas fa-exclamation-circle"),
            tags$span(id = "auth-error-text", "")
          ),
          
          # Bouton connexion
          tags$div(class = "d-grid mt-3",
            actionButton("auth_login_btn", 
              label = HTML('<i class="fas fa-sign-in-alt me-2"></i>Accéder au système'),
              class = "btn-access",
              width = "100%"
            )
          ),
          
          # Message de succès (caché par défaut)
          shinyjs::hidden(
            tags$div(id = "auth-success-msg", class = "auth-success-message mt-3",
              tags$i(class = "fas fa-check-circle me-2"),
              tags$span(id = "auth-success-text", "Authentification réussie !")
            )
          ),
          
          # Panneau info utilisateur après connexion (caché)
          shinyjs::hidden(
            tags$div(id = "auth-user-panel", class = "auth-user-info mt-3",
              uiOutput("auth_user_card")
            )
          )
        ),
        
        
      )
    )
  )
}
