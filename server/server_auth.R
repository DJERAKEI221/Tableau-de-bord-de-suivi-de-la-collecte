# ============================================================
# Serveur : Authentification
# Gère le login, la session utilisateur, les permissions
# ============================================================

server_auth <- function(input, output, session, rv) {
  
  # --- Clic sur le bouton de connexion ---
  observeEvent(input$auth_login_btn, {
    code <- input$auth_code
    
    result <- validate_user(code, rv$users_db)
    
    if (result$success) {
      # Stocker l'utilisateur connecté
      rv$user <- result$user
      rv$authenticated <- TRUE
      
      # Afficher le message de succès
      shinyjs::show("auth-success-msg")
      shinyjs::runjs(sprintf(
        "document.getElementById('auth-success-text').textContent = '%s';",
        gsub("'", "\\\\'", result$message)
      ))
      shinyjs::show("auth-user-panel")
      
      # Masquer l'erreur si elle était affichée
      shinyjs::runjs("document.getElementById('auth-error-msg').style.display = 'none';")
      
      # Attendre 1.5s puis masquer l'écran d'auth et afficher l'app
      shinyjs::delay(1500, {
        shinyjs::hide("auth-screen", anim = TRUE, animType = "fade", time = 0.5)
        shinyjs::show("main-app", anim = TRUE, animType = "fade", time = 0.5)
        
        # Appliquer les permissions de rôle (masquer/afficher les onglets)
        apply_role_permissions(session, rv$user$role)
        
        # Aller sur l'onglet Accueil par défaut
        updateNavbarPage(session, "main_nav", selected = "tab_accueil")
      })
      
    } else {
      # Afficher l'erreur
      shinyjs::runjs(sprintf(
        "document.getElementById('auth-error-msg').style.display = 'flex';
         document.getElementById('auth-error-text').textContent = '%s';",
        gsub("'", "\\\\'", result$message)
      ))
      
      # Secouer le formulaire (animation)
      shinyjs::runjs("
        var card = document.querySelector('.auth-card');
        card.classList.add('shake');
        setTimeout(function() { card.classList.remove('shake'); }, 600);
      ")
    }
  })
  
  # --- Permettre la connexion avec Entrée ---
  observeEvent(input$auth_code, {
    # Ce sera géré par le JS pour détecter la touche Entrée
  }, ignoreInit = TRUE)
  
  # --- Carte utilisateur après connexion ---
  output$auth_user_card <- renderUI({
    req(rv$user)
    u <- rv$user
    role_color <- get_role_color(u$role)
    role_label <- get_role_label(u$role)
    role_icon  <- get_role_icon(u$role)
    
    tags$div(class = "user-card-mini",
      tags$div(class = "d-flex align-items-center gap-3",
        tags$div(
          style = sprintf("width:45px;height:45px;border-radius:50%%;background:%s;display:flex;align-items:center;justify-content:center;", role_color),
          tags$i(class = paste("fas fa-", role_icon), style = "color:white;font-size:1.2rem;")
        ),
        tags$div(
          tags$strong(get_user_display_name(u), style = "font-size:1rem;"),
          tags$br(),
          tags$span(
            class = "badge",
            style = sprintf("background:%s;color:white;font-size:0.75rem;padding:3px 10px;border-radius:12px;", role_color),
            HTML(sprintf('<i class="fas fa-%s me-1"></i>%s', role_icon, role_label))
          ),
          if (!is.null(u$equipe) && !is.na(u$equipe)) {
            tags$span(class = "ms-2", style = "font-size:0.8rem;color:#7F8C8D;",
              HTML(sprintf('<i class="fas fa-users me-1"></i>%s', u$equipe))
            )
          }
        )
      )
    )
  })
  
  # --- Barre utilisateur dans le header de l'app ---
  output$user_info_bar <- renderUI({
    req(rv$user)
    u <- rv$user
    role_color <- get_role_color(u$role)
    role_label <- get_role_label(u$role)
    role_icon  <- get_role_icon(u$role)
    
    tags$div(class = "user-bar-elegant",
      tags$div(class = "user-bar-avatar",
        style = sprintf("background: linear-gradient(135deg, %s, %s);", role_color, 
                        ifelse(u$role == "administrateur", "#C0392B",
                        ifelse(u$role == "superviseur", "#E67E22", "#2980B9"))),
        tags$i(class = paste0("fas fa-", role_icon))
      ),
      tags$div(class = "user-bar-info",
        tags$span(class = "user-bar-name", get_user_display_name(u)),
        tags$span(class = "user-bar-role-badge",
          style = sprintf("background:%s;", role_color),
          HTML(sprintf('<i class="fas fa-%s"></i> %s', role_icon, role_label))
        )
      ),
      if (!is.null(u$equipe) && !is.na(u$equipe)) {
        tags$span(class = "user-bar-team",
          HTML(sprintf('<i class="fas fa-users"></i> %s', u$equipe))
        )
      },
      actionLink("auth_logout_btn",
        label = HTML('<i class="fas fa-sign-out-alt"></i> Déconnexion'),
        class = "user-bar-logout"
      )
    )
  })
  
  # --- Déconnexion ---
  observeEvent(input$auth_logout_btn, {
    rv$user <- NULL
    rv$authenticated <- FALSE
    
    # Réinitialiser le formulaire
    updateTextInput(session, "auth_code", value = "")
    shinyjs::hide("auth-success-msg")
    shinyjs::hide("auth-user-panel")
    shinyjs::runjs("document.getElementById('auth-error-msg').style.display = 'none';")
    
    # Masquer l'app et afficher l'auth
    shinyjs::hide("main-app", anim = TRUE, animType = "fade", time = 0.3)
    shinyjs::show("auth-screen", anim = TRUE, animType = "fade", time = 0.3)
  })
}

# --- Appliquer les permissions selon le rôle ---
apply_role_permissions <- function(session, role) {
  all_tabs <- c("tab_accueil", "tab_monitoring", "tab_cartographie", "tab_qualite", "tab_alertes", "tab_extraction", "tab_donnees", "tab_configuration")
  allowed  <- ROLE_PERMISSIONS[[role]]
  
  for (tab in all_tabs) {
    if (tab %in% allowed) {
      showTab("main_nav", target = tab, session = session)
    } else {
      hideTab("main_nav", target = tab, session = session)
    }
  }
}
