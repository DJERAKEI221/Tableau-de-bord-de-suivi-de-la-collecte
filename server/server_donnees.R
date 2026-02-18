# ============================================================
# Serveur : Onglet Données
# Affichage de l'aperçu ou de la totalité des données (flat_data)
# Vérification des soumissions par enquêteur
# ============================================================

server_donnees <- function(input, output, session, rv) {

  # Ligne en cours d'édition (pour le modal)
  row_edit <- reactiveVal(NULL)

  # Données de base (filtrées par rôle, sans rejetés, avec modifications appliquées)
  donnees_base <- reactive({
    req(rv$user)
    flat <- get_display_flat_data(rv)
    if (!is.null(flat) && nrow(flat) > 0) {
      df <- filter_data_by_role(flat, rv$user, rv$users_db)
      ensure_unique_names(df)
    } else {
      NULL
    }
  })

  # Colonne enquêteur détectée dans la base connectée (nom_enqueteuR, IG8, etc.)
  enq_col <- reactive({
    get_filter_columns_from_data(donnees_base())$enqueteur
  })

  # Mise à jour de la liste des enquêteurs
  observe({
    df <- donnees_base()
    col_enq <- enq_col()
    if (is.null(df) || is.null(col_enq)) {
      updateSelectInput(session, "donnees_filtre_enqueteur", choices = c("Tous" = "tous"))
      return(invisible(NULL))
    }
    enqs <- sort(unique(na.omit(as.character(df[[col_enq]]))))
    if (length(enqs) == 0) enqs <- character(0)
    choices <- c("Tous" = "tous", setNames(enqs, enqs))
    updateSelectInput(session, "donnees_filtre_enqueteur", choices = choices)
  })

  # Affichage : quelle colonne est utilisée pour l'enquêteur (détection)
  output$donnees_colonne_enqueteur <- renderUI({
    col_enq <- enq_col()
    if (is.null(col_enq)) {
      return(        tags$p(
        class = "text-warning small mb-0",
        fa_icon("exclamation-triangle"),
        " Aucune colonne enquêteur détectée. L'app cherche : ",
        tags$code("IG8"), ", ", tags$code("code_enqueteur"), ", ", tags$code("id_enqueteur"), ", ",
        tags$code("enqueteur"), ", ", tags$code("agent"), ", ", tags$code("_submitted_by"), " (KOBO)."
      ))
    }
    tags$p(
      class = "text-success small mb-0",
      fa_icon("check-circle"),
      " Enquêteur détecté via la colonne : ", tags$b(tags$code(col_enq))
    )
  })

  # Résumé : nombre de soumissions par enquêteur
  output$donnees_resume_enqueteurs <- renderUI({
    df <- donnees_base()
    col_enq <- enq_col()
    if (is.null(df) || nrow(df) == 0) {
      return(tags$p(class = "text-muted", "Aucune donnée chargée."))
    }
    if (is.null(col_enq)) {
      return(tags$p(class = "text-muted", "Aucune colonne enquêteur détectée dans les données (nom_enqueteur, IG8, code_enqueteur, etc.)."))
    }
    resume <- tryCatch({
      df %>%
        count(enqueteur = .data[[col_enq]], name = "n", .drop = FALSE) %>%
        filter(!is.na(enqueteur) & nzchar(trimws(as.character(enqueteur)))) %>%
        arrange(desc(n))
    }, error = function(e) data.frame(enqueteur = character(), n = integer()))
    if (is.null(resume) || nrow(resume) == 0) {
      return(tags$p(class = "text-muted", "Aucune valeur d'enquêteur renseignée dans les données."))
    }
    items <- lapply(seq_len(nrow(resume)), function(i) {
      tags$div(
        class = "d-inline-block me-3 mb-2",
        style = "min-width: 120px;",
        tags$span(class = "badge bg-primary", style = "font-size: 0.85rem; padding: 6px 10px;",
          resume$enqueteur[i], " : ", tags$b(resume$n[i]), " soumission(s)")
      )
    })
    tagList(items)
  })

  # Données affichées (filtrées par enquêteur si sélectionné)
  donnees_df <- reactive({
    df <- donnees_base()
    if (is.null(df)) return(NULL)
    col_enq <- enq_col()
    sel <- input$donnees_filtre_enqueteur
    if (!is.null(col_enq) && !is.null(sel) && nchar(sel) > 0 && sel != "tous") {
      df <- df[!is.na(df[[col_enq]]) & as.character(df[[col_enq]]) == sel, , drop = FALSE]
    }
    df
  })

  output$donnees_n_lignes <- renderText({
    df <- donnees_df()
    if (is.null(df)) return("0 ligne")
    n <- nrow(df)
    paste0(n, " ligne", if (n > 1) "s" else "")
  })

  output$donnees_n_rejetes <- renderText({
    n <- length(rv$rejected_ids)
    if (n == 0) return("0")
    as.character(n)
  })

  # Ouvrir le modal pour modifier le questionnaire sélectionné
  observeEvent(input$donnees_modifier_btn, {
    df <- donnees_df()
    sel <- input$donnees_table_rows_selected
    if (is.null(df) || nrow(df) == 0 || is.null(sel) || length(sel) != 1) {
      showNotification("Sélectionnez exactement une ligne pour la modifier.", type = "warning")
      return()
    }
    id_col <- get_id_column(df)
    if (is.null(id_col)) {
      showNotification("Impossible d'identifier la colonne ID.", type = "error")
      return()
    }
    row_id <- as.character(df[[id_col]][sel])
    flat <- get_display_flat_data(rv)
    if (is.null(flat)) return()
    idx_flat <- which(as.character(flat[[id_col]]) == row_id)
    if (length(idx_flat) != 1) return()
    full_row <- flat[idx_flat, , drop = FALSE]
    row_edit(full_row)
    showModal(modalDialog(
      title = tags$span(fa_icon("edit"), " Modifier le questionnaire"),
      size = "l",
      footer = tagList(
        modalButton("Annuler"),
        actionButton("donnees_edit_save_btn", tags$span(fa_icon("save"), " Enregistrer"), class = "btn btn-primary")
      ),
      uiOutput("donnees_edit_form")
    ))
  })

  output$donnees_edit_form <- renderUI({
    row <- row_edit()
    req(row)
    cols <- get_editable_column_names(row)
    if (length(cols) == 0) return(tags$p(class = "text-muted", "Aucune colonne éditable pour cette ligne."))
    id_col <- get_id_column(row)
    id_val <- if (!is.null(id_col)) as.character(row[[id_col]][1]) else ""
    tagList(
      tags$p(tags$strong("ID : "), tags$code(id_val)),
      if (length(cols) <= 5) tags$div(class = "alert alert-info py-2 small", role = "alert",
        fa_icon("info-circle"), " Les données chargées ne contiennent que ", length(cols), " variable(s). Pour modifier toutes les questions du formulaire, chargez les données via l'export KOBO complet (Configuration : URL + token, puis « Sauvegarder & Charger »)."
      ) else tags$p(class = "text-muted small", "Modifiez les champs souhaités ci-dessous."),
      tags$hr(),
      tags$div(style = "max-height: 65vh; overflow-y: auto;",
        lapply(cols, function(c) {
          val <- row[[c]][1]
          if (is.null(val) || is.na(val)) val <- ""
          tags$div(
            class = "form-group mb-2",
            tags$label(class = "control-label", `for` = paste0("donnees_edit_", c), c),
            textInput(paste0("donnees_edit_", c), NULL, value = as.character(val), width = "100%")
          )
        })
      )
    )
  })

  observeEvent(input$donnees_edit_save_btn, {
    row <- row_edit()
    req(row)
    cols <- get_editable_column_names(row)
    id_col <- get_id_column(row)
    req(id_col)
    row_id <- as.character(row[[id_col]][1])
    new_row <- row
    new_row$id <- row_id
    for (c in cols) {
      if (!is.null(input[[paste0("donnees_edit_", c)]])) {
        new_row[[c]] <- input[[paste0("donnees_edit_", c)]]
      }
    }
    edits <- rv$edits
    if (is.null(edits) || nrow(edits) == 0) {
      rv$edits <- new_row
    } else {
      idx <- which(edits$id == row_id)
      if (length(idx) > 0) {
        for (cn in intersect(names(edits), names(new_row))) {
          rv$edits[idx, cn] <- new_row[[cn]][1]
        }
      } else {
        common <- names(edits)
        for (cn in setdiff(common, names(new_row))) new_row[[cn]] <- NA_character_
        rv$edits <- rbind(rv$edits, new_row[, common, drop = FALSE])
      }
    }
    save_edits(rv$edits)
    row_edit(NULL)
    removeModal()
    showNotification("Modifications enregistrées. Elles s'appliquent à l'affichage et aux exports.", type = "message", duration = 4)
  })

  # Rejeter les lignes sélectionnées dans le tableau
  observeEvent(input$donnees_rejeter_btn, {
    df <- donnees_df()
    sel <- input$donnees_table_rows_selected
    if (is.null(df) || nrow(df) == 0 || is.null(sel) || length(sel) == 0) {
      showNotification("Sélectionnez au moins une ligne dans le tableau.", type = "warning")
      return()
    }
    id_col <- get_id_column(df)
    if (is.null(id_col)) {
      showNotification("Impossible d'identifier la colonne ID.", type = "error")
      return()
    }
    ids_to_reject <- unique(as.character(df[[id_col]][sel]))
    rv$rejected_ids <- unique(c(rv$rejected_ids, ids_to_reject))
    save_rejected_ids(rv$rejected_ids)
    showNotification(paste0(length(ids_to_reject), " questionnaire(s) rejeté(s). Ils sont exclus des statistiques et exports."), type = "message", duration = 5)
  })

  # Modal : gérer les questionnaires rejetés (liste + restaurer)
  observeEvent(input$donnees_gerer_rejetes_btn, {
    rej <- rv$rejected_ids
    if (length(rej) == 0) {
      showNotification("Aucun questionnaire rejeté.", type = "message")
      return()
    }
    ui_list <- lapply(seq_along(rej), function(i) {
      id <- rej[i]
      tags$div(
        class = "d-flex justify-content-between align-items-center border-bottom py-2",
        tags$code(id),
        actionButton(
          inputId = paste0("donnees_restore_", i),
          label = "Restaurer",
          class = "btn btn-sm btn-success"
        )
      )
    })
    showModal(modalDialog(
      title = tags$span(fa_icon("list"), " Questionnaires rejetés"),
      tagList(
        tags$p("Les questionnaires rejetés sont exclus des statistiques et exports. Cliquez sur « Restaurer » pour les réintégrer."),
        tags$div(class = "mb-3", ui_list),
        actionButton("donnees_restore_all_btn", "Tout restaurer", class = "btn btn-outline-primary")
      ),
      size = "m",
      footer = modalButton("Fermer")
    ))
  })

  observeEvent(input$donnees_restore_all_btn, {
    rv$rejected_ids <- character(0)
    save_rejected_ids(character(0))
    removeModal()
    showNotification("Tous les questionnaires ont été réintégrés.", type = "message")
  })

  # Restaurer un par un (dynamique : on écoute les boutons restore_1, restore_2, ...)
  lapply(1:100, function(i) {
    observeEvent(input[[paste0("donnees_restore_", i)]], {
      rej <- rv$rejected_ids
      if (i <= length(rej)) {
        id_restore <- rej[i]
        rv$rejected_ids <- setdiff(rej, id_restore)
        save_rejected_ids(rv$rejected_ids)
        removeModal()
        showNotification(paste0("Questionnaire ", id_restore, " réintégré."), type = "message")
      }
    }, ignoreInit = TRUE)
  })

  output$donnees_table <- renderDT({
    df <- donnees_df()
    if (is.null(df) || nrow(df) == 0) {
      return(datatable(
        data.frame(Message = "Aucune donnée chargée. Configurez KOBO Toolbox dans l'onglet Configuration et cliquez sur « Sauvegarder & Charger »."),
        rownames = FALSE,
        options = list(dom = "t", ordering = FALSE),
        class = "display compact"
      ))
    }
    datatable(
      df,
      rownames = FALSE,
      filter = "top",
      selection = list(mode = "multiple", target = "row"),
      options = list(
        pageLength = 25,
        lengthMenu = list(c(10, 25, 50, 100, 500, -1), c("10", "25", "50", "100", "500", "Tout")),
        scrollX = TRUE,
        dom = "Blfrtip",
        language = list(
          search = "Rechercher :",
          lengthMenu = "Afficher _MENU_ lignes",
          info = "_START_ à _END_ sur _TOTAL_ enregistrements",
          paginate = list(previous = "Précédent", `next` = "Suivant"),
          emptyTable = "Aucune donnée",
          zeroRecords = "Aucun enregistrement correspondant"
        )
      ),
      class = "display compact stripe hover"
    )
  })
}
