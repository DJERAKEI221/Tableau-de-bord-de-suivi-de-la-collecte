# ============================================================
# Serveur : Extraction
# Export des données filtrées par rôle en Excel / CSV
# ============================================================

server_extraction <- function(input, output, session, rv) {
  
  ext_data <- reactive({
    req(rv$flat_data, rv$user)
    
    # Filtrage par rôle (rejetés exclus, modifications appliquées)
    df <- filter_data_by_role(get_display_flat_data(rv), rv$user, rv$users_db)
    
    # Filtre par type
    if (!is.null(input$ext_type_commercant) && input$ext_type_commercant != "tous") {
      type_cols <- intersect(names(df), c("a11_nature_entreprise", "nature_ent", "type_commercant", "type", "categorie"))
      if (length(type_cols) > 0) df <- df[grepl(input$ext_type_commercant, tolower(df[[type_cols[1]]]), fixed = FALSE), ]
    }
    
    # Filtre par date (sauf si "Toutes les dates" est coché)
    if (!isTRUE(input$ext_toutes_dates)) {
      date_cols <- intersect(names(df), c("submission_date", "submission_time", "id3_date", "date_enquete", "today", "_submission_time"))
      if (length(date_cols) > 0 && !is.null(input$ext_date_range)) {
        raw_dates <- df[[date_cols[1]]]
        dates <- tryCatch({
          if (inherits(raw_dates, "Date")) raw_dates
          else if (inherits(raw_dates, "POSIXt")) as.Date(raw_dates)
          else as.Date(substr(as.character(raw_dates), 1L, 10L))
        }, error = function(e) rep(NA_real_, length(raw_dates)))
        ok <- !is.na(dates) & dates >= input$ext_date_range[1] & dates <= input$ext_date_range[2]
        if (any(!is.na(dates))) df <- df[ok, , drop = FALSE]
      }
    }
    
    # Nettoyage : doublons uniquement (on garde toutes les colonnes pour l'export)
    if (!is.null(input$ext_nettoyer) && input$ext_nettoyer) {
      df <- distinct(df)
    }
    
    # Export : toujours toutes les variables
    df
  })
  
  output$ext_kpi_lignes <- renderUI({
    df <- ext_data(); n <- if (!is.null(df)) nrow(df) else 0
    create_kpi_card("list-ol", format_number(n), "Lignes à exporter", "card-primary")
  })
  output$ext_kpi_colonnes <- renderUI({
    df <- ext_data(); n <- if (!is.null(df)) ncol(df) else 0
    create_kpi_card("columns", format_number(n), "Variables exportées", "card-success")
  })
  output$ext_kpi_taille <- renderUI({
    df <- ext_data()
    if (!is.null(df)) { size_kb <- round(object.size(df) / 1024, 1); size_text <- if (size_kb > 1024) paste0(round(size_kb / 1024, 1), " MB") else paste0(size_kb, " KB") } else { size_text <- "0 KB" }
    create_kpi_card("weight-hanging", size_text, "Taille estimée", "card-warning")
  })
  
  output$ext_preview_table <- renderDT({
    df <- ext_data(); req(df, nrow(df) > 0)
    datatable(head(df, 50), rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "frtip",
        language = list(search = "Rechercher :", info = "Aperçu : _START_ à _END_ sur _TOTAL_", emptyTable = "Aucune donnée")),
      class = "display compact stripe hover",
      caption = tags$caption(style = "color:#95A5A6;font-style:italic;", paste0("Aperçu des 50 premières lignes sur ", nrow(df), ".")))
  })
  
  # --- Export direct KOBO : télécharge le fichier XLSX depuis l'API KOBO (toutes les colonnes) ---
  output$ext_download_kobo_btn <- downloadHandler(
    filename = function() paste0("export_kobo_", format(Sys.Date(), "%Y%m%d_%H%M"), ".xlsx"),
    content = function(file) {
      base_url  <- isolate(if (!is.null(rv$kobo_config$url)) rv$kobo_config$url else input$config_url)
      token     <- isolate(if (!is.null(rv$kobo_config$token)) rv$kobo_config$token else input$config_token)
      asset_uid <- isolate(if (!is.null(rv$kobo_config$asset_uid) && nchar(rv$kobo_config$asset_uid) > 0) rv$kobo_config$asset_uid else input$config_questionnaire)
      if (is.null(base_url) || is.null(token) || is.null(asset_uid) || nchar(trimws(base_url)) < 5 || nchar(trimws(token)) < 5) {
        write("Export KOBO : configurez l'URL, le token et le projet dans l'onglet Configuration.", file)
        showNotification("Configurez KOBO dans l'onglet Configuration.", type = "warning", duration = 5)
        return()
      }
      show_loading(session, text = "Préparation de l'export KOBO...")
      step <- get_sync_export_url(base_url, token, asset_uid, prefer_xlsx = TRUE)
      if (!step$success || is.null(step$download_url)) {
        step <- create_and_wait_kobo_export(base_url, token, asset_uid, export_type = "xls")
        if (!step$success) step <- create_and_wait_kobo_export(base_url, token, asset_uid, export_type = "csv")
        if (step$success && is.null(step$download_url) && !is.null(step$export_body)) {
          step$download_url <- step$export_body$result %||% step$export_body$url
        }
      }
      hide_loading(session)
      if (is.null(step$download_url) || nchar(trimws(step$download_url)) == 0) {
        write(paste0("Export KOBO indisponible. ", if (!is.null(step$message)) step$message else "Créez un export nommé dans KOBO (DONNÉES > Téléchargements)."), file)
        showNotification("Export KOBO indisponible. Créez un export nommé dans KOBO.", type = "error", duration = 6)
        return()
      }
      full_url <- if (grepl("^https?://", step$download_url)) step$download_url else paste0(gsub("/$", "", base_url), step$download_url)
      resp <- tryCatch(httr::GET(
        full_url,
        httr::add_headers(Authorization = paste("Token", token)),
        httr::write_disk(file, overwrite = TRUE),
        httr::timeout(120)
      ), error = function(e) NULL)
      if (is.null(resp) || httr::status_code(resp) != 200) {
        write("Erreur lors du téléchargement depuis KOBO.", file)
        showNotification("Erreur téléchargement KOBO.", type = "error", duration = 5)
      } else {
        showNotification("Export KOBO téléchargé (toutes les colonnes).", type = "message", duration = 5)
      }
    }
  )

  output$ext_download_btn <- downloadHandler(
    filename = function() {
      ext <- if (!is.null(input$ext_format) && input$ext_format == "csv") "csv" else "xlsx"
      paste0("extraction_collecte_", format(Sys.Date(), "%Y%m%d_%H%M"), ".", ext)
    },
    content = function(file) {
      df <- ext_data()
      if (!is.null(input$ext_format) && input$ext_format == "csv") {
        write.csv(df, file, row.names = FALSE, fileEncoding = "UTF-8")
      } else {
        wb <- createWorkbook()
        addWorksheet(wb, "Données"); writeData(wb, "Données", df)
        hs <- createStyle(fontColour = "#FFFFFF", fgFill = "#2C3E50", halign = "center", textDecoration = "bold", border = "TopBottomLeftRight")
        addStyle(wb, "Données", hs, rows = 1, cols = 1:ncol(df))
        setColWidths(wb, "Données", cols = 1:ncol(df), widths = "auto")
        addWorksheet(wb, "Métadonnées")
        meta <- data.frame(
          Information = c("Date d'extraction", "Lignes", "Colonnes", "Utilisateur", "Rôle", "Application"),
          Valeur = c(format(Sys.time(), "%d/%m/%Y %H:%M"), nrow(df), ncol(df),
            get_user_display_name(rv$user), get_role_label(rv$user$role),
            paste0("Tableau de Bord Suivi de la Collecte v", APP_VERSION)))
        writeData(wb, "Métadonnées", meta)
        addStyle(wb, "Métadonnées", hs, rows = 1, cols = 1:2)
        saveWorkbook(wb, file, overwrite = TRUE)
      }
      n <- nrow(df)
      if (n == 0) {
        showNotification(
          tags$span(fa_icon("exclamation-triangle"), " Export : 0 ligne. Vérifiez la période, le type de commerçant et les données accessibles pour votre rôle."),
          type = "warning", duration = 8
        )
      } else {
        showNotification(paste0("Export réussi : ", n, " lignes."), type = "message", duration = 5)
      }
    })
  
  # --- Rapport HTML professionnel ---
  output$ext_download_rapport <- downloadHandler(
    filename = function() paste0("rapport_suivi_collecte_", format(Sys.Date(), "%Y%m%d"), ".html"),
    content = function(file) {
      df <- ext_data()
      u  <- rv$user
      n_total <- nrow(df)
      
      enq_cols <- intersect(names(df), c("IG8", "code_enqueteur", "id_enqueteur", "enqueteur", "agent", "enumerator"))
      n_enq <- if (length(enq_cols) > 0) n_distinct(df[[enq_cols[1]]]) else 0
      
      type_cols <- intersect(names(df), c("a11_nature_entreprise", "nature_ent", "type_commercant", "type"))
      type_table <- if (length(type_cols) > 0) {
        tt <- as.data.frame(table(df[[type_cols[1]]]))
        paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", tt$Var1, tt$Freq), collapse = "")
      } else ""
      
      reg_cols <- intersect(names(df), c("region", "zone"))
      reg_table <- if (length(reg_cols) > 0) {
        rt <- as.data.frame(table(df[[reg_cols[1]]]))
        rt <- rt[order(-rt$Freq), ]
        paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", rt$Var1, rt$Freq), collapse = "")
      } else ""

      # Période des données (première / dernière soumission)
      date_cols_rapport <- intersect(names(df), c("submission_date", "id3_date", "date_enquete", "today", "start", "_submission_time"))
      date_min_str <- ""
      date_max_str <- ""
      if (length(date_cols_rapport) > 0) {
        dvec <- tryCatch(as.Date(as.character(df[[date_cols_rapport[1]]])), error = function(e) NULL)
        if (!is.null(dvec) && length(dvec[!is.na(dvec)]) > 0) {
          date_min_str <- format(min(dvec[!is.na(dvec)]), "%d/%m/%Y")
          date_max_str <- format(max(dvec[!is.na(dvec)]), "%d/%m/%Y")
        }
      }
      if (date_min_str == "" || date_max_str == "") {
        date_min_str <- "—"
        date_max_str <- "—"
      }

      # Top enquêteurs (tableau HTML)
      enq_col_rapport <- intersect(names(df), c("IG8", "code_enqueteur", "id_enqueteur", "enqueteur", "agent", "enumerator"))
      enq_table <- ""
      if (length(enq_col_rapport) > 0) {
        et <- as.data.frame(table(df[[enq_col_rapport[1]]]))
        et <- et[order(-et$Freq), ]
        et <- head(et, 15)
        enq_table <- paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", et$Var1, et$Freq), collapse = "")
      }

      # Répartition par département
      dept_cols <- intersect(names(df), c("departement", "department", "dep"))
      dept_table <- ""
      if (length(dept_cols) > 0) {
        dt <- as.data.frame(table(df[[dept_cols[1]]]))
        dt <- dt[order(-dt$Freq), ]
        dt <- head(dt, 20)
        dept_table <- paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", dt$Var1, dt$Freq), collapse = "")
      }

      # Répartition par milieu (urbain / rural)
      milieu_cols <- intersect(names(df), c("a04_milieu", "milieu", "zone_urbaine", "urbain_rural"))
      milieu_table <- ""
      if (length(milieu_cols) > 0) {
        mt <- as.data.frame(table(df[[milieu_cols[1]]]))
        mt <- mt[order(-mt$Freq), ]
        milieu_table <- paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", mt$Var1, mt$Freq), collapse = "")
      }

      # Répartition par commune (top 10)
      comm_cols <- intersect(names(df), c("commune", "commune_name"))
      comm_table <- ""
      if (length(comm_cols) > 0) {
        ct <- as.data.frame(table(df[[comm_cols[1]]]))
        ct <- ct[order(-ct$Freq), ]
        ct <- head(ct, 10)
        comm_table <- paste0(sprintf("<tr><td>%s</td><td style='text-align:right;font-weight:bold;'>%s</td></tr>", ct$Var1, ct$Freq), collapse = "")
      }
      
      # Date formatée pour affichage (construction explicite pour éviter tout problème de format)
      t <- Sys.time()
      date_gen <- paste0(format(t, "%d"), "/", format(t, "%m"), "/", format(t, "%Y"), " à ", format(t, "%H"), ":", format(t, "%M"))
      
      # Logo ANSD en base64 pour le rapport téléchargé (portable)
      logo_img <- ""
      for (logo_path in c("www/image/ansd.png", "image/ansd.png")) {
        if (file.exists(logo_path) && requireNamespace("base64enc", quietly = TRUE)) {
          tryCatch({
            raw_img <- readBin(logo_path, "raw", file.info(logo_path)$size)
            b64 <- base64enc::base64encode(raw_img)
            logo_img <- sprintf('<img src="data:image/png;base64,%s" alt="ANSD" class="rapport-logo">', b64)
          }, error = function(e) {})
          break
        }
      }
      if (nchar(logo_img) == 0) {
        logo_img <- '<span class="rapport-logo-text">ANSD</span>'
      }
      
      html <- sprintf('<!DOCTYPE html><html lang="fr"><head><meta charset="UTF-8">
<title>Rapport Suivi Collecte - ANSD</title>
<style>
  @import url("https://fonts.googleapis.com/css2?family=Roboto:wght@300;400;700&family=Roboto+Condensed:wght@700&display=swap");
  *{margin:0;padding:0;box-sizing:border-box}
  body{font-family:Roboto,sans-serif;background:#f4f6f8;color:#2C3E50;padding:40px}
  .container{max-width:850px;margin:0 auto;background:white;border-radius:16px;box-shadow:0 8px 30px rgba(0,0,0,.1);overflow:hidden}
  .header{background:linear-gradient(135deg,#2C3E50,#1a252f);color:white;padding:35px 40px;text-align:center}
  .header-title{display:flex;align-items:center;justify-content:center;flex-wrap:wrap;gap:12px;margin-bottom:6px}
  .rapport-logo{max-height:56px;width:auto;vertical-align:middle}
  .rapport-logo-text{font-family:"Roboto Condensed",sans-serif;font-size:28px;font-weight:700;letter-spacing:2px}
  .header h1{font-family:"Roboto Condensed",sans-serif;font-size:28px;margin:0}
  .header p{opacity:.8;font-size:14px}
  .badge{display:inline-block;background:#18BC9C;color:white;padding:3px 14px;border-radius:12px;font-size:12px;font-weight:600;margin-top:10px}
  .content{padding:35px 40px}
  .section{margin-bottom:30px}
  .section h2{font-family:"Roboto Condensed",sans-serif;font-size:18px;color:#2C3E50;border-bottom:3px solid #18BC9C;padding-bottom:8px;margin-bottom:15px}
  .kpi-grid{display:grid;grid-template-columns:repeat(3,1fr);gap:15px;margin-bottom:25px}
  .kpi{background:#f8f9fa;border-radius:12px;padding:18px;text-align:center;border-left:4px solid #18BC9C}
  .kpi .value{font-size:32px;font-weight:900;color:#2C3E50;font-family:"Roboto Condensed",sans-serif}
  .kpi .label{font-size:12px;color:#7f8c8d;text-transform:uppercase;letter-spacing:1px}
  table{width:100%%;border-collapse:collapse;margin-top:10px}
  th{background:#2C3E50;color:white;padding:10px 14px;text-align:left;font-size:13px}
  td{padding:8px 14px;border-bottom:1px solid #eee;font-size:13px}
  tr:hover{background:#f0faf7}
  .footer{text-align:center;padding:20px;background:#f8f9fa;color:#999;font-size:11px;border-top:1px solid #eee}
  @media print{body{padding:0;background:white}.container{box-shadow:none;border-radius:0}}
</style></head><body>
<div class="container">
  <div class="header">
    <div class="header-title">%s<h1>RAPPORT DE SUIVI DE COLLECTE</h1></div>
    <p>Enquête sur les Marges de Commerce et de Transport</p>
    <span class="badge">ANSD-2026</span>
  </div>
  <div class="content">
    <div class="section">
      <p><strong>Généré par :</strong> %s %s (%s) &mdash; %s</p>
      <p><strong>Période des données :</strong> %s à %s</p>
    </div>
    <div class="kpi-grid">
      <div class="kpi"><div class="value">%s</div><div class="label">Soumissions</div></div>
      <div class="kpi" style="border-color:#3498DB"><div class="value">%s</div><div class="label">Enquêteurs</div></div>
      <div class="kpi" style="border-color:#F39C12"><div class="value">%s</div><div class="label">Colonnes</div></div>
    </div>
    <div class="section"><h2>Répartition par type de commerçant</h2><table><thead><tr><th>Type</th><th style="text-align:right">Nombre</th></tr></thead><tbody>%s</tbody></table></div>
    <div class="section"><h2>Répartition par région</h2><table><thead><tr><th>Région</th><th style="text-align:right">Nombre</th></tr></thead><tbody>%s</tbody></table></div>
    <div class="section"><h2>Soumissions par enquêteur (top 15)</h2><table><thead><tr><th>Enquêteur</th><th style="text-align:right">Soumissions</th></tr></thead><tbody>%s</tbody></table></div>
    <div class="section"><h2>Répartition par département</h2><table><thead><tr><th>Département</th><th style="text-align:right">Nombre</th></tr></thead><tbody>%s</tbody></table></div>
    <div class="section"><h2>Répartition par milieu</h2><table><thead><tr><th>Milieu</th><th style="text-align:right">Nombre</th></tr></thead><tbody>%s</tbody></table></div>
    <div class="section"><h2>Top 10 communes</h2><table><thead><tr><th>Commune</th><th style="text-align:right">Nombre</th></tr></thead><tbody>%s</tbody></table></div>
  </div>
  <div class="footer">&copy; ANSD-2026</div>
</div></body></html>',
        logo_img,
        get_user_display_name(u), get_role_label(u$role), date_gen,
        date_min_str, date_max_str,
        format_number(n_total), format_number(n_enq), ncol(df),
        type_table, reg_table,
        if (nchar(enq_table) > 0) enq_table else "<tr><td colspan=\"2\">Non disponible</td></tr>",
        if (nchar(dept_table) > 0) dept_table else "<tr><td colspan=\"2\">Non disponible</td></tr>",
        if (nchar(milieu_table) > 0) milieu_table else "<tr><td colspan=\"2\">Non disponible</td></tr>",
        if (nchar(comm_table) > 0) comm_table else "<tr><td colspan=\"2\">Non disponible</td></tr>")
      
      writeLines(html, file, useBytes = TRUE)
      showNotification("Rapport HTML généré !", type = "message", duration = 4)
    })
}
