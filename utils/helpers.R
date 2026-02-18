# ============================================================
# Tableau de Bord Suivi de la Collecte | Fonctions utilitaires
# ============================================================

# --- Créer une carte KPI stylisée ---
create_kpi_card <- function(icon, value, label, card_class = "", trend_text = NULL, trend_dir = "up") {
  trend_html <- ""
  if (!is.null(trend_text)) {
    trend_html <- sprintf(
      '<div class="card-trend %s"><i class="fas fa-%s"></i> %s</div>',
      trend_dir,
      ifelse(trend_dir == "up", "arrow-up", "arrow-down"),
      trend_text
    )
  }
  
  HTML(sprintf(
    '<div class="data-summary-card %s">
       <div class="card-icon"><i class="fas fa-%s"></i></div>
       <div class="card-value">%s</div>
       <div class="card-label">%s</div>
       %s
     </div>',
    card_class, icon, value, label, trend_html
  ))
}

# --- Overlay de chargement HTML ---
loading_overlay_ui <- function(id = "loading-overlay") {
  tags$div(
    id = id,
    class = "loading-overlay",
    style = "display: none;",
    tags$div(class = "spinner-ring"),
    tags$div(class = "spinner"),
    tags$div(class = "loading-text", "Connexion à KOBO Toolbox..."),
    tags$div(class = "loading-sub", "Récupération des données en cours")
  )
}

# --- Fonction pour afficher/cacher l'overlay ---
show_loading <- function(session, id = "loading-overlay", text = "Chargement...") {
  shinyjs::runjs(sprintf(
    "document.getElementById('%s').style.display = 'flex';
     document.querySelector('#%s .loading-text').textContent = '%s';",
    id, id, text
  ))
}

hide_loading <- function(session, id = "loading-overlay") {
  shinyjs::runjs(sprintf(
    "document.getElementById('%s').style.display = 'none';", id
  ))
}

# --- Aplatir les données collecte (roster / repeat) - KOBO ou autre ---
flatten_suso_data <- function(main_data, repeat_data = NULL) {
  if (is.null(main_data) || nrow(main_data) == 0) {
    return(NULL)
  }
  
  # Nettoyage des noms de colonnes
  names(main_data) <- gsub("^.*\\.", "", names(main_data))
  
  if (!is.null(repeat_data) && nrow(repeat_data) > 0) {
    names(repeat_data) <- gsub("^.*\\.", "", names(repeat_data))
    
    # Jointure des données principales avec les commandes répétées (roster)
    key_col <- intersect(
      c("id", "interview__id", "interview__key", "submission_id", 
        "key", "parent_key", "KEY", "PARENT_KEY", "InterviewId"),
      c(names(main_data), names(repeat_data))
    )
    
    if (length(key_col) > 0) {
      result <- tryCatch(
        left_join(main_data, repeat_data, by = key_col[1], suffix = c("", "_cmd")),
        error = function(e) main_data
      )
      return(result)
    }
  }
  
  return(main_data)
}

# --- Formater un nombre avec séparateur de milliers ---
format_number <- function(x, digits = 0) {
  if (is.null(x) || is.na(x)) return("--")
  formatC(round(x, digits), format = "f", digits = digits, big.mark = " ")
}

# --- Formater un pourcentage ---
format_pct <- function(x, digits = 1) {
  if (is.null(x) || is.na(x)) return("--%")
  paste0(formatC(round(x, digits), format = "f", digits = digits), "%")
}

# --- Calculer les statistiques résumées ---
compute_summary_stats <- function(data) {
  if (is.null(data) || nrow(data) == 0) {
    return(list(
      total_submissions = 0,
      total_commercants = 0,
      total_commandes   = 0,
      taux_completion   = 0,
      derniere_soumission = NA
    ))
  }
  
  n_sub <- nrow(data)
  
  # Tentative de récupérer les identifiants uniques
  id_cols <- intersect(names(data), c("id", "_id", "_uuid", "interview__id", "InterviewId", "instance_id", "instanceID", "KEY"))
  n_commercants <- if (length(id_cols) > 0) n_distinct(data[[id_cols[1]]]) else n_sub
  
  # Chercher colonnes de date (submission_date / submission_time issus de _submission_time KOBO)
  date_cols <- intersect(names(data), c("submission_date", "submission_time", "submissionDate", "today", "date_enquete"))
  derniere <- if (length(date_cols) > 0) max(data[[date_cols[1]]], na.rm = TRUE) else NA
  
  list(
    total_submissions   = n_sub,
    total_commercants   = n_commercants,
    total_commandes     = n_sub,
    taux_completion     = 100,
    derniere_soumission = derniere
  )
}

# --- Questionnaires rejetés (persistance et filtrage) ---
REJECTED_IDS_FILE <- "rejected_ids.txt"

get_id_column <- function(data) {
  if (is.null(data) || !is.data.frame(data) || ncol(data) == 0) return(NULL)
  cols <- intersect(names(data), c("id", "_uuid", "_id", "KEY", "instanceID"))
  if (length(cols) == 0) return(NULL)
  cols[1]
}

load_rejected_ids <- function() {
  if (!file.exists(REJECTED_IDS_FILE)) return(character(0))
  tryCatch({
    ids <- trimws(readLines(REJECTED_IDS_FILE, encoding = "UTF-8"))
    ids[nchar(ids) > 0]
  }, error = function(e) character(0))
}

save_rejected_ids <- function(ids) {
  if (is.null(ids)) ids <- character(0)
  ids <- unique(trimws(as.character(ids)))
  ids <- ids[nchar(ids) > 0]
  tryCatch(
    writeLines(ids, REJECTED_IDS_FILE, useBytes = TRUE),
    error = function(e) invisible(NULL)
  )
}

# Données sans les questionnaires rejetés (pour affichage / stats / export)
get_valid_main_data <- function(rv) {
  df <- rv$main_data
  if (is.null(df) || nrow(df) == 0) return(df)
  rej <- rv$rejected_ids
  if (length(rej) == 0) return(df)
  id_col <- get_id_column(df)
  if (is.null(id_col)) return(df)
  df[!as.character(df[[id_col]]) %in% rej, , drop = FALSE]
}

get_valid_flat_data <- function(rv) {
  df <- rv$flat_data
  if (is.null(df) || nrow(df) == 0) return(df)
  rej <- rv$rejected_ids
  if (length(rej) == 0) return(df)
  id_col <- get_id_column(df)
  if (is.null(id_col)) return(df)
  df[!as.character(df[[id_col]]) %in% rej, , drop = FALSE]
}

# --- Modifications locales de questionnaires (éditions) ---
EDITED_SUBMISSIONS_FILE <- "edited_submissions.csv"

load_edits <- function() {
  if (!file.exists(EDITED_SUBMISSIONS_FILE)) return(NULL)
  tryCatch({
    e <- utils::read.csv(EDITED_SUBMISSIONS_FILE, stringsAsFactors = FALSE, encoding = "UTF-8")
    if (nrow(e) == 0) return(NULL)
    e
  }, error = function(er) NULL)
}

save_edits <- function(edits_df) {
  if (is.null(edits_df) || nrow(edits_df) == 0) {
    tryCatch(unlink(EDITED_SUBMISSIONS_FILE), error = function(e) invisible(NULL))
    return(invisible(NULL))
  }
  tryCatch(
    utils::write.csv(edits_df, EDITED_SUBMISSIONS_FILE, row.names = FALSE, fileEncoding = "UTF-8"),
    error = function(e) invisible(NULL)
  )
}

# Applique les lignes modifiées (edits_df doit avoir une colonne "id") sur le data frame
apply_edits <- function(data, edits_df) {
  if (is.null(data) || nrow(data) == 0) return(data)
  if (is.null(edits_df) || nrow(edits_df) == 0 || !"id" %in% names(edits_df)) return(data)
  id_col <- get_id_column(data)
  if (is.null(id_col)) return(data)
  cols <- setdiff(intersect(names(data), names(edits_df)), "id")
  if (length(cols) == 0) return(data)
  for (i in seq_len(nrow(edits_df))) {
    idx <- which(as.character(data[[id_col]]) == as.character(edits_df$id[i]))
    if (length(idx) == 1L) for (c in cols) data[[c]][idx] <- edits_df[[c]][i]
  }
  data
}

# Données valides + modifications appliquées (pour affichage et export)
get_display_flat_data <- function(rv) {
  df <- get_valid_flat_data(rv)
  if (is.null(df)) return(df)
  apply_edits(df, rv$edits)
}

get_display_main_data <- function(rv) {
  df <- get_valid_main_data(rv)
  if (is.null(df)) return(df)
  apply_edits(df, rv$edits)
}

# Colonnes éditables : toutes les variables de la ligne sauf l'ID (pour modifier tout le questionnaire)
get_editable_column_names <- function(data) {
  if (is.null(data) || ncol(data) == 0) return(character(0))
  nms <- names(data)
  id_col <- get_id_column(data)
  if (!is.null(id_col)) nms <- setdiff(nms, id_col)
  nms
}

# --- Garantir des noms de colonnes uniques (évite "Can't transform a data frame with duplicate names") ---
# Convertit en data.frame, supprime les colonnes sans nom valide (NA ou ""), rend les noms uniques.
ensure_unique_names <- function(data) {
  if (is.null(data)) return(data)
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  if (ncol(data) == 0) return(data)
  nms <- names(data)
  bad <- is.na(nms) | !nzchar(trimws(nms))
  if (any(bad)) data <- data[, !bad, drop = FALSE]
  if (ncol(data) == 0) return(data)
  nms <- names(data)
  if (any(duplicated(nms))) names(data) <- make.unique(nms, sep = "_")
  data
}

# --- Détecter la colonne « enquêteur » dans les données ---
# Utilise QUESTIONNAIRE_COLS$enqueteur (global.R) : IG8, code_enqueteur, id_enqueteur, etc.
get_enqueteur_column <- function(data) {
  if (is.null(data) || !is.data.frame(data) || ncol(data) == 0) return(NULL)
  nms <- names(data)
  nms_lower <- tolower(nms)
  # 1) Liste configurée (QUESTIONNAIRE_COLS$enqueteur) : nom_enqueteur, IG8, ... (correspondance insensible à la casse)
  if (exists("QUESTIONNAIRE_COLS") && !is.null(QUESTIONNAIRE_COLS$enqueteur)) {
    for (c in QUESTIONNAIRE_COLS$enqueteur) {
      if (c %in% nms) return(c)
      c_lower <- tolower(c)
      hit <- nms[nms_lower == c_lower | endsWith(nms_lower, paste0("/", c_lower))]
      if (length(hit) > 0) return(hit[1])
    }
  }
  # 1b) nom_enqueteur avec variante de casse (ex. nom_enqueteuR)
  hit <- nms[nms_lower == "nom_enqueteur"]
  if (length(hit) > 0) return(hit[1])
  # 2) Fallback : noms courants
  for (c in c("nom_enqueteur", "IG8", "code_enqueteur", "id_enqueteur", "enqueteur", "agent", "enumerator", "_submitted_by", "ResponsibleName")) {
    if (c %in% nms) return(c)
    hit <- nms[endsWith(nms_lower, paste0("/", tolower(c)))]
    if (length(hit) > 0) return(hit[1])
  }
  # 3) Fallback : nom contenant un mot-clé
  for (pat in c("ig8", "enqueteur", "enumerator", "agent", "submitted_by", "responsible")) {
    idx <- grep(pat, nms_lower, fixed = TRUE)
    if (length(idx) > 0) return(nms[idx[1]])
  }
  return(NULL)
}

# --- Déterminer le type de commerçant à partir des données ---
get_type_commercant <- function(data) {
  cands <- if (exists("QUESTIONNAIRE_COLS") && !is.null(QUESTIONNAIRE_COLS$type_commercant)) QUESTIONNAIRE_COLS$type_commercant else c("type_commercant", "type", "categorie", "category")
  type_cols <- intersect(names(data), cands)
  if (length(type_cols) > 0) return(unique(na.omit(data[[type_cols[1]]])))
  return(c())
}

# --- Première colonne présente parmi une liste (questionnaire) ---
get_first_col <- function(data, type) {
  if (is.null(data) || !is.data.frame(data)) return(NULL)
  cands <- if (exists("QUESTIONNAIRE_COLS") && !is.null(QUESTIONNAIRE_COLS[[type]])) QUESTIONNAIRE_COLS[[type]] else NULL
  if (is.null(cands)) return(NULL)
  hit <- intersect(names(data), cands)
  if (length(hit) > 0) hit[1] else NULL
}

# --- Noms des colonnes de filtrage détectés dans la base connectée ---
# Retourne une liste (region, departement, commune, enqueteur, date_soumission, type_commercant, milieu, ...)
# pour utiliser partout les vraies colonnes du jeu de données chargé (KOBO ou autre).
get_filter_columns_from_data <- function(data) {
  if (is.null(data) || !is.data.frame(data) || ncol(data) == 0) {
    return(list(
      region = NULL, departement = NULL, commune = NULL, enqueteur = NULL,
      date_soumission = NULL, type_commercant = NULL, milieu = NULL, nom_commercant = NULL
    ))
  }
  list(
    region          = get_first_col(data, "region"),
    departement     = get_first_col(data, "departement"),
    commune         = get_first_col(data, "commune"),
    enqueteur       = get_enqueteur_column(data),
    date_soumission = get_first_col(data, "date_soumission"),
    type_commercant = get_first_col(data, "type_commercant"),
    milieu          = get_first_col(data, "milieu"),
    nom_commercant  = get_first_col(data, "nom_commercant")
  )
}

# --- Créer une barre de progression HTML ---
progress_bar_html <- function(value, max_val = 100, color = NULL) {
  pct <- min(100, round(value / max_val * 100))
  bar_color <- if (!is.null(color)) color else {
    if (pct >= 75) COLORS$success
    else if (pct >= 50) COLORS$warning
    else COLORS$danger
  }
  HTML(sprintf(
    '<div class="progress-custom">
       <div class="progress-bar" style="width: %s%%; background: %s;"></div>
     </div>',
    pct, bar_color
  ))
}

# --- Générer une icône Font Awesome ---
fa_icon <- function(name, class = "") {
  tags$i(class = paste("fas", paste0("fa-", name), class))
}

# --- État vide (aucune donnée) ---
empty_state_ui <- function(icon = "database", title = "Aucune donnée disponible",
                           message = "Configurez la connexion KOBO Toolbox dans l'onglet Configuration.") {
  tags$div(
    class = "empty-state",
    tags$i(class = paste("fas", paste0("fa-", icon))),
    tags$h4(title),
    tags$p(message)
  )
}

# --- Notification de nouvelles soumissions ---
notify_new_submissions <- function(session, n_new, new_data) {
  # Extraire les infos de la dernière soumission (variables questionnaire : IG8, a06a_raison_sociale, region)
  enq_cols  <- intersect(names(new_data), c("IG8", "code_enqueteur", "id_enqueteur", "enqueteur", "agent", "enumerator"))
  name_cols <- intersect(names(new_data), c("a06a_raison_sociale", "nom_commercant", "nom", "name"))
  reg_cols  <- intersect(names(new_data), c("region", "zone", "departement"))
  
  last_row <- new_data[nrow(new_data), ]
  
  enqueteur  <- if (length(enq_cols) > 0) last_row[[enq_cols[1]]] else "Inconnu"
  commercant <- if (length(name_cols) > 0) last_row[[name_cols[1]]] else ""
  region     <- if (length(reg_cols) > 0) last_row[[reg_cols[1]]] else ""
  
  # Texte de la notification
  if (n_new == 1) {
    title_text <- "Nouvelle soumission !"
    detail <- sprintf("%s -- %s (%s)", enqueteur, commercant, region)
  } else {
    title_text <- sprintf("%d nouvelles soumissions !", n_new)
    detail <- sprintf("Dernière : %s -- %s", enqueteur, commercant)
  }
  
  # Notification Shiny native (toast)
  showNotification(
    ui = tags$div(class = "notif-new-submission",
      tags$div(class = "notif-header-row",
        tags$i(class = "fas fa-bell notif-bell-icon"),
        tags$strong(title_text)
      ),
      tags$div(class = "notif-detail", detail),
      tags$div(class = "notif-time",
        tags$i(class = "fas fa-clock"),
        format(Sys.time(), " %H:%M:%S")
      )
    ),
    type = "message",
    duration = 8,
    closeButton = TRUE
  )
  
  # Son de notification via JS
  shinyjs::runjs("
    (function() {
      try {
        var ctx = new (window.AudioContext || window.webkitAudioContext)();
        var osc = ctx.createOscillator();
        var gain = ctx.createGain();
        osc.connect(gain);
        gain.connect(ctx.destination);
        osc.frequency.value = 880;
        osc.type = 'sine';
        gain.gain.setValueAtTime(0.3, ctx.currentTime);
        gain.gain.exponentialRampToValueAtTime(0.01, ctx.currentTime + 0.5);
        osc.start(ctx.currentTime);
        osc.stop(ctx.currentTime + 0.5);
        setTimeout(function() {
          var osc2 = ctx.createOscillator();
          var gain2 = ctx.createGain();
          osc2.connect(gain2);
          gain2.connect(ctx.destination);
          osc2.frequency.value = 1200;
          osc2.type = 'sine';
          gain2.gain.setValueAtTime(0.2, ctx.currentTime);
          gain2.gain.exponentialRampToValueAtTime(0.01, ctx.currentTime + 0.4);
          osc2.start(ctx.currentTime);
          osc2.stop(ctx.currentTime + 0.4);
        }, 200);
      } catch(e) {}
    })();
  ")
  
  # Animer le badge de notification
  shinyjs::runjs("
    var badge = document.querySelector('.notif-bell-wrapper');
    if (badge) {
      badge.classList.add('notif-ring');
      setTimeout(function() { badge.classList.remove('notif-ring'); }, 1500);
    }
  ")
}
