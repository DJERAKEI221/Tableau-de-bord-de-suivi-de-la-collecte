# ============================================================
# Module : Authentification & Gestion des rôles
# Base utilisateurs, validation, permissions
# ============================================================

# --- Rôles disponibles ---
# Hiérarchie : Administrateur | Superviseur → Contrôleur → Enquêteur
ROLES <- list(
  ADMIN       = "administrateur",
  SUPERVISEUR = "superviseur",
  CONTROLEUR  = "controleur",
  ENQUETEUR   = "enqueteur"
)

# --- Permissions par rôle ---
# Quels onglets chaque rôle peut voir
# Onglets visibles par rôle (enquêteur : accueil + monitoring + carto uniquement)
ROLE_PERMISSIONS <- list(
  administrateur = c("tab_accueil", "tab_monitoring", "tab_cartographie", "tab_qualite", "tab_alertes", "tab_extraction", "tab_donnees", "tab_configuration"),
  superviseur    = c("tab_accueil", "tab_monitoring", "tab_cartographie", "tab_qualite", "tab_alertes", "tab_extraction", "tab_donnees"),
  controleur     = c("tab_accueil", "tab_monitoring", "tab_cartographie", "tab_qualite", "tab_alertes", "tab_extraction", "tab_donnees"),
  enqueteur      = c("tab_accueil", "tab_monitoring", "tab_cartographie")
)

# --- Base de données utilisateurs (démonstration) ---
# En production, charger via load_users_db_from_csv() avec votre fichier code_super / code_controleur / code_enqueteur
create_users_db <- function() {
  data.frame(
    code       = c("ADMIN01", "ADMIN02",
                   "SUP01", "SUP02",
                   "C01", "C02",
                   "Agent_01", "Agent_02", "Agent_03", "Agent_04",
                   "Agent_05", "Agent_06", "Agent_07", "Agent_08"),
    nom        = c("Diallo", "Ndiaye",
                   "Sow", "Fall",
                   "Contrôleur A", "Contrôleur B",
                   "Ba", "Diop", "Sy", "Gueye",
                   "Mbaye", "Sarr", "Diouf", "Thiam"),
    prenom     = c("Mamadou", "Fatou",
                   "Ibrahima", "Aminata",
                   "", "",
                   "Ousmane", "Aissatou", "Moussa", "Ndèye",
                   "Cheikh", "Mariama", "Abdoulaye", "Khady"),
    role       = c("administrateur", "administrateur",
                   "superviseur", "superviseur",
                   "controleur", "controleur",
                   "enqueteur", "enqueteur", "enqueteur", "enqueteur",
                   "enqueteur", "enqueteur", "enqueteur", "enqueteur"),
    superviseur_code = c(NA, NA,
                         NA, NA,
                         "SUP01", "SUP02",
                         "SUP01", "SUP01", "SUP02", "SUP02",
                         "SUP01", "SUP01", "SUP02", "SUP02"),
    controleur_code  = c(NA, NA, NA, NA, NA, NA,
                         "C01", "C01", "C02", "C02",
                         "C01", "C01", "C02", "C02"),
    equipe     = c(NA, NA,
                   "Équipe A", "Équipe B",
                   NA, NA,
                   "Équipe A", "Équipe A", "Équipe B", "Équipe B",
                   "Équipe A", "Équipe A", "Équipe B", "Équipe B"),
    stringsAsFactors = FALSE
  )
}

# --- Charger la base utilisateurs depuis un CSV (format hiérarchie) ---
# Colonnes attendues : code_super, code_controleur, code_enqueteur, nom_super, nom_controleur, nom_enqueteur
# (noms avec ou sans guillemets, séparateur , ou ;)
# Retourne un data.frame au format users_db (code, nom, prenom, role, superviseur_code, controleur_code, equipe).
load_users_db_from_csv <- function(path) {
  if (!file.exists(path)) return(NULL)
  df <- tryCatch({
    read.table(path, sep = ",", header = TRUE, stringsAsFactors = FALSE, quote = "\"", comment.char = "", fileEncoding = "UTF-8")
  }, error = function(e) {
    tryCatch({
      read.table(path, sep = ",", header = TRUE, stringsAsFactors = FALSE, quote = "\"", comment.char = "", fileEncoding = "")
    }, error = function(e2) {
      tryCatch({
        read.table(path, sep = ";", header = TRUE, stringsAsFactors = FALSE, quote = "\"", comment.char = "", fileEncoding = "UTF-8")
      }, error = function(e3) NULL)
    })
  })
  if (is.null(df) || nrow(df) == 0) return(NULL)
  nms <- tolower(trimws(names(df)))
  get_col <- function(candidates) {
    idx <- which(nms %in% candidates)[1]
    if (is.na(idx)) return(NULL)
    df[[idx]]
  }
  code_super      <- get_col(c("code_super", "codesuper"))
  code_controleur <- get_col(c("code_controleur", "codecontroleur"))
  code_enqueteur  <- get_col(c("code_enqueteur", "codeenqueteur"))
  nom_super       <- get_col(c("nom_super", "nomsuper"))
  nom_controleur  <- get_col(c("nom_controleur", "nomcontroleur"))
  nom_enqueteur   <- get_col(c("nom_enqueteur", "nomenqueteur"))
  if (is.null(code_enqueteur)) return(NULL)
  # Normaliser les codes (trim, BOM)
  norm <- function(x) if (is.null(x)) x else gsub("^\ufeff", "", trimws(as.character(x)))
  code_super_n      <- norm(code_super)
  code_controleur_n <- norm(code_controleur)
  code_enqueteur_n  <- norm(code_enqueteur)
  # Enquêteurs (une ligne par enquêteur)
  enq <- data.frame(
    code = code_enqueteur_n,
    nom = if (!is.null(nom_enqueteur)) as.character(nom_enqueteur) else "",
    prenom = "",
    role = "enqueteur",
    superviseur_code = if (!is.null(code_super_n)) code_super_n else NA_character_,
    controleur_code = if (!is.null(code_controleur_n)) code_controleur_n else NA_character_,
    equipe = NA_character_,
    stringsAsFactors = FALSE
  )
  enq <- enq[!duplicated(enq$code), ]
  # Superviseurs (uniques)
  if (!is.null(code_super_n) && !is.null(nom_super)) {
    sup <- unique(data.frame(code = code_super_n, nom = as.character(nom_super), stringsAsFactors = FALSE))
    sup <- sup[!duplicated(sup$code), ]
    sup_df <- data.frame(
      code = sup$code, nom = sup$nom, prenom = "", role = "superviseur",
      superviseur_code = NA_character_, controleur_code = NA_character_, equipe = NA_character_,
      stringsAsFactors = FALSE
    )
  } else sup_df <- NULL
  # Contrôleurs (uniques : code_controleur + nom_controleur + leur code_super)
  if (!is.null(code_controleur_n) && !is.null(nom_controleur) && !is.null(code_super_n)) {
    ctrl <- unique(data.frame(
      code = code_controleur_n,
      nom = as.character(nom_controleur),
      superviseur_code = code_super_n,
      stringsAsFactors = FALSE
    ))
    ctrl <- ctrl[!duplicated(ctrl$code), ]
    ctrl_df <- data.frame(
      code = ctrl$code, nom = ctrl$nom, prenom = "", role = "controleur",
      superviseur_code = ctrl$superviseur_code, controleur_code = NA_character_, equipe = NA_character_,
      stringsAsFactors = FALSE
    )
  } else ctrl_df <- NULL
  # Admins : au moins un avec nom et prénom pour l'affichage (barre utilisateur, message de bienvenue)
  # Optionnel dans le CSV : code_admin, nom_admin, prenom_admin (sinon défaut ADMIN01 / Administrateur / Système)
  code_admin   <- get_col(c("code_admin", "codeadmin"))
  nom_admin    <- get_col(c("nom_admin", "nomadmin"))
  prenom_admin <- get_col(c("prenom_admin", "prenomadmin"))
  admin_code   <- if (!is.null(code_admin) && length(code_admin) > 0 && nzchar(trimws(as.character(code_admin[1])))) trimws(as.character(code_admin[1])) else "ADMIN01"
  admin_nom    <- if (!is.null(nom_admin) && length(nom_admin) > 0 && nzchar(trimws(as.character(nom_admin[1])))) trimws(as.character(nom_admin[1])) else "Système"
  admin_prenom <- if (!is.null(prenom_admin) && length(prenom_admin) > 0 && nzchar(trimws(as.character(prenom_admin[1])))) trimws(as.character(prenom_admin[1])) else "Administrateur"
  admin_df <- data.frame(
    code = admin_code, nom = admin_nom, prenom = admin_prenom, role = "administrateur",
    superviseur_code = NA_character_, controleur_code = NA_character_, equipe = NA_character_,
    stringsAsFactors = FALSE
  )
  pieces <- list(admin_df)
  if (!is.null(sup_df)) pieces <- c(pieces, list(sup_df))
  if (!is.null(ctrl_df)) pieces <- c(pieces, list(ctrl_df))
  pieces <- c(pieces, list(enq))
  out <- do.call(rbind, pieces)
  out <- out[!is.na(out$code) & nzchar(trimws(as.character(out$code))), ]
  out
}

# --- Valider un code utilisateur ---
validate_user <- function(code, users_db) {
  if (is.null(code) || nchar(trimws(as.character(code))) == 0) {
    return(list(success = FALSE, message = "Veuillez entrer votre code d'accès."))
  }
  
  code <- trimws(as.character(code))
  if (!"code" %in% names(users_db)) {
    return(list(success = FALSE, message = "Code d'accès invalide. Vérifiez et réessayez."))
  }
  # Comparaison robuste : normaliser les codes (trim, caractères, enlever BOM éventuel)
  db_codes <- trimws(as.character(users_db$code))
  db_codes <- gsub("^\ufeff", "", db_codes)  # BOM UTF-8
  match_idx <- which(db_codes == code)
  if (length(match_idx) == 0) {
    # Essai insensible à la casse pour faciliter la saisie
    match_idx <- which(tolower(db_codes) == tolower(code))
  }
  if (length(match_idx) == 0) {
    return(list(success = FALSE, message = "Code d'accès invalide. Vérifiez et réessayez."))
  }
  
  user <- users_db[match_idx[1], , drop = FALSE]
  user_info <- as.list(user)
  display_name <- get_user_display_name(user_info)
  return(list(
    success = TRUE,
    user    = user_info,
    message = paste0("Bienvenue ", display_name, " !")
  ))
}

# --- Nom d'affichage : Prénom Nom, ou code si vide ---
get_user_display_name <- function(user_info) {
  if (is.null(user_info)) return("")
  prenom <- trimws(as.character(if (is.null(user_info$prenom)) "" else user_info$prenom))
  nom    <- trimws(as.character(if (is.null(user_info$nom)) "" else user_info$nom))
  out    <- trimws(paste(prenom, nom))
  if (!nzchar(out)) out <- as.character(if (is.null(user_info$code)) "" else user_info$code)
  out
}

# --- Récupérer les enquêteurs sous un superviseur (codes) ; comparaison insensible à la casse et aux espaces ---
get_agents_for_supervisor <- function(supervisor_code, users_db) {
  if (is.null(users_db) || !"superviseur_code" %in% names(users_db)) return(character(0))
  code_norm <- trimws(tolower(as.character(supervisor_code)))
  if (!nzchar(code_norm)) return(character(0))
  sup_norm <- trimws(tolower(as.character(users_db$superviseur_code)))
  sup_norm[is.na(sup_norm)] <- ""
  role_ok <- trimws(tolower(as.character(users_db$role))) == "enqueteur"
  role_ok[is.na(role_ok)] <- FALSE
  keep <- (sup_norm == code_norm) & role_ok
  agents <- users_db[keep, , drop = FALSE]
  if (nrow(agents) == 0) return(character(0))
  return(as.character(agents$code))
}

# --- Récupérer les enquêteurs sous un contrôleur (codes) ; comparaison insensible à la casse et aux espaces ---
get_agents_for_controleur <- function(controleur_code, users_db) {
  if (is.null(users_db) || !"controleur_code" %in% names(users_db)) return(character(0))
  code_norm <- trimws(tolower(as.character(controleur_code)))
  if (!nzchar(code_norm)) return(character(0))
  ctrl_norm <- trimws(tolower(as.character(users_db$controleur_code)))
  ctrl_norm[is.na(ctrl_norm)] <- ""
  role_ok <- trimws(tolower(as.character(users_db$role))) == "enqueteur"
  role_ok[is.na(role_ok)] <- FALSE
  keep <- (ctrl_norm == code_norm) & role_ok
  agents <- users_db[keep, , drop = FALSE]
  if (nrow(agents) == 0) return(character(0))
  return(as.character(agents$code))
}

# --- Valeurs acceptées pour matcher un enquêteur dans les données : code + nom/prénom (données KOBO peuvent avoir le libellé) ---
agent_identifiers_for_match <- function(agent_codes, users_db) {
  if (length(agent_codes) == 0) return(character(0))
  codes_norm <- trimws(tolower(as.character(agent_codes)))
  out <- unique(codes_norm[nzchar(codes_norm)])
  if (is.null(users_db) || !"code" %in% names(users_db)) return(out)
  for (c in agent_codes) {
    row <- users_db[trimws(tolower(as.character(users_db$code))) == trimws(tolower(as.character(c))), , drop = FALSE]
    if (nrow(row) > 0) {
      nom_u   <- trimws(as.character(if (is.null(row$nom[1])) "" else row$nom[1]))
      prenom_u <- trimws(as.character(if (is.null(row$prenom[1])) "" else row$prenom[1]))
      if (nzchar(nom_u) || nzchar(prenom_u)) {
        out <- c(out, trimws(tolower(paste(prenom_u, nom_u))), trimws(tolower(paste(nom_u, prenom_u))),
                 trimws(tolower(nom_u)), trimws(tolower(prenom_u)))
      }
    }
  }
  unique(out[nzchar(out)])
}

# --- Filtrer les données selon le rôle ---
# L'administrateur voit TOUTES les soumissions sans aucun filtre.
# Le superviseur voit uniquement les soumissions de ses enquêteurs.
# L'enquêteur voit uniquement ses propres soumissions.
# Si la colonne enquêteur est absente, enquêteur/superviseur ne voient aucune donnée (sécurité).
filter_data_by_role <- function(data, user_info, users_db) {
  if (is.null(data) || nrow(data) == 0 || is.null(user_info)) {
    return(data)
  }
  
  role <- trimws(tolower(as.character(user_info$role[1])))
  if (is.na(role) || nchar(role) == 0) role <- ""
  
  # Administrateur : toutes les soumissions, aucun filtre
  if (role == "administrateur") {
    return(data)
  }
  
  # Identifier la colonne enquêteur (id_enqueteur, enqueteur, _submitted_by KOBO, etc.)
  enq_col <- get_enqueteur_column(data)
  if (is.null(enq_col)) {
    # Sécurité : sans colonne enquêteur, enquêteur / superviseur / contrôleur ne voient aucune donnée
    return(data[integer(0), , drop = FALSE])
  }
  
  # Comparaison insensible à la casse et aux espaces (données KOBO = code ou nom enquêteur)
  vals <- as.character(data[[enq_col]])
  vals_norm <- trimws(tolower(vals))

  # Même approche pour les 3 rôles : identifiants acceptés = code(s) + variantes nom/prénom (données KOBO = code ou libellé)
  if (role == "superviseur") {
    agents <- get_agents_for_supervisor(user_info$code, users_db)
    identifiers <- agent_identifiers_for_match(agents, users_db)
  } else if (role == "controleur") {
    agents <- get_agents_for_controleur(user_info$code, users_db)
    identifiers <- agent_identifiers_for_match(agents, users_db)
  } else if (role == "enqueteur") {
    # Un seul "agent" = l'enquêteur connecté (même logique que superviseur avec 1 code)
    identifiers <- agent_identifiers_for_match(c(as.character(user_info$code[1])), users_db)
  } else {
    identifiers <- character(0)
  }

  if (length(identifiers) > 0) {
    keep <- vals_norm %in% identifiers
    keep[is.na(keep)] <- FALSE
    data <- data[keep, , drop = FALSE]
  }

  return(data)
}

# --- Obtenir le label du rôle pour l'affichage ---
get_role_label <- function(role) {
  switch(role,
    "administrateur" = "Administrateur",
    "superviseur"    = "Superviseur",
    "controleur"     = "Contrôleur",
    "enqueteur"      = "Agent Enquêteur",
    role
  )
}

# --- Obtenir l'icône du rôle ---
get_role_icon <- function(role) {
  switch(role,
    "administrateur" = "user-shield",
    "superviseur"    = "user-tie",
    "controleur"     = "user-check",
    "enqueteur"      = "user",
    "user"
  )
}

# --- Obtenir la couleur du badge du rôle ---
get_role_color <- function(role) {
  switch(role,
    "administrateur" = "#E74C3C",
    "superviseur"    = "#F39C12",
    "controleur"     = "#9B59B6",
    "enqueteur"      = "#3498DB",
    "#95A5A6"
  )
}
