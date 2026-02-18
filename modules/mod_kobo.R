# ============================================================
# Module : Connexion & Récupération KOBO Toolbox (KOBO Collect)
# API v2 : authentification par token, assets, export des données
#
# Alternative : package KoboconnectR (connexion par login/mot de passe)
#   install.packages("KoboconnectR")
#   library(KoboconnectR)
#   get_kobo_token(url = "kf.kobotoolbox.org", uname = "...", pwd = "...")
#   kobotools_api(url = url, uname = uname, pwd = pwd)           # liste des formulaires / asset id
#   kobo_df_download(url, uname, pwd, assetid = "...")          # import direct en data.frame
# Les fonctions *_pwd ci-dessous encapsulent KoboconnectR si le package est installé.
# Nom du package en variable pour ne pas être détecté comme dépendance obligatoire au déploiement.
# ============================================================

`%||%` <- function(x, y) if (is.null(x) || (is.character(x) && nchar(x) == 0)) y else x

PKG_KOBO <- "KoboconnectR"

# --- Vérifier si KoboconnectR est disponible (optionnel : connexion login/mot de passe) ---
has_koboconnectr <- function() {
  requireNamespace(PKG_KOBO, quietly = TRUE)
}

# --- Tester la connexion KOBO Toolbox ---
test_kobo_connection <- function(base_url, token) {
  tryCatch({
    url <- paste0(gsub("/$", "", base_url), "/api/v2/assets/?limit=1")
    response <- httr::GET(
      url,
      httr::add_headers(Authorization = paste("Token", token)),
      httr::timeout(15)
    )
    code <- httr::status_code(response)
    if (code == 200) {
      return(list(
        success = TRUE,
        message = "Connexion réussie à KOBO Toolbox."
      ))
    } else if (code == 401) {
      return(list(
        success = FALSE,
        message = "Erreur 401 : Token API invalide. Vérifiez votre clé dans Paramètres du compte > Sécurité."
      ))
    } else {
      return(list(
        success = FALSE,
        message = paste0("Erreur HTTP ", code, " : Vérifiez l'URL du serveur KOBO.")
      ))
    }
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur de connexion : ", e$message)))
  })
}

# --- Lister les projets/formulaires (assets) KOBO ---
list_kobo_assets <- function(base_url, token) {
  tryCatch({
    base_url <- gsub("/$", "", base_url)
    all_assets <- list()
    next_url <- paste0(base_url, "/api/v2/assets/?limit=40")
    while (!is.null(next_url)) {
      response <- httr::GET(
        next_url,
        httr::add_headers(Authorization = paste("Token", token)),
        httr::timeout(20)
      )
      if (httr::status_code(response) != 200) {
        return(list(success = FALSE, message = paste0("Erreur HTTP ", httr::status_code(response))))
      }
      body <- jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"))
      results <- body$results
      if (is.null(results) || length(results) == 0) break
      all_assets <- c(all_assets, list(results))
      next_url <- body[["next"]]
      if (is.null(next_url)) break
    }
    if (length(all_assets) == 0) {
      return(list(success = TRUE, assets = data.frame(uid = character(), name = character(), asset_type = character(), stringsAsFactors = FALSE)))
    }
    pieces <- lapply(all_assets, function(x) {
      if (is.data.frame(x)) {
        x <- x[, intersect(names(x), c("uid", "name", "asset_type")), drop = FALSE]
        for (col in c("uid", "name", "asset_type")) if (!col %in% names(x)) x[[col]] <- NA
        return(x[, c("uid", "name", "asset_type")])
      }
      if (is.list(x) && length(x) > 0) {
        data.frame(uid = x$uid %||% NA_character_, name = x$name %||% x$uid %||% NA_character_, asset_type = x$asset_type %||% "survey", stringsAsFactors = FALSE)
      } else NULL
    })
    pieces <- pieces[!sapply(pieces, is.null)]
    if (length(pieces) == 0) return(list(success = TRUE, assets = data.frame(uid = character(), name = character(), asset_type = character(), stringsAsFactors = FALSE)))
    df <- do.call(rbind, pieces)
    if (is.null(df) || nrow(df) == 0) return(list(success = TRUE, assets = data.frame(uid = character(), name = character(), asset_type = character(), stringsAsFactors = FALSE)))
    df$uid <- as.character(df$uid)
    df$name <- as.character(df$name)
    return(list(success = TRUE, assets = df))
  }, error = function(e) {
    return(list(success = FALSE, message = e$message))
  })
}

# ============================================================
# Connexion par identifiant / mot de passe (KoboconnectR)
# Utiliser url (ex: "kf.kobotoolbox.org"), username, password.
# ============================================================

# --- Tester la connexion KOBO via KoboconnectR (get_kobo_token) ---
test_kobo_connection_pwd <- function(url, username, password) {
  if (!has_koboconnectr()) {
    return(list(
      success = FALSE,
      message = paste0("Package ", PKG_KOBO, " requis. install.packages(\"", PKG_KOBO, "\") puis library(", PKG_KOBO, ").")
    ))
  }
  tryCatch({
    get_kobo_token_fn <- get("get_kobo_token", asNamespace(PKG_KOBO))
    token <- get_kobo_token_fn(url = url, uname = username, pwd = password)
    if (is.null(token) || (is.list(token) && is.null(token$token))) {
      return(list(success = FALSE, message = "Token KOBO introuvable. Vérifiez l'URL, le nom d'utilisateur et le mot de passe."))
    }
    return(list(success = TRUE, message = "Connexion réussie à KOBO Toolbox (KoboconnectR)."))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur de connexion : ", e$message)))
  })
}

# --- Lister les formulaires (assets) via KoboconnectR (kobotools_api) ---
list_kobo_assets_pwd <- function(url, username, password) {
  if (!has_koboconnectr()) {
    return(list(
      success = FALSE,
      message = paste0("Package ", PKG_KOBO, " requis. install.packages(\"", PKG_KOBO, "\")."),
      assets = NULL
    ))
  }
  tryCatch({
    kobotools_api_fn <- get("kobotools_api", asNamespace(PKG_KOBO))
    api_result <- kobotools_api_fn(
      url = url, uname = username, pwd = password, simplified = TRUE
    )
    if (is.null(api_result) || !is.data.frame(api_result) || nrow(api_result) == 0) {
      return(list(
        success = TRUE,
        assets = data.frame(uid = character(), name = character(), asset_type = character(), stringsAsFactors = FALSE)
      ))
    }
    # Adapter les noms de colonnes KoboconnectR -> uid, name (compatibilité avec l'app)
    df <- api_result
    if ("asset" %in% names(df)) df$uid <- as.character(df$asset)
    else if ("uid" %in% names(df)) df$uid <- as.character(df$uid)
    else df$uid <- as.character(seq_len(nrow(df)))
    if (!"name" %in% names(df)) {
      if ("title" %in% names(df)) df$name <- as.character(df$title)
      else df$name <- df$uid
    }
    if (!"asset_type" %in% names(df)) df$asset_type <- "survey"
    df <- df[, intersect(names(df), c("uid", "name", "asset_type"))]
    for (col in c("uid", "name", "asset_type")) if (!col %in% names(df)) df[[col]] <- NA_character_
    return(list(success = TRUE, assets = df[, c("uid", "name", "asset_type")]))
  }, error = function(e) {
    return(list(success = FALSE, message = e$message, assets = NULL))
  })
}

# --- Récupérer les données KOBO via KoboconnectR (kobo_df_download) ---
fetch_kobo_data_pwd <- function(url, username, password, asset_id) {
  if (!has_koboconnectr()) {
    return(list(
      success = FALSE,
      message = paste0("Package ", PKG_KOBO, " requis. install.packages(\"", PKG_KOBO, "\").")
    ))
  }
  if (is.null(asset_id) || nchar(asset_id) == 0) {
    return(list(success = FALSE, message = "Asset ID (formulaire) manquant."))
  }
  tryCatch({
    kobo_df_download_fn <- get("kobo_df_download", asNamespace(PKG_KOBO))
    dt <- kobo_df_download_fn(
      url = url, uname = username, pwd = password, assetid = asset_id
    )
    if (is.null(dt) || !is.data.frame(dt)) {
      return(list(success = FALSE, message = "Aucune donnée renvoyée par KoboconnectR."))
    }
    if (nrow(dt) == 0) {
      return(list(
        success = TRUE,
        main_data = dt,
        repeat_data = NULL,
        flat_data = dt,
        message = "Formulaire KOBO chargé : 0 enregistrement."
      ))
    }
    main_data <- normalize_kobo_columns(as.data.frame(dt))
    flat_data <- flatten_kobo_data(main_data, NULL)
    if (is.null(flat_data)) flat_data <- main_data
    main_data <- ensure_unique_names(main_data)
    flat_data <- ensure_unique_names(flat_data)
    return(list(
      success = TRUE,
      main_data = main_data,
      repeat_data = NULL,
      flat_data = flat_data,
      message = paste0("Données KOBO chargées via KoboconnectR : ", nrow(main_data), " enregistrement(s).")
    ))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur KoboconnectR : ", e$message)))
  })
}

# --- Export synchrone : récupérer l'URL de téléchargement depuis export-settings ---
# Utilise GET /api/v2/assets/{uid}/export-settings/ (pas de POST exports, évite l'erreur 400).
# Nécessite qu'un "export nommé" existe côté KOBO (DATA > Téléchargements > Enregistrer la sélection sous...).
get_sync_export_url <- function(base_url, token, asset_uid, prefer_xlsx = TRUE) {
  base_url <- gsub("/$", "", base_url)
  url <- paste0(base_url, "/api/v2/assets/", asset_uid, "/export-settings/")
  tryCatch({
    resp <- httr::GET(
      url,
      httr::add_headers(Authorization = paste("Token", token)),
      httr::timeout(15)
    )
    if (httr::status_code(resp) != 200) return(list(success = FALSE, download_url = NULL))
    body <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyDataFrame = FALSE)
    results <- body$results
    if (is.null(results) || length(results) == 0) return(list(success = FALSE, download_url = NULL))
    for (item in results) {
      url_xlsx <- as.character(item$data_url_xlsx %||% "")
      url_csv  <- as.character(item$data_url_csv %||% "")
      if (prefer_xlsx && nchar(url_xlsx) > 0) return(list(success = TRUE, download_url = url_xlsx))
      if (nchar(url_csv) > 0) return(list(success = TRUE, download_url = url_csv))
      if (nchar(url_xlsx) > 0) return(list(success = TRUE, download_url = url_xlsx))
    }
    return(list(success = FALSE, download_url = NULL))
  }, error = function(e) list(success = FALSE, download_url = NULL))
}

# --- Créer un export et attendre qu'il soit prêt (POST /exports/ — peut renvoyer 400 sur certaines instances) ---
# L'API KOBO exige tous les champs : type, fields_from_all_versions, group_sep,
# hierarchy_in_labels, lang, multiple_select.
create_and_wait_kobo_export <- function(base_url, token, asset_uid, export_type = "xls") {
  base_url <- gsub("/$", "", base_url)
  create_url <- paste0(base_url, "/api/v2/assets/", asset_uid, "/exports/")
  # Payload complet requis par l'API KOBO v2 (toutes les clés obligatoires).
  # Essai 1 : JSON brut à la racine (format explicite) ; essai 2 : export_settings ; essai 3 : liste R + encode json.
  payload_inner <- list(
    type = export_type,
    fields_from_all_versions = FALSE,
    group_sep = "/",
    hierarchy_in_labels = FALSE,
    lang = "_default",
    multiple_select = "both"
  )
  create_resp <- NULL
  # 1) Body à la racine, JSON brut (évite tout souci de sérialisation R)
  body_raw <- jsonlite::toJSON(payload_inner, auto_unbox = TRUE, null = "null")
  create_resp <- httr::POST(
    create_url,
    httr::add_headers(
      Authorization = paste("Token", token),
      "Accept" = "application/json",
      "Content-Type" = "application/json"
    ),
    body = charToRaw(body_raw),
    encode = "raw",
    httr::timeout(30)
  )
  if (!httr::status_code(create_resp) %in% c(200, 201)) {
    # 2) Clés dans export_settings
    body_wrapped <- list(export_settings = payload_inner)
    create_resp <- httr::POST(
      create_url,
      httr::add_headers(Authorization = paste("Token", token), "Accept" = "application/json"),
      body = body_wrapped,
      encode = "json",
      httr::timeout(30)
    )
  }
  if (!httr::status_code(create_resp) %in% c(200, 201)) {
    # 3) À la racine via encode = "json"
    create_resp <- httr::POST(
      create_url,
      httr::add_headers(Authorization = paste("Token", token), "Accept" = "application/json"),
      body = payload_inner,
      encode = "json",
      httr::timeout(30)
    )
  }
  if (!httr::status_code(create_resp) %in% c(200, 201)) {
    resp_text <- httr::content(create_resp, as = "text", encoding = "UTF-8")
    err_detail <- tryCatch({
      j <- jsonlite::fromJSON(resp_text)
      j$data %||% j$detail %||% j$message %||% j$error %||% resp_text
    }, error = function(e) resp_text)
    if (is.list(err_detail)) err_detail <- jsonlite::toJSON(err_detail, auto_unbox = TRUE)
    err_msg <- paste(err_detail, collapse = " ")
    last_err <- paste0("Création export échouée : ", httr::status_code(create_resp),
                       if (nchar(err_msg) > 0) paste0(" — ", err_msg) else "")
    return(list(success = FALSE, message = last_err))
  }
  create_body <- tryCatch(
    jsonlite::fromJSON(httr::content(create_resp, as = "text", encoding = "UTF-8")),
    error = function(e) list(uid = NULL)
  )
  export_uid <- create_body$uid
  if (is.null(export_uid)) export_uid <- create_body$uid
  if (is.null(export_uid)) {
    return(list(success = FALSE, message = "Création export : réponse KOBO sans uid."))
  }
  status_url <- paste0(base_url, "/api/v2/assets/", asset_uid, "/exports/", export_uid, "/")
  for (i in 1:60) {
    Sys.sleep(2)
    status_resp <- httr::GET(
      status_url,
      httr::add_headers(Authorization = paste("Token", token)),
      httr::timeout(15)
    )
    if (httr::status_code(status_resp) != 200) next
    status_body <- jsonlite::fromJSON(httr::content(status_resp, as = "text", encoding = "UTF-8"))
    st <- status_body$status %||% status_body$export_status
    if (!is.null(st) && tolower(st) %in% c("complete", "completed", "success")) {
      download_url <- status_body$result %||% status_body$download_url %||% status_body$file
      if (is.null(download_url) && !is.null(status_body$url)) download_url <- status_body$url
      return(list(success = TRUE, download_url = download_url, export_body = status_body))
    }
    if (!is.null(st) && tolower(st) %in% c("error", "failed")) {
      return(list(success = FALSE, message = "L'export a échoué côté KOBO."))
    }
  }
  return(list(success = FALSE, message = "Délai d'attente de l'export dépassé."))
}

# --- Télécharger l'export et renvoyer des data.frames (feuilles principales + repeat) ---
download_kobo_export <- function(base_url, token, download_url) {
  if (is.null(download_url) || nchar(download_url) == 0) {
    return(list(success = FALSE, message = "URL de téléchargement manquante."))
  }
  tryCatch({
    base_url <- gsub("/$", "", base_url)
    full_url <- if (grepl("^https?://", download_url)) download_url else paste0(base_url, download_url)
    tmp_path <- tempfile(fileext = ".xlsx")
    tmp <- httr::GET(
      full_url,
      httr::add_headers(Authorization = paste("Token", token)),
      httr::write_disk(tmp_path, overwrite = TRUE),
      httr::timeout(120)
    )
    if (httr::status_code(tmp) != 200) {
      unlink(tmp_path, force = TRUE)
      return(list(success = FALSE, message = paste0("Téléchargement échoué : ", httr::status_code(tmp))))
    }
    if (!file.exists(tmp_path) || file.info(tmp_path)$size == 0) {
      unlink(tmp_path, force = TRUE)
      return(list(success = FALSE, message = "Fichier export vide."))
    }
    sheets <- tryCatch(openxlsx::getSheetNames(tmp_path), error = function(e) character(0))
    data_list <- list()
    for (s in sheets) {
      tbl <- tryCatch(
        openxlsx::read.xlsx(tmp_path, sheet = s, check.names = FALSE),
        error = function(e) NULL
      )
      if (!is.null(tbl) && nrow(tbl) > 0) data_list[[s]] <- tbl
    }
    if (length(data_list) == 0) {
      tryCatch({
        tbl <- data.table::fread(tmp_path, encoding = "UTF-8")
        if (!is.null(tbl) && nrow(tbl) > 0) data_list[["data"]] <- as.data.frame(tbl)
      }, error = function(e) NULL)
    }
    tryCatch(unlink(tmp_path, force = TRUE), error = function(e) NULL)
    if (length(data_list) == 0) return(list(success = FALSE, message = "Aucune donnée dans l'export."))
    return(list(success = TRUE, data_list = data_list))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur téléchargement : ", e$message)))
  })
}

# --- Normaliser les noms de colonnes KOBO vers le format XLS (feuille survey, colonne "name") ---
# 1) Enlever préfixes de groupes (Section_A/region -> region)
# 2) Si l'export a utilisé les libellés au lieu des "name", renommer vers le nom XLS (EXPORT_LABEL_TO_XLS_NAME)
normalize_kobo_columns <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  # Enlever préfixes de groupes (séparateurs . ou / dans KOBO/ODK) -> IG8, region, a06a_raison_sociale...
  names(df) <- gsub("^.*[/.]", "", names(df))
  # Nettoyer espaces / BOM éventuels dans les noms de colonnes
  names(df) <- trimws(gsub("^\ufeff", "", names(df)))
  # Aligner sur le XLS : renommer les colonnes libellés (export) vers le "name" du formulaire
  if (exists("EXPORT_LABEL_TO_XLS_NAME") && length(EXPORT_LABEL_TO_XLS_NAME) > 0) {
    nms <- names(df)
    for (lab in names(EXPORT_LABEL_TO_XLS_NAME)) {
      target <- EXPORT_LABEL_TO_XLS_NAME[[lab]]
      # Correspondance exacte ou après trim
      idx <- which(trimws(nms) == trimws(lab))
      if (length(idx) > 0 && !(target %in% nms)) nms[idx[1]] <- target
    }
    names(df) <- nms
  }
  if ("_id" %in% names(df)) df$id <- df$`_id`
  if ("_uuid" %in% names(df) && !"id" %in% names(df)) df$id <- df$`_uuid`
  # Temps de soumission : _submission_time (KOBO) ou id3_date (questionnaire)
  if ("_submission_time" %in% names(df)) {
    df$submission_time <- df$`_submission_time`
    df$submission_date <- tryCatch(as.Date(df$`_submission_time`), error = function(e) NULL)
    if (is.null(df$submission_date)) df$submission_date <- df$`_submission_time`
  } else if ("id3_date" %in% names(df)) {
    df$submission_date <- tryCatch(as.Date(df$id3_date), error = function(e) df$id3_date)
  }
  # Enquêteur : priorité nom_enqueteuR (champ calculé pulldata du formulaire), puis nom_enqueteur, puis IG8
  # Formulaire XLS : calculate nom_enqueteuR = pulldata('Enqueteur22','nom_enqueteur','code_enqueteur',${IG8})
  nms_low <- tolower(names(df))
  if ("nom_enqueteuR" %in% names(df)) {
    df$enqueteur <- as.character(df$nom_enqueteuR)
  } else {
    idx_nom <- which(nms_low == "nom_enqueteur")
    if (length(idx_nom) > 0) {
      df$enqueteur <- as.character(df[[names(df)[idx_nom[1]]]])
    } else {
      idx_alt <- which(grepl("nom", nms_low, fixed = TRUE) & grepl("enqueteur", nms_low, fixed = TRUE))
      if (length(idx_alt) > 0) df$enqueteur <- as.character(df[[names(df)[idx_alt[1]]]])
    }
  }
  if (!"enqueteur" %in% names(df)) {
    if ("IG8" %in% names(df)) {
      df$enqueteur <- df$IG8
    } else if ("code_enqueteur" %in% names(df)) {
      df$enqueteur <- df$code_enqueteur
    } else if ("id_enqueteur" %in% names(df)) {
      df$enqueteur <- df$id_enqueteur
    } else if ("_submitted_by" %in% names(df)) {
      df$enqueteur <- df$`_submitted_by`
    }
  } else if (sum(!is.na(df$enqueteur) & nzchar(trimws(as.character(df$enqueteur)))) == 0) {
    # Colonne enqueteur existe mais vide -> remplir depuis IG8, etc.
    if ("IG8" %in% names(df)) df$enqueteur <- df$IG8
    else if ("code_enqueteur" %in% names(df)) df$enqueteur <- df$code_enqueteur
    else if ("id_enqueteur" %in% names(df)) df$enqueteur <- df$id_enqueteur
    else if ("_submitted_by" %in% names(df)) df$enqueteur <- df$`_submitted_by`
  }
  # Région : si questionnaire exporte "zone" mais pas "region", remplir region pour filtres
  if ("zone" %in% names(df) && !"region" %in% names(df)) df$region <- as.character(df$zone)
  # Milieu (liste milieu : urbain, rural) — a04_milieu -> milieu pour les filtres
  if ("a04_milieu" %in% names(df) && !"milieu" %in% names(df)) df$milieu <- df$a04_milieu
  # Commune (questionnaire a03_commune) -> commune pour les filtres Monitoring / Carto
  if ("a03_commune" %in% names(df) && !"commune" %in% names(df)) df$commune <- as.character(df$a03_commune)
  # Département : normaliser en caractères pour cohérence filtres (colonnes déjà attendues par QUESTIONNAIRE_COLS)
  if ("departement" %in% names(df)) df$departement <- as.character(df$departement)
  # Durée d'entretien : start + end -> duree_minutes pour QC / paradata (noms start/end ou start_time/end_time, _start_/_end_)
  start_col <- intersect(names(df), c("start", "start_time", "_start_", "Start", "START"))[1]
  end_col   <- intersect(names(df), c("end", "end_time", "_end_", "End", "END"))[1]
  if (!"duree_minutes" %in% names(df) && !"duration" %in% names(df) && !is.null(start_col) && !is.null(end_col)) {
    parse_opt <- function(x) {
      x <- as.character(x)
      out <- as.POSIXct(NA_character_)
      for (fmt in c(
          "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%dT%H:%M",
          "%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%d/%m/%Y %H:%M:%S", "%d/%m/%Y %H:%M",
          "%H:%M:%S", "%H:%M"
      )) {
        suppressWarnings(v <- as.POSIXct(x, format = fmt, tz = "UTC"))
        if (any(!is.na(v))) { out <- v; break }
      }
      out
    }
    start_t <- parse_opt(df[[start_col]])
    end_t   <- parse_opt(df[[end_col]])
    if (any(!is.na(start_t)) || any(!is.na(end_t))) {
      df$duree_minutes <- as.numeric(difftime(end_t, start_t, units = "mins"))
      df$duree_minutes[df$duree_minutes < 0 | !is.finite(df$duree_minutes)] <- NA_real_
    }
  }
  # GPS : KOBO exporte gps_boutique_latitude/longitude ou BOUTIQUE)_LATITUDE/LONGITUDE -> latitude/longitude pour la carto
  nms <- names(df)
  nms_low <- tolower(nms)
  if (!"latitude" %in% names(df)) {
    lat_cand <- intersect(nms, c("gps_boutique_latitude", "gps_boutique_Latitude", "latitude", "lat", "gps_latitude", "location_latitude", "boutique)_latitude", "BOUTIQUE)_LATITUDE"))
    if (length(lat_cand) == 0) {
      idx <- grep("latitude", nms_low, fixed = TRUE)
      if (length(idx) > 0) lat_cand <- nms[idx[1]]
    }
    if (length(lat_cand) > 0) df$latitude <- as.numeric(df[[lat_cand[1]]])
  }
  if (!"longitude" %in% names(df)) {
    lon_cand <- intersect(nms, c("gps_boutique_longitude", "gps_boutique_Longitude", "longitude", "lon", "lng", "gps_longitude", "location_longitude", "boutique)_longitude", "BOUTIQUE)_LONGITUDE"))
    if (length(lon_cand) == 0) {
      idx <- grep("longitude", nms_low, fixed = TRUE)
      if (length(idx) > 0) lon_cand <- nms[idx[1]]
    }
    if (length(lon_cand) > 0) df$longitude <- as.numeric(df[[lon_cand[1]]])
  }
  return(df)
}

# --- Récupérer les données KOBO (export synchrone prioritaire, sinon POST export) ---
fetch_kobo_data <- function(base_url, token, asset_uid) {
  tryCatch({
    # 1) Priorité : export synchrone (GET export-settings) — évite l'erreur 400 du POST exports
    export_step <- get_sync_export_url(base_url, token, asset_uid, prefer_xlsx = TRUE)
    if (!export_step$success || is.null(export_step$download_url)) {
      # 2) Fallback : créer un export via POST (peut échouer avec 400 sur certaines instances)
      export_step <- create_and_wait_kobo_export(base_url, token, asset_uid, export_type = "xls")
      if (!export_step$success) {
        if (grepl("400", export_step$message, fixed = TRUE)) {
          export_step <- create_and_wait_kobo_export(base_url, token, asset_uid, export_type = "csv")
        }
        if (!export_step$success) {
          return(list(
            success = FALSE,
            message = paste0(
              export_step$message,
              " Astuce : dans KOBO Toolbox, allez dans DONNÉES > Téléchargements > Options avancées > ",
              "« Enregistrer la sélection sous... » pour créer un export nommé, puis réessayez."
            )
          ))
        }
      }
    }
    download_url <- export_step$download_url
    if (is.null(download_url) && !is.null(export_step$export_body)) {
      export_body <- export_step$export_body
      if (!is.null(export_body$result) && is.character(export_body$result)) download_url <- export_body$result
      else if (!is.null(export_body$url)) download_url <- export_body$url
    }
    if (is.null(download_url) || nchar(download_url) == 0) {
      return(list(success = FALSE, message = "URL de téléchargement introuvable. Créez un export nommé dans KOBO (DONNÉES > Téléchargements)."))
    }
    dl <- download_kobo_export(base_url, token, download_url)
    if (!dl$success) return(dl)
    data_list <- dl$data_list
    if (length(data_list) == 0) return(list(success = FALSE, message = "Aucune feuille dans l'export."))
    main_sheet <- data_list[[1]]
    if (is.null(main_sheet)) main_sheet <- as.data.frame(data_list[1])
    main_data <- normalize_kobo_columns(as.data.frame(main_sheet))
    repeat_data <- NULL
    if (length(data_list) > 1) {
      repeat_data <- as.data.frame(data_list[[2]])
      repeat_data <- normalize_kobo_columns(repeat_data)
    }
    flat_data <- flatten_kobo_data(main_data, repeat_data)
    if (is.null(flat_data)) flat_data <- main_data
    main_data <- ensure_unique_names(main_data)
    if (!is.null(repeat_data)) repeat_data <- ensure_unique_names(repeat_data)
    flat_data <- ensure_unique_names(flat_data)
    return(list(
      success = TRUE,
      main_data = main_data,
      repeat_data = repeat_data,
      flat_data = flat_data,
      message = paste0(
        "Données KOBO chargées : ", nrow(main_data), " soumission(s), ",
        ifelse(!is.null(repeat_data), nrow(repeat_data), 0), " ligne(s) groupe répété."
      )
    ))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur : ", e$message)))
  })
}

# --- Aplatir données KOBO (main + repeat) ---
flatten_kobo_data <- function(main_data, repeat_data = NULL) {
  if (is.null(main_data) || nrow(main_data) == 0) return(NULL)
  main_data <- normalize_kobo_columns(main_data)
  if (!is.null(repeat_data) && nrow(repeat_data) > 0) {
    repeat_data <- normalize_kobo_columns(repeat_data)
    key_col <- intersect(
      c("id", "_id", "_uuid", "_parent_index", "KEY", "PARENT_KEY", "id", "_index"),
      c(names(main_data), names(repeat_data))
    )
    if (length(key_col) > 0) {
      by_main <- key_col[1]
      if (!by_main %in% names(main_data)) by_main <- "id"
      if (by_main %in% names(repeat_data)) {
        result <- tryCatch(
          dplyr::left_join(main_data, repeat_data, by = by_main, suffix = c("", "_rep")),
          error = function(e) main_data
        )
        return(result)
      }
    }
  }
  main_data
}

# --- Générer des données de démonstration (inchangé par rapport à la structure existante) ---
generate_demo_data <- function(n = 120) {
  set.seed(42)
  milieux <- c("Urbain", "Rural")
  types <- c("Détaillant", "Grossiste", "Importateur", "Exportateur")
  enqueteurs <- paste0("Agent_", sprintf("%02d", 1:8))
  produits <- c("Riz", "Sucre", "Huile", "Farine", "Lait", "Café", "Thé",
                "Tomate", "Oignon", "Pomme de terre", "Ciment", "Fer",
                "Bois", "Tissu", "Savon", "Sel")
  unites <- c("Kg", "Litre", "Sac", "Carton", "Tonne", "Pièce", "Bidon")
  fournisseurs <- c("Local", "National", "International")
  modes_transport <- c("Routier", "Maritime", "Ferroviaire", "Aérien")
  statuts <- c("submitted", "approved", "rejected")
  base_lat <- 14.6928
  base_lon <- -17.4467
  dates_collecte <- seq(Sys.Date() - 45, Sys.Date(), by = "day")
  geo_indices <- sample(1:nrow(GEO_ADMIN), n, replace = TRUE)
  assigned_regions      <- GEO_ADMIN$region[geo_indices]
  assigned_departements <- GEO_ADMIN$departement[geo_indices]
  assigned_communes     <- GEO_ADMIN$commune[geo_indices]
  main_df <- data.frame(
    id                = paste0("interview-", sprintf("%08x", 1:n)),
    submission_date   = sample(dates_collecte, n, replace = TRUE),
    nom_commercant    = paste0("Commerçant_", sprintf("%03d", 1:n)),
    type_commercant   = sample(types, n, replace = TRUE, prob = c(0.4, 0.3, 0.15, 0.15)),
    region            = assigned_regions,
    departement       = assigned_departements,
    commune           = assigned_communes,
    milieu            = sample(milieux, n, replace = TRUE, prob = c(0.6, 0.4)),
    telephone         = paste0("+221 7", sample(0:9, n, replace = TRUE), " ", sprintf("%03d", sample(100:999, n, replace = TRUE)), " ", sprintf("%02d", sample(10:99, n, replace = TRUE)), " ", sprintf("%02d", sample(10:99, n, replace = TRUE))),
    latitude          = base_lat + runif(n, -2.5, 2.5),
    longitude         = base_lon + runif(n, -1.5, 4.5),
    enqueteur         = sample(enqueteurs, n, replace = TRUE),
    heure_debut       = paste0(sprintf("%02d", sample(8:17, n, replace = TRUE)), ":", sprintf("%02d", sample(0:59, n, replace = TRUE))),
    duree_minutes     = sample(10:60, n, replace = TRUE),
    statut_interview  = sample(statuts, n, replace = TRUE, prob = c(0.7, 0.2, 0.1)),
    erreurs_count     = sample(0:5, n, replace = TRUE, prob = c(0.5, 0.2, 0.15, 0.08, 0.05, 0.02)),
    stringsAsFactors  = FALSE
  )
  main_df$date_enquete <- main_df$submission_date
  n_commandes <- round(n * 2.5)
  repeat_df <- data.frame(
    parent_id         = sample(main_df$id, n_commandes, replace = TRUE),
    produit           = sample(produits, n_commandes, replace = TRUE),
    quantite          = round(runif(n_commandes, 1, 500), 1),
    unite_achat       = sample(unites, n_commandes, replace = TRUE),
    prix_unitaire     = round(runif(n_commandes, 50, 15000), 0),
    type_fournisseur  = sample(fournisseurs, n_commandes, replace = TRUE),
    mode_facturation  = sample(modes_transport, n_commandes, replace = TRUE),
    stringsAsFactors  = FALSE
  )
  repeat_df$montant_total <- repeat_df$quantite * repeat_df$prix_unitaire
  return(list(
    main_data   = main_df,
    repeat_data = repeat_df,
    flat_data   = merge(main_df, repeat_df, by.x = "id", by.y = "parent_id", all.x = TRUE)
  ))
}
