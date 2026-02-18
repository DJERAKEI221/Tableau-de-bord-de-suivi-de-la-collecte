# ============================================================
# Module : Connexion & Récupération Survey Solutions
# Utilise le package R SurveySolutionsAPI lorsqu'il est disponible,
# sinon fallback sur appels httr/jsonlite.
# ============================================================

USE_SURVEYSOLUTIONSAPI <- requireNamespace("SurveySolutionsAPI", quietly = TRUE)
`%||%` <- function(x, y) if (is.null(x) || (is.character(x) && nchar(x) == 0)) y else x

# --- Définir les clés API pour la session (package SurveySolutionsAPI) ---
.suso_set_key <- function(url, user, password) {
  if (!USE_SURVEYSOLUTIONSAPI) return(invisible(NULL))
  tryCatch({
    SurveySolutionsAPI::suso_clear_keys()
    SurveySolutionsAPI::suso_set_key(
      gsub("/$", "", url),
      as.character(user),
      as.character(password)
    )
  }, error = function(e) NULL)
}

# --- Tester la connexion Survey Solutions ---
test_suso_connection <- function(url, user, password, workspace = "primary") {
  if (USE_SURVEYSOLUTIONSAPI) {
    tryCatch({
      .suso_set_key(url, user, password)
      resp <- SurveySolutionsAPI::suso_PwCheck(workspace = workspace)
      code <- httr::status_code(resp)
      if (code == 200) {
        return(list(
          success = TRUE,
          message = "Connexion réussie (SurveySolutionsAPI)."
        ))
      } else if (code == 401) {
        return(list(
          success = FALSE,
          message = "Erreur 401 : Identifiants invalides. Vérifiez votre utilisateur API et mot de passe."
        ))
      } else {
        return(list(
          success = FALSE,
          message = paste0("Erreur HTTP ", code, " : Vérifiez l'URL du serveur et le workspace.")
        ))
      }
    }, error = function(e) {
      return(list(success = FALSE, message = paste0("Erreur : ", e$message)))
    })
  }

  # Fallback : appels httr
  tryCatch({
    api_url <- paste0(
      gsub("/$", "", url), "/", workspace,
      "/api/v1/supervisors?limit=1"
    )
    response <- httr::GET(
      api_url,
      httr::authenticate(user, password),
      httr::timeout(15)
    )
    if (httr::status_code(response) == 200) {
      body <- jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"))
      total <- if (!is.null(body$TotalCount)) body$TotalCount else "?"
      return(list(success = TRUE, message = paste0("Connexion réussie ! ", total, " superviseur(s) sur le serveur.")))
    } else if (httr::status_code(response) == 401) {
      return(list(success = FALSE, message = "Erreur 401 : Identifiants invalides. Vérifiez votre utilisateur API et mot de passe."))
    } else {
      return(list(success = FALSE, message = paste0("Erreur HTTP ", httr::status_code(response), " : Vérifiez l'URL du serveur et le workspace.")))
    }
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur de connexion : ", e$message)))
  })
}

# --- Lister les questionnaires disponibles ---
list_suso_questionnaires <- function(url, user, password, workspace = "primary") {
  if (USE_SURVEYSOLUTIONSAPI) {
    tryCatch({
      .suso_set_key(url, user, password)
      qlist <- SurveySolutionsAPI::suso_getQuestDetails(
        workspace = workspace,
        operation.type = "list"
      )
      if (is.null(qlist) || (is.character(qlist) && qlist == "No data available") ||
          (is.data.frame(qlist) && nrow(qlist) == 0)) {
        return(list(success = TRUE, questionnaires = data.frame()))
      }
      qdf <- as.data.frame(qlist)
      if (!"Title" %in% names(qdf) && "QuestionnaireId" %in% names(qdf)) {
        qdf$Title <- paste0("Questionnaire ", qdf$QuestionnaireId)
      }
      if (!"QuestionnaireId" %in% names(qdf) && "quid" %in% names(qdf)) {
        qdf$QuestionnaireId <- qdf$quid
      }
      return(list(success = TRUE, questionnaires = qdf))
    }, error = function(e) {
      return(list(success = FALSE, message = e$message))
    })
  }

  tryCatch({
    api_url <- paste0(gsub("/$", "", url), "/", workspace, "/api/v1/questionnaires?limit=40")
    response <- httr::GET(api_url, httr::authenticate(user, password), httr::timeout(15))
    if (httr::status_code(response) == 200) {
      body <- jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"))
      if (!is.null(body$Questionnaires) && length(body$Questionnaires) > 0) {
        return(list(success = TRUE, questionnaires = body$Questionnaires))
      }
      return(list(success = TRUE, questionnaires = data.frame()))
    }
    return(list(success = FALSE, message = paste0("Erreur HTTP ", httr::status_code(response))))
  }, error = function(e) {
    return(list(success = FALSE, message = e$message))
  })
}

# --- Récupérer les interviews d'un questionnaire ---
fetch_suso_interviews <- function(url, user, password, workspace = "primary",
                                   questionnaire_id, version) {
  if (USE_SURVEYSOLUTIONSAPI) {
    tryCatch({
      .suso_set_key(url, user, password)
      interviews <- SurveySolutionsAPI::suso_getQuestDetails(
        workspace = workspace,
        quid = questionnaire_id,
        version = as.integer(version),
        operation.type = "interviews"
      )
      if (is.null(interviews) || (is.data.frame(interviews) && nrow(interviews) == 0)) {
        return(list(success = TRUE, data = data.frame(), total = 0))
      }
      df <- as.data.frame(interviews)
      return(list(success = TRUE, data = df, total = nrow(df)))
    }, error = function(e) {
      return(list(success = FALSE, message = paste0("Erreur : ", e$message)))
    })
  }

  tryCatch({
    api_url <- paste0(
      gsub("/$", "", url), "/", workspace,
      "/api/v1/questionnaires/", questionnaire_id, "/", version, "/interviews"
    )
    all_interviews <- list()
    offset <- 1
    limit <- 100
    repeat {
      paged_url <- paste0(api_url, "?limit=", limit, "&offset=", offset)
      response <- httr::GET(paged_url, httr::authenticate(user, password), httr::timeout(30))
      if (httr::status_code(response) != 200) break
      body <- jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"))
      if (is.null(body$Interviews) || length(body$Interviews) == 0) break
      all_interviews <- c(all_interviews, list(body$Interviews))
      total <- body$TotalCount
      offset <- offset + limit
      if (offset > total) break
    }
    if (length(all_interviews) > 0) {
      interviews_df <- do.call(rbind, all_interviews)
      return(list(success = TRUE, data = interviews_df, total = nrow(interviews_df)))
    }
    return(list(success = FALSE, message = "Aucune interview trouvée."))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur : ", e$message)))
  })
}

# --- Exporter les données complètes (package suso_export ou API v2) ---
export_suso_data <- function(url, user, password, workspace = "primary",
                              questionnaire_id, version, export_type = "STATA") {
  if (USE_SURVEYSOLUTIONSAPI) {
    tryCatch({
      .suso_set_key(url, user, password)
      out <- SurveySolutionsAPI::suso_export(
        server = gsub("/$", "", url),
        apiUser = user,
        apiPass = password,
        workspace = workspace,
        questID = questionnaire_id,
        version = as.integer(version),
        workStatus = NULL,
        reloadTimeDiff = 0
      )
      if (is.null(out)) return(list(success = FALSE, message = "Export vide."))
      data_list <- list()
      if (!is.null(out$main) && length(out$main) > 0) {
        for (i in seq_along(out$main)) {
          dt <- out$main[[i]]
          if (data.table::is.data.table(dt)) {
            data_list[[paste0("main_", i)]] <- as.data.frame(dt)
          }
        }
      }
      if (!is.null(out$R1) && length(out$R1) > 0) {
        for (i in seq_along(out$R1)) {
          dt <- out$R1[[i]]
          if (data.table::is.data.table(dt)) {
            data_list[[paste0("R1_", i)]] <- as.data.frame(dt)
          }
        }
      }
      if (length(data_list) == 0) return(list(success = FALSE, message = "Aucune donnée dans l'export."))
      return(list(
        success = TRUE,
        data_list = data_list,
        message = paste0("Export réussi : ", length(data_list), " fichier(s) (SurveySolutionsAPI).")
      ))
    }, error = function(e) {
      return(list(success = FALSE, message = paste0("Erreur export : ", e$message)))
    })
  }

  tryCatch({
    base_url <- gsub("/$", "", url)
    start_url <- paste0(base_url, "/", workspace, "/api/v2/export")
    export_body <- list(ExportType = export_type, QuestionnaireId = paste0(questionnaire_id, "$", version))
    start_resp <- httr::POST(start_url, httr::authenticate(user, password), body = export_body, encode = "json", httr::timeout(30))
    job_id <- NULL
    if (httr::status_code(start_resp) %in% c(200, 201)) {
      start_body <- jsonlite::fromJSON(httr::content(start_resp, as = "text", encoding = "UTF-8"))
      job_id <- start_body$JobId
    }
    if (!is.null(job_id)) {
      status_url <- paste0(start_url, "/", job_id)
      for (i in 1:30) {
        Sys.sleep(2)
        status_resp <- httr::GET(status_url, httr::authenticate(user, password), httr::timeout(15))
        if (httr::status_code(status_resp) == 200) {
          status_body <- jsonlite::fromJSON(httr::content(status_resp, as = "text", encoding = "UTF-8"))
          if (!is.null(status_body$ExportStatus) && status_body$ExportStatus == "Completed") {
            if (!is.null(status_body$Links$Download)) {
              temp_file <- tempfile(fileext = ".zip")
              httr::GET(status_body$Links$Download, httr::authenticate(user, password), httr::write_disk(temp_file, overwrite = TRUE))
              temp_dir <- tempdir()
              unzip(temp_file, exdir = temp_dir)
              csv_files <- list.files(temp_dir, pattern = "\\.csv$|\\.tab$|\\.dta$", full.names = TRUE, recursive = TRUE)
              if (length(csv_files) > 0) {
                data_list <- lapply(csv_files, function(f) {
                  tryCatch(as.data.frame(data.table::fread(f, encoding = "UTF-8")), error = function(e) NULL)
                })
                names(data_list) <- tools::file_path_sans_ext(basename(csv_files))
                data_list <- data_list[!sapply(data_list, is.null)]
                return(list(success = TRUE, data_list = data_list, message = paste0("Export réussi : ", length(data_list), " fichier(s) chargé(s).")))
              }
            }
            break
          } else if (!is.null(status_body$ExportStatus) && status_body$ExportStatus == "Fail") {
            return(list(success = FALSE, message = "L'export a échoué côté serveur."))
          }
        }
      }
    }
    return(list(success = FALSE, message = "L'export n'a pas pu être complété dans le délai imparti."))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur : ", e$message)))
  })
}

# --- Récupérer les données (export principal + rosters, format app) ---
fetch_suso_data <- function(url, user, password, workspace = "primary",
                            questionnaire_id, version) {
  tryCatch({
    if (USE_SURVEYSOLUTIONSAPI) {
      .suso_set_key(url, user, password)
      out <- SurveySolutionsAPI::suso_export(
        server = gsub("/$", "", url),
        apiUser = user,
        apiPass = password,
        workspace = workspace,
        questID = questionnaire_id,
        version = as.integer(version),
        workStatus = NULL,
        reloadTimeDiff = 0
      )
      if (is.null(out) || (is.null(out$main) || length(out$main) == 0)) {
        interviews <- fetch_suso_interviews(url, user, password, workspace, questionnaire_id, version)
        if (!interviews$success || nrow(interviews$data) == 0) {
          return(list(success = FALSE, message = interviews$message %||% "Aucune donnée."))
        }
        main_data <- interviews$data
        if ("InterviewId" %in% names(main_data)) main_data$id <- main_data$InterviewId
        if ("ResponsibleName" %in% names(main_data)) main_data$enqueteur <- main_data$ResponsibleName
        if ("UpdatedAtUtc" %in% names(main_data)) main_data$submission_date <- as.Date(main_data$UpdatedAtUtc)
        if ("ErrorsCount" %in% names(main_data)) main_data$erreurs_count <- main_data$ErrorsCount
        if ("Status" %in% names(main_data)) main_data$statut_interview <- main_data$Status
        return(list(success = TRUE, main_data = main_data, repeat_data = NULL, flat_data = main_data, interviews = main_data, message = paste0("Interviews : ", nrow(main_data), " enregistrement(s).")))
      }
      main_dt <- out$main[[1]]
      main_data <- as.data.frame(main_dt)
      repeat_data <- NULL
      if (!is.null(out$R1) && length(out$R1) > 0) {
        repeat_data <- as.data.frame(out$R1[[1]])
      }
      flat_data <- flatten_suso_data(main_data, repeat_data)
      if (is.null(flat_data)) flat_data <- main_data
      return(list(
        success = TRUE,
        main_data = main_data,
        repeat_data = repeat_data,
        flat_data = flat_data,
        interviews = main_data,
        message = paste0("Données récupérées (SurveySolutionsAPI) : ", nrow(main_data), " soumission(s), ", ifelse(!is.null(repeat_data), nrow(repeat_data), 0), " ligne(s) roster.")
      ))
    }

    interviews <- fetch_suso_interviews(url, user, password, workspace, questionnaire_id, version)
    if (!interviews$success) return(interviews)
    main_data <- interviews$data
    if ("InterviewId" %in% names(main_data)) names(main_data)[names(main_data) == "InterviewId"] <- "id"
    if ("ResponsibleName" %in% names(main_data)) names(main_data)[names(main_data) == "ResponsibleName"] <- "enqueteur"
    if ("UpdatedAtUtc" %in% names(main_data)) main_data$submission_date <- as.Date(main_data$UpdatedAtUtc)
    if ("ErrorsCount" %in% names(main_data)) names(main_data)[names(main_data) == "ErrorsCount"] <- "erreurs_count"
    if ("Status" %in% names(main_data)) names(main_data)[names(main_data) == "Status"] <- "statut_interview"

    export_result <- tryCatch(
      export_suso_data(url, user, password, workspace, questionnaire_id, version, export_type = "Tabular"),
      error = function(e) list(success = FALSE)
    )
    if (export_result$success && length(export_result$data_list) > 0) {
      main_export <- export_result$data_list[[1]]
      repeat_data <- if (length(export_result$data_list) > 1) export_result$data_list[[2]] else NULL
      flat_data <- flatten_suso_data(main_export, repeat_data)
      return(list(
        success = TRUE,
        main_data = main_export,
        repeat_data = repeat_data,
        flat_data = flat_data,
        interviews = main_data,
        message = paste0("Données récupérées : ", nrow(main_export), " soumission(s), ", ifelse(!is.null(repeat_data), nrow(repeat_data), 0), " ligne(s) de roster.")
      ))
    }
    return(list(
      success = TRUE,
      main_data = main_data,
      repeat_data = NULL,
      flat_data = main_data,
      interviews = main_data,
      message = paste0("Interviews récupérées : ", nrow(main_data), " enregistrement(s). (Export détaillé non disponible)")
    ))
  }, error = function(e) {
    return(list(success = FALSE, message = paste0("Erreur lors de la récupération : ", e$message)))
  })
}

# --- Générer des données de démonstration ---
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
  statuts <- c("Completed", "ApprovedBySupervisor", "RejectedBySupervisor",
               "InterviewerAssigned", "ApprovedByHeadquarters")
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
    statut_interview  = sample(statuts, n, replace = TRUE, prob = c(0.45, 0.25, 0.1, 0.1, 0.1)),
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
