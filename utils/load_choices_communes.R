# ============================================================
# Chargement des choix Communes (feuille choices du XLS)
# list_name=commune, name=code, label=libellé, filter=code département (3 chiffres)
# ============================================================

# Construit CHOICES_COMMUNE (code -> libellé) et COMMUNE_TO_DEPARTEMENT (code -> département)
# à partir de data/choices_communes.csv (colonnes: code, label, departement)
# ou de data/choices_communes.tsv (format: commune\tcode\t\t\tlabel\tfilter)
load_choices_communes <- function() {
  app_dir <- getwd()
  for (base in c(app_dir, Sys.getenv("SHINY_APP_DIR", ""))) {
    if (is.null(base) || nchar(base) == 0) next
    if (nchar(base) == 0) next
    c_csv <- file.path(base, "data", "choices_communes.csv")
    c_tsv <- file.path(base, "data", "choices_communes.tsv")
    if (file.exists(c_csv)) {
      df <- utils::read.csv(c_csv, stringsAsFactors = FALSE, encoding = "UTF-8")
      if (nrow(df) > 0 && all(c("code", "label", "departement") %in% names(df))) {
        CHOICES_COMMUNE <<- setNames(as.character(df$label), as.character(df$code))
        COMMUNE_TO_DEPARTEMENT <<- setNames(as.character(df$departement), as.character(df$code))
        return(TRUE)
      }
    }
    if (file.exists(c_tsv)) {
      raw <- readLines(c_tsv, encoding = "UTF-8", warn = FALSE)
      raw <- raw[nchar(trimws(raw)) > 0]
      commune_lines <- raw[grepl("^commune\t", raw)]
      if (length(commune_lines) == 0) commune_lines <- raw[startsWith(raw, "commune")]
      if (length(commune_lines) > 0) {
        parts <- strsplit(commune_lines, "\t", fixed = FALSE)
        codes <- vapply(parts, function(x) if (length(x) >= 2) x[2] else NA_character_, character(1))
        labels <- vapply(parts, function(x) if (length(x) >= 5) x[5] else NA_character_, character(1))
        depts <- vapply(parts, function(x) if (length(x) >= 6) x[6] else NA_character_, character(1))
        ok <- !is.na(codes) & nzchar(trimws(codes))
        if (any(ok)) {
          df <- data.frame(code = codes[ok], label = labels[ok], departement = depts[ok], stringsAsFactors = FALSE)
          dir.create(file.path(base, "data"), showWarnings = FALSE)
          utils::write.csv(df, file.path(base, "data", "choices_communes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
          CHOICES_COMMUNE <<- setNames(as.character(df$label), as.character(df$code))
          COMMUNE_TO_DEPARTEMENT <<- setNames(as.character(df$departement), as.character(df$code))
          return(TRUE)
        }
      }
    }
  }
  CHOICES_COMMUNE <<- character(0)
  COMMUNE_TO_DEPARTEMENT <<- character(0)
  FALSE
}
