# ============================================================
# Découpage administratif du Sénégal
# 14 Régions -> Départements -> Communes
# Source : Référentiel administratif officiel
# ============================================================

GEO_ADMIN <- data.frame(
  region = c(
    # --- DAKAR ---
    rep("Dakar", 20),
    # --- DIOURBEL ---
    rep("Diourbel", 12),
    # --- FATICK ---
    rep("Fatick", 12),
    # --- KAFFRINE ---
    rep("Kaffrine", 10),
    # --- KAOLACK ---
    rep("Kaolack", 11),
    # --- KEDOUGOU ---
    rep("Kédougou", 8),
    # --- KOLDA ---
    rep("Kolda", 10),
    # --- LOUGA ---
    rep("Louga", 12),
    # --- MATAM ---
    rep("Matam", 10),
    # --- SAINT-LOUIS ---
    rep("Saint-Louis", 12),
    # --- SEDHIOU ---
    rep("Sédhiou", 9),
    # --- TAMBACOUNDA ---
    rep("Tambacounda", 12),
    # --- THIES ---
    rep("Thiès", 15),
    # --- ZIGUINCHOR ---
    rep("Ziguinchor", 10)
  ),
  
  departement = c(
    # DAKAR
    "Dakar", "Dakar", "Dakar", "Dakar", "Dakar",
    "Guédiawaye", "Guédiawaye", "Guédiawaye",
    "Keur Massar", "Keur Massar", "Keur Massar",
    "Pikine", "Pikine", "Pikine", "Pikine",
    "Rufisque", "Rufisque", "Rufisque", "Rufisque", "Rufisque",
    # DIOURBEL
    "Bambey", "Bambey", "Bambey", "Bambey",
    "Diourbel", "Diourbel", "Diourbel", "Diourbel",
    "Mbacké", "Mbacké", "Mbacké", "Mbacké",
    # FATICK
    "Fatick", "Fatick", "Fatick", "Fatick",
    "Foundiougne", "Foundiougne", "Foundiougne", "Foundiougne",
    "Gossas", "Gossas", "Gossas", "Gossas",
    # KAFFRINE
    "Birkilane", "Birkilane",
    "Kaffrine", "Kaffrine", "Kaffrine",
    "Koungheul", "Koungheul", "Koungheul",
    "Malem Hodar", "Malem Hodar",
    # KAOLACK
    "Guinguinéo", "Guinguinéo", "Guinguinéo",
    "Kaolack", "Kaolack", "Kaolack", "Kaolack",
    "Nioro du Rip", "Nioro du Rip", "Nioro du Rip", "Nioro du Rip",
    # KEDOUGOU
    "Kédougou", "Kédougou", "Kédougou",
    "Salemata", "Salemata",
    "Saraya", "Saraya", "Saraya",
    # KOLDA
    "Kolda", "Kolda", "Kolda", "Kolda",
    "Médina Yoro Foulah", "Médina Yoro Foulah", "Médina Yoro Foulah",
    "Vélingara", "Vélingara", "Vélingara",
    # LOUGA
    "Kébémer", "Kébémer", "Kébémer", "Kébémer",
    "Linguère", "Linguère", "Linguère", "Linguère",
    "Louga", "Louga", "Louga", "Louga",
    # MATAM
    "Kanel", "Kanel", "Kanel",
    "Matam", "Matam", "Matam", "Matam",
    "Ranérou Ferlo", "Ranérou Ferlo", "Ranérou Ferlo",
    # SAINT-LOUIS
    "Dagana", "Dagana", "Dagana", "Dagana",
    "Podor", "Podor", "Podor", "Podor",
    "Saint-Louis", "Saint-Louis", "Saint-Louis", "Saint-Louis",
    # SEDHIOU
    "Bounkiling", "Bounkiling", "Bounkiling",
    "Goudomp", "Goudomp", "Goudomp",
    "Sédhiou", "Sédhiou", "Sédhiou",
    # TAMBACOUNDA
    "Bakel", "Bakel", "Bakel",
    "Goudiry", "Goudiry", "Goudiry",
    "Koumpentoum", "Koumpentoum", "Koumpentoum",
    "Tambacounda", "Tambacounda", "Tambacounda",
    # THIES
    "Mbour", "Mbour", "Mbour", "Mbour", "Mbour",
    "Thiès", "Thiès", "Thiès", "Thiès", "Thiès",
    "Tivaouane", "Tivaouane", "Tivaouane", "Tivaouane", "Tivaouane",
    # ZIGUINCHOR
    "Bignona", "Bignona", "Bignona", "Bignona",
    "Oussouye", "Oussouye",
    "Ziguinchor", "Ziguinchor", "Ziguinchor", "Ziguinchor"
  ),
  
  commune = c(
    # DAKAR
    "Dakar-Plateau", "Médina", "Grand Dakar", "Parcelles Assainies", "Ouakam",
    "Guédiawaye", "Sam Notaire", "Wakhinane Nimzatt",
    "Keur Massar Nord", "Keur Massar Sud", "Malika",
    "Pikine Nord", "Pikine Est", "Pikine Ouest", "Dalifort",
    "Rufisque Nord", "Rufisque Est", "Rufisque Ouest", "Bargny", "Diamniadio",
    # DIOURBEL
    "Bambey", "Dinguiraye", "Lambaye", "Ngogom",
    "Diourbel", "Ndoulo", "Ndindy", "Tocky Gare",
    "Mbacké", "Touba", "Dalla Ngabou", "Ndame",
    # FATICK
    "Fatick", "Diakhao", "Fimela", "Niakhar",
    "Foundiougne", "Sokone", "Toubacouta", "Passy",
    "Gossas", "Colobane", "Mbar", "Ouadiour",
    # KAFFRINE
    "Birkilane", "Keur Mboucki",
    "Kaffrine", "Nganda", "Koungheul",
    "Koungheul", "Lour Escale", "Ida Mouride",
    "Malem Hodar", "Sagna",
    # KAOLACK
    "Guinguinéo", "Mboss", "Ndoffane",
    "Kaolack", "Kahone", "Gandiaye", "Ndiédieng",
    "Nioro du Rip", "Keur Madiabel", "Paoskoto", "Wack Ngouna",
    # KEDOUGOU
    "Kédougou", "Bandafassi", "Dindefelo",
    "Salemata", "Dar Salam",
    "Saraya", "Missirah Sirimana", "Khossanto",
    # KOLDA
    "Kolda", "Dioulacolon", "Médina El Hadj", "Saré Bidji",
    "Médina Yoro Foulah", "Pata", "Ndorna",
    "Vélingara", "Kounkané", "Pakour",
    # LOUGA
    "Kébémer", "Guéoul", "Ndande", "Sagatta",
    "Linguère", "Dahra", "Dodji", "Barkedji",
    "Louga", "Coki", "Keur Momar Sarr", "Sakal",
    # MATAM
    "Kanel", "Hamady Hounaré", "Dembancane",
    "Matam", "Ourossogui", "Thilogne", "Agnam Civol",
    "Ranérou", "Vélingara Ferlo", "Lougré Thioly",
    # SAINT-LOUIS
    "Dagana", "Richard-Toll", "Ross Béthio", "Rosso",
    "Podor", "Ndioum", "Galoya Toucouleur", "Saldé",
    "Saint-Louis", "Gandon", "Rao", "Mpal",
    # SEDHIOU
    "Bounkiling", "Diaroumé", "Bona",
    "Goudomp", "Samine", "Tanaff",
    "Sédhiou", "Marsassoum", "Djibabouya",
    # TAMBACOUNDA
    "Bakel", "Kidira", "Diawara",
    "Goudiry", "Bala", "Koulor",
    "Koumpentoum", "Malème Niani", "Bamba Thialène",
    "Tambacounda", "Missirah", "Nétéboulou",
    # THIES
    "Mbour", "Joal-Fadiouth", "Saly", "Nguékhokh", "Sindia",
    "Thiès Nord", "Thiès Est", "Thiès Ouest", "Kayar", "Pout",
    "Tivaouane", "Mékhé", "Pambal", "Mont Rolland", "Méouane",
    # ZIGUINCHOR
    "Bignona", "Diouloulou", "Thionck Essyl", "Tenghory",
    "Oussouye", "Cabrousse",
    "Ziguinchor", "Niaguis", "Adéane", "Enampore"
  ),
  
  stringsAsFactors = FALSE
)

# --- Fonction utilitaire : obtenir les départements d'une région ---
# Si CHOICES_REGION / CHOICES_DEPARTEMENT existent (modalités questionnaire), on utilise les codes (01, 011, ...).
get_departements <- function(region_code) {
  if (exists("CHOICES_DEPARTEMENT") && length(CHOICES_DEPARTEMENT) > 0) {
    dept_codes <- names(CHOICES_DEPARTEMENT)
    if (is.null(region_code) || region_code == "toutes" || region_code == "") {
      return(sort(dept_codes))
    }
    return(sort(dept_codes[substr(dept_codes, 1, 2) == as.character(region_code)]))
  }
  if (is.null(region_code) || region_code == "toutes") {
    return(sort(unique(GEO_ADMIN$departement)))
  }
  sort(unique(GEO_ADMIN$departement[GEO_ADMIN$region == region_code]))
}

# --- Fonction utilitaire : obtenir les communes d'un département ---
get_communes <- function(departement_name, region_name = NULL) {
  if (is.null(departement_name) || departement_name == "tous") {
    if (!is.null(region_name) && region_name != "toutes") {
      return(sort(unique(GEO_ADMIN$commune[GEO_ADMIN$region == region_name])))
    }
    return(sort(unique(GEO_ADMIN$commune)))
  }
  sort(unique(GEO_ADMIN$commune[GEO_ADMIN$departement == departement_name]))
}

# --- Liste des régions (codes 01, 02, ... si CHOICES_REGION existe) ---
get_regions <- function() {
  if (exists("CHOICES_REGION") && length(CHOICES_REGION) > 0) {
    return(sort(names(CHOICES_REGION)))
  }
  sort(unique(GEO_ADMIN$region))
}

# --- Libellé d'une modalité (code -> label) ---
get_choice_label <- function(code, list_name = "region") {
  if (is.na(code) || is.null(code) || as.character(code) == "") return(as.character(code))
  code <- as.character(code)
  out <- switch(list_name,
    region      = if (exists("CHOICES_REGION")) CHOICES_REGION[code] else NULL,
    departement = if (exists("CHOICES_DEPARTEMENT")) CHOICES_DEPARTEMENT[code] else NULL,
    commune     = if (exists("CHOICES_COMMUNE") && length(CHOICES_COMMUNE) > 0) CHOICES_COMMUNE[code] else NULL,
    milieu      = if (exists("CHOICES_MILIEU")) CHOICES_MILIEU[code] else NULL,
    NULL
  )
  if (length(out) > 0 && !is.na(out)) out else code
}

# --- Résoudre région : libellé (ex. Dakar) <-> code (ex. 01) pour filtres et config ---
resolve_region_code <- function(region_selected) {
  if (is.null(region_selected) || region_selected == "toutes" || !nzchar(trimws(as.character(region_selected)))) return(NULL)
  reg <- as.character(trimws(region_selected))
  if (exists("CHOICES_REGION") && length(CHOICES_REGION) > 0) {
    if (reg %in% names(CHOICES_REGION)) return(reg)
    idx <- which(tolower(as.character(CHOICES_REGION)) == tolower(reg))
    if (length(idx) > 0) return(names(CHOICES_REGION)[idx[1]])
  }
  reg
}

# --- Résoudre département : libellé (ex. DAKAR) -> code (ex. 011) pour la config communes ---
resolve_departement_code <- function(departement_selected) {
  if (is.null(departement_selected) || departement_selected == "tous" || !nzchar(trimws(as.character(departement_selected)))) return(NULL)
  dept <- as.character(trimws(departement_selected))
  if (exists("CHOICES_DEPARTEMENT") && length(CHOICES_DEPARTEMENT) > 0) {
    if (dept %in% names(CHOICES_DEPARTEMENT)) return(dept)
    idx <- which(tolower(as.character(CHOICES_DEPARTEMENT)) == tolower(dept))
    if (length(idx) > 0) return(names(CHOICES_DEPARTEMENT)[idx[1]])
  }
  dept
}

# --- Résoudre commune : libellé (ex. DAKAR-PLATEAU) <-> code (ex. 01110101) pour les filtres ---
resolve_commune_code <- function(commune_selected) {
  if (is.null(commune_selected) || commune_selected == "toutes" || !nzchar(trimws(as.character(commune_selected)))) return(NULL)
  comm <- as.character(trimws(commune_selected))
  if (exists("CHOICES_COMMUNE") && length(CHOICES_COMMUNE) > 0) {
    if (comm %in% names(CHOICES_COMMUNE)) return(comm)
    idx <- which(tolower(as.character(CHOICES_COMMUNE)) == tolower(comm))
    if (length(idx) > 0) return(names(CHOICES_COMMUNE)[idx[1]])
  }
  comm
}

# --- Communes d'un département depuis la config (feuille choices : filter = code département) ---
get_communes_by_departement_config <- function(departement_code) {
  if (!exists("COMMUNE_TO_DEPARTEMENT") || length(COMMUNE_TO_DEPARTEMENT) == 0) return(character(0))
  if (is.null(departement_code) || departement_code == "tous" || nchar(trimws(as.character(departement_code))) < 2) return(character(0))
  dept <- as.character(departement_code)
  codes <- names(COMMUNE_TO_DEPARTEMENT)[COMMUNE_TO_DEPARTEMENT == dept]
  if (length(codes) == 0) return(character(0))
  if (exists("CHOICES_COMMUNE") && length(CHOICES_COMMUNE) > 0) {
    labels <- vapply(codes, function(c) {
      if (c %in% names(CHOICES_COMMUNE)) as.character(CHOICES_COMMUNE[c]) else c
    }, character(1), USE.NAMES = FALSE)
    setNames(codes, labels)
  } else setNames(codes, codes)
}

# --- Choix pour selectInput : Région — directement depuis les données (comme commune) ---
# df = données affichées. On récupère les valeurs renseignées dans la base (from_data), puis on complète avec la config pour les libellés.
get_region_choices_from_data <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(c("Toutes" = "toutes"))
  reg_col <- get_first_col(df, "region")
  from_data <- if (!is.null(reg_col)) {
    v <- unique(as.character(na.omit(df[[reg_col]])))
    v[nzchar(trimws(v))]
  } else character(0)
  from_config <- if (exists("CHOICES_REGION") && length(CHOICES_REGION) > 0) names(CHOICES_REGION) else character(0)
  values <- sort(unique(c(from_data, from_config)))
  if (length(values) == 0) return(c("Toutes" = "toutes"))
  labels <- vapply(values, function(v) {
    if (exists("CHOICES_REGION") && v %in% names(CHOICES_REGION)) as.character(CHOICES_REGION[v]) else v
  }, character(1), USE.NAMES = FALSE)
  c("Toutes" = "toutes", setNames(values, labels))
}

# --- Choix Département — directement depuis les données (comme commune), filtré par région si sélectionnée ---
get_departement_choices_from_data <- function(df, region_selected = NULL) {
  if (is.null(df) || nrow(df) == 0) return(c("Tous" = "tous"))
  dept_col <- get_first_col(df, "departement")
  reg_col <- get_first_col(df, "region")
  if (!is.null(region_selected) && region_selected != "toutes" && nchar(trimws(region_selected)) >= 2) {
    reg_code <- resolve_region_code(region_selected)
    from_data <- if (!is.null(dept_col) && !is.null(reg_col)) {
      vals <- as.character(df[[reg_col]])
      keep <- !is.na(vals) & (trimws(vals) %in% c(trimws(region_selected), trimws(reg_code)))
      if (exists("CHOICES_REGION") && !is.null(reg_code) && reg_code %in% names(CHOICES_REGION))
        keep <- keep | (!is.na(vals) & trimws(vals) == trimws(as.character(CHOICES_REGION[reg_code])))
      v <- unique(as.character(na.omit(df[[dept_col]][keep])))
      v[nzchar(trimws(v))]
    } else character(0)
    from_config <- if (exists("CHOICES_DEPARTEMENT") && length(CHOICES_DEPARTEMENT) > 0 && !is.null(reg_code)) {
      dept_codes <- names(CHOICES_DEPARTEMENT)[substr(names(CHOICES_DEPARTEMENT), 1, 2) == substr(reg_code, 1, 2)]
      dept_codes
    } else character(0)
    values <- sort(unique(c(from_data, from_config)))
  } else {
    from_data <- if (!is.null(dept_col)) {
      v <- unique(as.character(na.omit(df[[dept_col]])))
      v[nzchar(trimws(v))]
    } else character(0)
    from_config <- if (exists("CHOICES_DEPARTEMENT") && length(CHOICES_DEPARTEMENT) > 0) names(CHOICES_DEPARTEMENT) else character(0)
    values <- sort(unique(c(from_data, from_config)))
  }
  if (length(values) == 0) return(c("Tous" = "tous"))
  labels <- vapply(values, function(v) {
    if (exists("CHOICES_DEPARTEMENT") && v %in% names(CHOICES_DEPARTEMENT)) as.character(CHOICES_DEPARTEMENT[v]) else v
  }, character(1), USE.NAMES = FALSE)
  c("Tous" = "tous", setNames(values, labels))
}

# --- Choix Commune : config (feuille choices, filter=departement) + données ---
# Les données peuvent contenir le code (ex. 02320101) ou le libellé (ex. ADEANE) selon l'export KOBO.
# Si le département choisi est un libellé (ex. DAKAR), on le convertit en code (011) pour la config.
get_commune_choices_from_data <- function(df, departement_selected = NULL) {
  dept_code <- resolve_departement_code(departement_selected)
  # 1) Si on a la config communes et un département choisi (code résolu)
  if (!is.null(dept_code) && exists("COMMUNE_TO_DEPARTEMENT") && length(COMMUNE_TO_DEPARTEMENT) > 0) {
    from_config <- get_communes_by_departement_config(dept_code)
    if (length(from_config) > 0) {
      comm_col <- get_first_col(df, "commune")
      dept_col <- get_first_col(df, "departement")
      from_data <- character(0)
      if (!is.null(comm_col) && !is.null(dept_col)) {
        vals <- as.character(df[[dept_col]])
        keep <- !is.na(vals) & (trimws(vals) %in% c(trimws(departement_selected), trimws(dept_code)))
        from_data <- unique(as.character(na.omit(df[[comm_col]][keep])))
        from_data <- from_data[nzchar(trimws(from_data))]
      }
      for (val in from_data) {
        if (!val %in% names(from_config) && !val %in% from_config) {
          from_config <- c(from_config, setNames(val, val))
        }
      }
      return(c("Toutes" = "toutes", from_config))
    }
  }
  # 2) Sinon : uniquement depuis les données
  comm_col <- get_first_col(df, "commune")
  if (is.null(comm_col)) comm_col <- intersect(names(df), c("commune", "a03_commune"))[1]
  if (is.null(comm_col)) return(c("Toutes" = "toutes"))
  dept_col <- get_first_col(df, "departement")
  if (!is.null(departement_selected) && departement_selected != "tous" && !is.null(dept_col)) {
    vals <- as.character(df[[dept_col]])
    dept_code <- resolve_departement_code(departement_selected)
    keep <- !is.na(vals) & (trimws(vals) == trimws(as.character(departement_selected)) | (nzchar(trimws(dept_code)) & trimws(vals) == trimws(dept_code)))
    v <- unique(as.character(na.omit(df[[comm_col]][keep])))
  } else {
    v <- unique(as.character(na.omit(df[[comm_col]])))
  }
  v <- v[nzchar(trimws(v))]
  if (length(v) == 0) return(c("Toutes" = "toutes"))
  if (exists("CHOICES_COMMUNE") && length(CHOICES_COMMUNE) > 0) {
    labels <- vapply(v, function(x) {
      if (x %in% names(CHOICES_COMMUNE)) as.character(CHOICES_COMMUNE[x]) else x
    }, character(1), USE.NAMES = FALSE)
    ord <- order(labels)
    return(c("Toutes" = "toutes", setNames(v[ord], labels[ord])))
  }
  c("Toutes" = "toutes", setNames(sort(v), sort(v)))
}
