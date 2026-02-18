# ============================================================
# Tableau de Bord Suivi de la Collecte | global.R
# Chargement des bibliothèques et configuration globale
# ============================================================

# Activer renv en premier pour que les installations aillent dans le projet
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

# --- Installation automatique via pacman ---
if (!require("pacman", quietly = TRUE)) {
  cat("Installation de pacman pour la gestion des packages...\n")
  install.packages("pacman", repos = "https://cloud.r-project.org")
}

cat("Chargement des packages nécessaires...\n")

# p_load installe automatiquement les packages manquants
pacman::p_load(
  # Framework Shiny & Interface
  shiny,
  bslib,
  bsicons,
  htmltools,
  shinyjs,
  shinyWidgets,
  shinycssloaders,
  waiter,
  fresh,
  
  # Manipulation de données
  dplyr,
  tidyr,
  lubridate,
  stringr,
  data.table,
  
  # Visualisation & Tableaux
  DT,
  leaflet,
  leaflet.extras,
  plotly,
  echarts4r,
  
  # Export & Fichiers
  openxlsx,
  base64enc,
  
  # API & Web
  httr,
  jsonlite,
  yaml
)

cat("Tous les packages ont été chargés avec succès.\n\n")

# --- Constantes de l'application ---
APP_TITLE     <- "Tableau de Bord Suivi de la Collecte"
APP_VERSION   <- "1.0.0"
APP_SUBTITLE  <- "Enquête sur les Marges de Commerce et de Transport"

# --- Noms des variables du questionnaire KOBO (conformes au formulaire XLS déployé) ---
# Feuille survey du XLS : colonne "name" = nom technique (region, a03_commune, IG8, etc.)
QUESTIONNAIRE_COLS <- list(
  enqueteur       = c("nom_enqueteuR", "nom_enqueteur", "IG8", "code_enqueteur", "id_enqueteur", "enqueteur", "agent", "enumerator", "_submitted_by", "ResponsibleName"),
  date_soumission = c("_submission_time", "id3_date", "submission_time", "submission_date", "start", "end", "date_enquete", "today"),
  type_commercant = c("a11_nature_entreprise", "nature_ent", "type_commercant", "type", "categorie", "category"),
  nom_commercant  = c("a06a_raison_sociale", "nom_commercant", "nom", "name"),
  region          = c("region", "REGION", "Région", "RÉGION", "zone"),
  departement     = c("departement", "DEPARTEMENT", "Département", "DÉPARTEMENT"),
  commune         = c("commune", "a03_commune"),
  milieu          = c("milieu", "a04_milieu"),
  telephone       = c("a06b_tel"),
  gps             = c("gps_boutique", "gps", "_geolocation")
)

# --- Correspondance libellés export -> nom XLS (feuille survey, colonne "name") ---
# Si la base connectée exporte avec les libellés (label::French) ou noms en MAJUSCULES, on renomme pour aligner sur le XLS.
# Les entrées en majuscules correspondent aux en-têtes tels qu’affichés dans certains exports (START, RÉGION, NOM_ENQUETEUR...).
EXPORT_LABEL_TO_XLS_NAME <- list(
  "Région" = "region",
  "Region" = "region",
  "RÉGION" = "region",
  "REGION" = "region",
  "Département" = "departement",
  "Departement" = "departement",
  "DÉPARTEMENT" = "departement",
  "DEPARTEMENT" = "departement",
  "Commune" = "a03_commune",
  "COMMUNE" = "a03_commune",
  "Milieu" = "a04_milieu",
  "MILIEU" = "a04_milieu",
  "l'enqueteur" = "nom_enqueteuR",
  "L'ENQUETEUR" = "nom_enqueteuR",
  "l'entretien" = "id3_date",
  "L'ENTRETIEN" = "id3_date",
  "l'entretien.1" = "end",
  "L'ENTRETIEN.1" = "end",
  "START" = "start",
  "END" = "end",
  "NOM_ENQUETEUR" = "nom_enqueteuR",
  "NOM_SUPER" = "nom_supeR",
  "NOM_CONTROLEUR" = "nom_controleuR",
  "Raison sociale" = "a06a_raison_sociale",
  "Date d'entretien (jj/mm)" = "id3_date",
  "Date d'entretien" = "id3_date",
  "Quelle est la nature de votre entreprise ?" = "a11_nature_entreprise",
  "Nature de l'entreprise" = "a11_nature_entreprise",
  "Veuillez entrer le code de l'enqueteur" = "IG8",
  "Code enquêteur" = "IG8",
  "Nom enquêteur" = "nom_enqueteuR",
  "Enquêteur" = "enqueteur",
  "Téléphone (Fixe/Mobile)" = "a06b_tel",
  "Téléphone" = "a06b_tel",
  "BOUTIQUE)_LATITUDE" = "latitude",
  "BOUTIQUE)_LONGITUDE" = "longitude",
  "boutique)_latitude" = "latitude",
  "boutique)_longitude" = "longitude"
)

# --- Types de commerçants (liste nature_ent du questionnaire) ---
TYPES_COMMERCANTS <- c(
  "Tous"                     = "tous",
  "Détaillant"               = "detaillant",
  "Grossiste/Demi-grossiste" = "grossiste",
  "Importateur"              = "importateur",
  "Exportateur"              = "exportateur"
)

# --- Modalités des listes « choices » du questionnaire KOBO (feuille choices du XLS) ---
# Régions (list_name = region, name = 01..14)
CHOICES_REGION <- c(
  "01" = "Dakar", "02" = "Ziguinchor", "03" = "Diourbel", "04" = "Saint-Louis",
  "05" = "Tambacounda", "06" = "Kaolack", "07" = "Thiès", "08" = "Louga",
  "09" = "Fatick", "10" = "Kolda", "11" = "Matam", "12" = "Kaffrine",
  "13" = "Kédougou", "14" = "Sédhiou"
)
# Milieu (list_name = milieu)
CHOICES_MILIEU <- c("urbain" = "Urbain", "rural" = "Rural")
# Départements (list_name = departement, filter = code région 01..14)
CHOICES_DEPARTEMENT <- c(
  "011" = "DAKAR", "012" = "PIKINE", "013" = "RUFISQUE", "014" = "GUEDIAWAYE", "015" = "KEUR MASSAR",
  "021" = "BIGNONA", "022" = "OUSSOUYE", "023" = "ZIGUINCHOR",
  "031" = "BAMBEY", "032" = "DIOURBEL", "033" = "MBACKE",
  "041" = "DAGANA", "042" = "PODOR", "043" = "SAINT-LOUIS",
  "051" = "BAKEL", "052" = "TAMBACOUNDA", "053" = "GOUDIRY", "054" = "KOUMPENTOUM",
  "061" = "KAOLACK", "062" = "NIORO", "063" = "GUINGUINEO",
  "071" = "MBOUR", "072" = "THIES", "073" = "TIVAOUANE",
  "081" = "KEBEMER", "082" = "LINGUERE", "083" = "LOUGA",
  "091" = "FATICK", "092" = "FOUNDIOUGNE", "093" = "GOSSAS",
  "101" = "KOLDA", "102" = "VELINGARA", "103" = "MEDINA YORO FOULAH",
  "111" = "MATAM", "112" = "KANEL", "113" = "RANEROU",
  "121" = "KAFFRINE", "122" = "BIRKELANE", "123" = "KOUNGHEUL", "124" = "MALEM HODDAR",
  "131" = "KEDOUGOU", "132" = "SALEMATA", "133" = "SARAYA",
  "141" = "SEDHIOU", "142" = "BOUNKILING", "143" = "GOUDOMP"
)
# Rôle du répondant (list_name = role_rep)
CHOICES_ROLE_REP <- c("proprietaire" = "Propriétaire", "gerant" = "Gérant", "autre" = "Autre")
# Oui/Non (list_name = yesno)
CHOICES_YESNO <- c("oui" = "Oui", "1" = "Oui", "non" = "Non", "2" = "Non")

# --- Communes (list_name = commune, filter = code département 3 chiffres) ---
# Chargées depuis data/choices_communes.csv ou data/choices_communes.tsv (feuille choices du XLS)
CHOICES_COMMUNE       <- character(0)
COMMUNE_TO_DEPARTEMENT <- character(0)
if (file.exists("utils/load_choices_communes.R")) {
  source("utils/load_choices_communes.R", local = FALSE)
  load_choices_communes()
}

# --- Palette de couleurs thématique ---
COLORS <- list(
  primary   = "#2C3E50",
  secondary = "#18BC9C",
  accent    = "#3498DB",
  warning   = "#F39C12",
  danger    = "#E74C3C",
  success   = "#18BC9C",
  info      = "#3498DB",
  light     = "#ECF0F1",
  dark      = "#2C3E50"
)

# --- Thème bslib ---
# Les polices Roboto sont chargées via @import dans style.css
app_theme <- bs_theme(
  version      = 5,
  bootswatch   = "flatly",
  base_font    = font_collection("Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("Roboto Condensed", "Roboto", "Helvetica Neue", "sans-serif"),
  primary      = COLORS$primary,
  secondary    = COLORS$secondary,
  success      = COLORS$success,
  info         = COLORS$info,
  warning      = COLORS$warning,
  danger       = COLORS$danger
)

# --- Chargement des utilitaires et modules ---
source("utils/helpers.R", local = TRUE)
source("utils/geo_admin.R", local = TRUE)
source("utils/manual_utilisateur.R", local = TRUE)
source("modules/mod_auth.R", local = TRUE)
source("modules/mod_kobo.R", local = TRUE)

# --- Chargement des serveurs modulaires ---
source("server/server_auth.R", local = TRUE)
source("server/server_monitoring.R", local = TRUE)
source("server/server_cartographie.R", local = TRUE)
source("server/server_qualite.R", local = TRUE)
source("server/server_extraction.R", local = TRUE)
source("server/server_donnees.R", local = TRUE)
source("server/server_accueil.R", local = TRUE)
source("server/server_alertes.R", local = TRUE)
source("server/server_configuration.R", local = TRUE)
source("server/server_main.R", local = TRUE)
