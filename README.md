<div align="center">

# 📊 Tableau de Bord Suivi de la Collecte

**Application de suivi en temps réel de la collecte de données**

*Enquête sur les Marges de Commerce et de Transport — ANSD*

[![R](https://img.shields.io/badge/R-4.3+-276DC3.svg)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-Dashboard-0092D0.svg)](https://shiny.rstudio.com/)
[![KOBO](https://img.shields.io/badge/KOBO-Collect-18BC9C.svg)](https://www.kobotoolbox.org/)
[![Version](https://img.shields.io/badge/version-1.0.0-2C3E50.svg)](https://github.com/)
[![Démo en ligne](https://img.shields.io/badge/Démo_en_ligne-ShinyApps-18BC9C.svg)](https://djerakei.shinyapps.io/APPLICATION_SUIVI_ENQUETE/)

**▶ [Accéder à l'application déployée](https://djerakei.shinyapps.io/APPLICATION_SUIVI_ENQUETE/)**

---

</div>

## 📋 Table des Matières

- [À Propos](#-à-propos)
- [Objectifs](#-objectifs)
- [Aperçu de l'application](#-aperçu-de-lapplication)
- [Fonctionnalités](#-fonctionnalités)
- [Architecture](#-architecture)
- [Installation](#-installation)
- [Utilisation](#-utilisation)
- [Configuration](#-configuration)
- [Référentiel géographique](#-référentiel-géographique)
- [Références](#-références)

---

## 📖 À Propos

Ce projet est une **application web de suivi de la collecte** développée avec **R Shiny** pour l’**ANSD** (Agence Nationale de la Statistique et de la Démographie). Elle permet de suivre en **temps réel** les données de l’**Enquête sur les Marges de Commerce et de Transport**, en s’appuyant sur les soumissions **KOBO Toolbox** / **KOBO Collect**.

L’application offre une **interface sécurisée** (accès par code personnel), des **tableaux de bord**, des **cartes interactives**, du **contrôle qualité** et des **alertes**, ainsi que des **exports** pour le pilotage de la collecte sur le terrain.

**Questionnaire de l'enquête** (formulaire Enketo / KOBO) : [https://ee.kobotoolbox.org/x/LgfN0sPZ](https://ee.kobotoolbox.org/x/LgfN0sPZ)

**Contexte académique** : Projet réalisé dans le cadre du cours **CSPro, ODK & Survey** dispensé aux **Élèves Ingénieurs Statisticiens Économistes (ISE-2)** à l’**École nationale de la Statistique et de l’Analyse économique Pierre NDIAYE (ENSAE)**.

---

## 🎯 Objectifs

| Objectif | Description |
|----------|-------------|
| **📊 Suivi en temps réel** | Visualiser les indicateurs de collecte (soumissions, répartition géographique) |
| **🗺️ Cartographie** | Carte interactive des points de collecte avec filtres région / département / commune |
| **✅ Contrôle qualité** | Vérifications de cohérence et complétude des données collectées |
| **🔒 Sécurité** | Accès par code personnel et gestion des rôles (ex. Administrateur) |
| **📤 Export et extraction** | Exporter les données (Excel, CSV) selon filtres et périodes |
| **📱 Intégration KOBO** | Connexion à l’API KOBO Toolbox pour récupération des soumissions |

---

## 🖼️ Aperçu de l'application

> Pour afficher les captures, placez `authen.png` et `accueil.png` dans le dossier `www/image/`.

### Écran d'authentification

Accès au système par **code d’accès** (code personnel). Plateforme sécurisée de suivi de collecte.

|  |
|:--:|
| *Écran de connexion — Code d'accès* |
| <img src="www/image/authen.png" alt="Authentification" width="800" /> |

### Page d'accueil (tableau de bord)

Après connexion : tableau de bord principal, KPIs, badges Temps réel / Sécurisé / KOBO Collect, message de bienvenue.

|  |
|:--:|
| *Tableau de bord — Accueil* |
| <img src="www/image/accueil.png" alt="Accueil" width="800" /> |

---

## ✅ Fonctionnalités

| Module | Description |
|--------|-------------|
| **🏠 Accueil** | Vue d’ensemble : KPIs (soumissions, commerçants, régions), message de bienvenue, date du jour |
| **📈 Surveillance** | Suivi des indicateurs (soumissions, répartition par région/département/commune, types de commerçants) |
| **🗺️ Cartographie** | Carte Leaflet des points de collecte avec filtres géographiques et par type |
| **✅ Contrôle qualité** | Vérifications de cohérence et complétude des données collectées |
| **🔔 Alertes** | Alertes sur la collecte (retards, seuils, anomalies) |
| **📤 Extraction** | Export des données (Excel, CSV) et rapports selon filtres et périodes |
| **📋 Données** | Consultation et exploration des données brutes (tableaux, filtres) |
| **⚙️ Configuration** | Paramètres KOBO (API, asset), codes d’accès, thème clair/sombre |

**Compléments** : Authentification par code personnel, mode clair/sombre (toggle), manuel utilisateur téléchargeable (HTML).

---

## 🏗️ Architecture

### Structure du Projet

```
APPLICATION_SUIVI_ENQUETE/
├── 📁 app.R                    # Point d'entrée Shiny
├── 📁 global.R                # Configuration, constantes, chargement packages et modules
├── 📁 README.md               # Ce fichier
├── 📁 .gitignore
├── 📁 APPLI_SUIVI.Rproj       # Projet RStudio
│
├── 📁 ui/                     # Interfaces des onglets
│   ├── ui_main.R              # Structure principale (navbar, auth, head)
│   ├── ui_auth.R              # Écran d'authentification
│   ├── ui_accueil.R           # Page d'accueil / tableau de bord
│   ├── ui_monitoring.R        # Surveillance
│   ├── ui_cartographie.R
│   ├── ui_qualite.R
│   ├── ui_alertes.R
│   ├── ui_extraction.R
│   ├── ui_donnees.R
│   └── ui_configuration.R
│
├── 📁 server/                 # Logique serveur par module
│   ├── server_main.R
│   ├── server_auth.R
│   ├── server_accueil.R
│   ├── server_monitoring.R
│   ├── server_cartographie.R
│   ├── server_qualite.R
│   ├── server_alertes.R
│   ├── server_extraction.R
│   ├── server_donnees.R
│   └── server_configuration.R
│
├── 📁 modules/                # Modules réutilisables
│   ├── mod_auth.R             # Authentification
│   ├── mod_kobo.R             # Connexion et récupération KOBO
│   └── mod_suso.R             # Survey Solutions (si utilisé)
│
├── 📁 utils/                  # Utilitaires et référentiels
│   ├── helpers.R              # KPI cards, chargement, nettoyage des données
│   ├── geo_admin.R            # Découpage administratif Sénégal (régions, départements, communes)
│   ├── load_choices_communes.R # Chargement des listes communes (KOBO)
│   └── manual_utilisateur.R   # Génération du manuel utilisateur (HTML)
│
├── 📁 www/                    # Ressources web
│   ├── style.css              # Styles personnalisés
│   └── image/                 # Images (logo, captures d'écran)
│       ├── ansd.png
│       ├── accueil.png        # Capture page d'accueil
│       └── authen.png         # Capture écran d'authentification
│
├── 📁 scripts/                # Scripts utilitaires (déploiement, installation, réparation)
│   ├── install_deploy_packages.R
│   ├── install_terra_renv.R
│   ├── repair_renv_crosstalk.R
│   ├── deploy_shinyapps.R
│   └── app_kobo_robotoolbox.R
├── 📁 data/                   # Données locales (choices, exports)
└── 📁 renv/                   # Environnement R reproductible (renv)
```

### Flux de l'application

```
Authentification (code) → Tableau de bord → KOBO API
         → Monitoring / Cartographie / Qualité / Alertes / Extraction / Données / Configuration
```

**Composants principaux** :
- **UI** : `bslib`, `shinyWidgets`, `shinyjs`, thème personnalisé (mode clair/sombre)
- **Données** : Connexion KOBO via `httr` / `jsonlite`, mapping des variables (questionnaire XLS)
- **Visualisation** : Leaflet (cartes), Plotly / ECharts (graphiques), DT (tableaux)
- **Environnement** : `renv` pour reproductibilité des packages

---

## 📦 Installation

### Prérequis

| Composant | Version minimale | Recommandée |
|-----------|-------------------|-------------|
| **R** | 4.3+ | 4.4+ |
| **RStudio** | 2023.09+ | Dernière version |
| **RAM** | 4 GB | 8 GB+ |
| **Espace disque** | 500 MB | 1 GB+ |

### Installation des dépendances

```bash
# Cloner ou copier le projet
git clone <repository-url>
cd APPLICATION_SUIVI_ENQUETE

# Ouvrir le projet dans RStudio (APPLI_SUIVI.Rproj)
```

Dans R ou RStudio :

```r
# Activer l'environnement renv (si présent)
source("renv/activate.R")
renv::restore()

# Ou laisser global.R installer les packages via pacman à la première exécution
source("global.R")   # charge et installe les dépendances si besoin
```

### Dépendances principales

| Catégorie | Packages |
|-----------|----------|
| **Framework** | `shiny`, `bslib`, `bsicons`, `htmltools`, `shinyjs`, `shinyWidgets`, `shinycssloaders`, `waiter`, `fresh` |
| **Données** | `dplyr`, `tidyr`, `lubridate`, `stringr`, `data.table` |
| **Visualisation** | `DT`, `leaflet`, `leaflet.extras`, `plotly`, `echarts4r` |
| **Export & API** | `openxlsx`, `base64enc`, `httr`, `jsonlite`, `yaml` |
| **Environnement** | `renv`, `pacman` |

---

## 🚀 Utilisation

### Application déployée

L'application est disponible en ligne : **[https://djerakei.shinyapps.io/APPLICATION_SUIVI_ENQUETE/](https://djerakei.shinyapps.io/APPLICATION_SUIVI_ENQUETE/)**

### Lancer l'application en local

À la racine du projet, dans R ou RStudio :

```r
shiny::runApp()
```

Ou ouvrir `app.R` et cliquer sur **Run App**. L’application s’ouvre dans le navigateur (ex. `http://127.0.0.1:xxxx`).

### Parcours utilisateur

1. **Connexion** : Saisir le code d’accès sur l’écran d’authentification.
2. **Accueil** : Consulter les KPIs globaux (soumissions, commerçants, régions).
3. **Onglets** : Naviguer vers Surveillance, Cartographie, Contrôle qualité, Alertes, Extraction, Données, Configuration.
4. **Thème** : Basculer mode clair/sombre via le toggle dans l’en-tête.
5. **Manuel** : Télécharger le manuel utilisateur depuis l’application (si disponible).

---

## 🔧 Configuration

| Élément | Description |
|---------|-------------|
| **config.yml** | URL API KOBO, identifiant de l’asset (formulaire), token API. Ne pas committer (voir `.gitignore`). |
| **.Renviron** | Variables d’environnement et secrets. Ne pas committer. |
| **Codes d’accès** | Gérés dans `modules/mod_auth.R` et `server/server_auth.R`. |

Adapter `config.yml` selon l’environnement (local, préproduction, production).

---

## 🗺️ Référentiel géographique

Le découpage administratif du **Sénégal** (14 régions → départements → communes) est défini dans `utils/geo_admin.R` et aligné sur le référentiel officiel. Les listes de choix (régions, départements, communes) sont cohérentes avec le formulaire KOBO (XLS) de l’enquête.

---

## 📖 Références

### Enquête et collecte

- **Questionnaire de l'enquête** (Enketo / KOBO) : [https://ee.kobotoolbox.org/x/LgfN0sPZ](https://ee.kobotoolbox.org/x/LgfN0sPZ)

### Technologies et documentation

- [R](https://www.r-project.org/) — Langage et environnement statistique  
- [Shiny](https://shiny.rstudio.com/) — Applications web avec R  
- [KOBO Toolbox](https://www.kobotoolbox.org/) — Collecte de données  
- [bslib](https://rstudio.github.io/bslib/) — Thèmes Bootstrap pour Shiny  
- [Leaflet](https://rstudio.github.io/leaflet/) — Cartes interactives  
- [renv](https://rstudio.github.io/renv/) — Environnements reproductibles R  

---

<div align="center">

### 📅 Dernière mise à jour : 2026

**École nationale de la Statistique et de l'Analyse économique Pierre NDIAYE (ENSAE)**

[⬆ Retour en haut](#-table-des-matières)

</div>
