# ============================================================
# Manuel utilisateur — Tableau de Bord Suivi de la Collecte
# Génère le HTML du manuel téléchargeable (version détaillée)
# ============================================================

get_manual_html <- function(logo_path = NULL) {
  logo_img <- ""
  paths_to_try <- c(
    logo_path,
    file.path(getwd(), "www", "image", "ansd.png"),
    "www/image/ansd.png",
    "www\\image\\ansd.png",
    "image/ansd.png"
  )
  for (path in paths_to_try) {
    if (!is.null(path) && nzchar(path) && file.exists(path)) {
      tryCatch({
        logo_img <- sprintf(
          '<img src="data:image/png;base64,%s" alt="ANSD" class="cover-logo" />',
          base64enc::base64encode(path)
        )
        break
      }, error = function(e) NULL)
    }
  }

  html <- paste0('<!DOCTYPE html>
<html lang="fr">
<head>
  <meta charset="UTF-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>Manuel utilisateur — Tableau de Bord Suivi de la Collecte</title>
  <link rel="stylesheet" href="https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.1/css/all.min.css">
  <style>
    * { margin: 0; padding: 0; box-sizing: border-box; }
    body { font-family: "Segoe UI", Roboto, "Helvetica Neue", Arial, sans-serif; line-height: 1.6; color: #2C3E50; background: #f8f9fa; }
    .manual { max-width: 900px; margin: 0 auto; background: #fff; box-shadow: 0 4px 24px rgba(0,0,0,.08); }
    .cover { background: linear-gradient(135deg, #2C3E50 0%, #1a252f 100%); color: #ffffff; padding: 48px 40px; text-align: center; }
    .cover .cover-logo { max-height: 72px; margin-bottom: 20px; display: block; margin-left: auto; margin-right: auto; }
    .cover h1 { font-size: 28px; font-weight: 700; margin-bottom: 8px; letter-spacing: 0.5px; color: #ffffff; }
    .cover .subtitle { font-size: 16px; margin-bottom: 24px; color: #ffffff; opacity: 1; }
    .cover .badge { display: inline-block; background: #18BC9C; color: #fff; padding: 6px 16px; border-radius: 20px; font-size: 13px; font-weight: 600; }
    .toc { padding: 32px 40px; background: #f0f4f8; border-bottom: 3px solid #18BC9C; }
    .toc h2 { font-size: 18px; color: #2C3E50; margin-bottom: 16px; display: flex; align-items: center; gap: 10px; }
    .toc h2 i { color: #18BC9C; }
    .toc ul { list-style: none; }
    .toc li { padding: 6px 0; border-bottom: 1px solid #e0e6eb; }
    .toc li:last-child { border-bottom: none; }
    .toc a { color: #2C3E50; text-decoration: none; font-weight: 500; display: flex; align-items: center; gap: 8px; }
    .toc a:hover { color: #18BC9C; }
    .toc a i { width: 20px; color: #18BC9C; }
    section { padding: 28px 40px; border-bottom: 1px solid #eee; }
    section:last-of-type { border-bottom: none; }
    h2 { font-size: 20px; color: #2C3E50; margin-bottom: 16px; padding-bottom: 8px; border-bottom: 3px solid #18BC9C; display: flex; align-items: center; gap: 10px; }
    h2 i { color: #18BC9C; }
    h3 { font-size: 16px; color: #34495e; margin: 20px 0 10px; }
    h4 { font-size: 14px; color: #5d6d7e; margin: 14px 0 8px; }
    p { margin-bottom: 12px; color: #444; }
    ul, ol { margin: 12px 0 12px 24px; }
    li { margin-bottom: 6px; }
    table { width: 100%; border-collapse: collapse; margin: 12px 0; font-size: 14px; }
    th, td { border: 1px solid #ddd; padding: 10px 12px; text-align: left; }
    th { background: #2C3E50; color: #fff; }
    tr:nth-child(even) { background: #f8f9fa; }
    .step { background: #f8fbfa; border-left: 4px solid #18BC9C; padding: 12px 16px; margin: 12px 0; border-radius: 0 8px 8px 0; }
    .tip { background: #fff8e6; border-left: 4px solid #F39C12; padding: 12px 16px; margin: 12px 0; border-radius: 0 8px 8px 0; }
    .tip strong { color: #d68910; }
    .warning { background: #fdeaea; border-left: 4px solid #E74C3C; padding: 12px 16px; margin: 12px 0; border-radius: 0 8px 8px 0; }
    code { background: #ecf0f1; padding: 2px 6px; border-radius: 4px; font-size: 0.9em; }
    .footer-manual { text-align: center; padding: 24px 40px; background: #2C3E50; color: #ffffff; font-size: 13px; }
    .footer-manual p { color: #e8eaed; margin-bottom: 6px; }
    .footer-manual a { color: #18BC9C; }
    @media print { .manual { box-shadow: none; } body { background: #fff; } }
  </style>
</head>
<body>
<div class="manual">
  <div class="cover">
    ', logo_img, '
    <h1><i class="fas fa-book-open"></i> Manuel utilisateur</h1>
    <p class="subtitle">Tableau de Bord Suivi de la Collecte</p>
    <p class="subtitle">Enquête sur les Marges de Commerce et de Transport</p>
    <span class="badge">ANSD-2026</span>
  </div>

  <div class="toc">
    <h2><i class="fas fa-list"></i> Sommaire</h2>
    <ul>
      <li><a href="#presentation"><i class="fas fa-info-circle"></i> Présentation</a></li>
      <li><a href="#connexion"><i class="fas fa-sign-in-alt"></i> Connexion</a></li>
      <li><a href="#accueil"><i class="fas fa-home"></i> Accueil</a></li>
      <li><a href="#configuration"><i class="fas fa-cog"></i> Configuration KOBO</a></li>
      <li><a href="#donnees"><i class="fas fa-table"></i> Données</a></li>
      <li><a href="#extraction"><i class="fas fa-download"></i> Extraction</a></li>
      <li><a href="#monitoring"><i class="fas fa-chart-line"></i> Monitoring</a></li>
      <li><a href="#cartographie"><i class="fas fa-map"></i> Cartographie</a></li>
      <li><a href="#qualite"><i class="fas fa-clipboard-check"></i> Contrôle Qualité</a></li>
      <li><a href="#alertes"><i class="fas fa-bell"></i> Alertes</a></li>
      <li><a href="#roles"><i class="fas fa-user-shield"></i> Rôles et permissions</a></li>
      <li><a href="#variables"><i class="fas fa-columns"></i> Variables et champs</a></li>
    </ul>
  </div>

  <section id="presentation">
    <h2><i class="fas fa-info-circle"></i> Présentation</h2>
    <p>Le <strong>Tableau de Bord Suivi de la Collecte</strong> est une application web (Shiny) qui permet de suivre en temps réel les données collectées via <strong>KOBO Toolbox / KOBO Collect</strong>, de les visualiser, de les filtrer par région, département, commune, enquêteur et milieu, de modifier ou rejeter des questionnaires, et d\'exporter les données ou des rapports.</p>
    <p>Après connexion avec un <strong>code d\'accès</strong>, l\'application se connecte automatiquement à KOBO (si une configuration est enregistrée par un administrateur) et affiche les indicateurs et données selon votre <strong>rôle</strong> (administrateur, superviseur, contrôleur ou enquêteur). Chaque rôle ne voit que les données de son périmètre.</p>
    <p>Fonctionnalités principales : Monitoring (KPIs, graphiques, comparaison temporelle), Cartographie (zones enquêtées), Contrôle Qualité (erreurs, paradata, enquêtes suspectes), Données (consultation, modification, rejet), Extraction (Excel, CSV, rapport HTML), Alertes et Configuration KOBO (réservée aux administrateurs).</p>
  </section>

  <section id="connexion">
    <h2><i class="fas fa-sign-in-alt"></i> Connexion</h2>
    <p>Au démarrage, saisissez votre <strong>code d\'accès</strong> dans le champ prévu et validez avec le bouton de connexion ou la touche <strong>Entrée</strong>. Les codes sont fournis par votre administrateur ou proviennent du fichier <code>data/agents.csv</code> (voir section Configuration).</p>
    <h3>Exemples de codes par rôle</h3>
    <ul>
      <li><strong>Administrateur</strong> : <code>ADMIN01</code>, <code>ADMIN02</code> (base démo)</li>
      <li><strong>Superviseur</strong> : <code>A001</code>, <code>A002</code>, <code>A003</code></li>
      <li><strong>Contrôleur</strong> : <code>A0011</code>, <code>A0012</code>, <code>A0021</code>, <code>A0022</code>, <code>A0031</code>, <code>A0032</code>, <code>A0033</code></li>
      <li><strong>Enquêteur</strong> : <code>Agent_01</code>, <code>A00111</code>, <code>A00112</code></li>
    </ul>
    <p>La saisie est <strong>insensible à la casse</strong> (ex. admin01 ou ADMIN01). Les espaces en début et fin sont ignorés.</p>
    <div class="step">La connexion automatique à KOBO (chargement des données) se fait <strong>après</strong> votre authentification. Si un projet est déjà configuré, les données se chargent au premier affichage.</div>
    <p>En cas de code invalide, un message d\'erreur s\'affiche. Vérifiez le code et assurez-vous que l\'application est lancée depuis le dossier du projet (présence de <code>global.R</code> ou <code>data/agents.csv</code>).</p>
    <p>Une fois connecté, votre <strong>nom et prénom</strong> (ou code) et votre rôle s\'affichent en haut à droite. Utilisez le lien <strong>Déconnexion</strong> pour fermer la session.</p>
  </section>

  <section id="accueil">
    <h2><i class="fas fa-home"></i> Accueil</h2>
    <p>La page d\'accueil affiche un <strong>message de bienvenue</strong> personnalisé (nom, rôle) et, selon le rôle : le nombre d\'agents sous supervision (superviseur), d\'enquêteurs sous contrôle (contrôleur), ou une mention de vue globale (administrateur).</p>
    <h3>KPIs globaux</h3>
    <p>Quatre cartes résument les données de votre périmètre : <strong>Soumissions</strong>, <strong>Commerçants</strong>, <strong>Enquêteurs actifs</strong>, <strong>Taux de validité</strong>. Ces valeurs sont calculées sur les données filtrées selon votre rôle.</p>
    <h3>Accès rapide</h3>
    <p>Des cartes permettent d\'ouvrir directement les onglets auxquels vous avez droit : <strong>Monitoring</strong>, <strong>Cartographie</strong>, puis selon le rôle <strong>Contrôle Qualité</strong>, <strong>Extraction</strong>, <strong>Données</strong> et <strong>Configuration</strong> (uniquement administrateur). Seuls les onglets autorisés pour votre rôle sont affichés.</p>
    <p>Un bouton <strong>Télécharger le manuel</strong> permet d\'obtenir ce guide au format HTML.</p>
  </section>

  <section id="configuration">
    <h2><i class="fas fa-cog"></i> Configuration KOBO</h2>
    <p>L\'onglet <strong>Configuration</strong> est <strong>réservé aux administrateurs</strong>. Les autres rôles ne voient pas cet onglet dans la barre de navigation. S\'ils y accèdent par un autre moyen, ils sont redirigés vers l\'Accueil sans message.</p>
    <h3>Paramètres à renseigner</h3>
    <ul>
      <li><strong>URL du serveur KOBO Toolbox</strong> : adresse de votre instance (ex. https://kf.kobotoolbox.org).</li>
      <li><strong>Clé API (Token)</strong> : token personnel généré dans KOBO (Profil &rarr; Token).</li>
      <li><strong>Projet / formulaire</strong> : après avoir cliqué sur « Charger », la liste des projets accessibles avec ce token s\'affiche ; sélectionnez le projet (formulaire) souhaité, puis « Sauvegarder &amp; Charger » pour enregistrer et charger les données dans l\'application.</li>
    </ul>
    <p>La configuration peut être sauvegardée dans un fichier <code>config.yml</code> à la racine du projet (création automatique si les droits le permettent). Vous pouvez aussi utiliser une connexion par identifiant et mot de passe (KoboconnectR) si l\'option est proposée.</p>
    <h3>Base des codes d\'accès (fichier agents.csv)</h3>
    <p>Les codes de connexion (superviseur, contrôleur, enquêteur) peuvent être définis dans un fichier CSV placé dans le dossier <code>data</code> du projet : <code>data/agents.csv</code>. L\'application charge automatiquement ce fichier au démarrage si le répertoire de travail est le dossier du projet.</p>
    <h4>Format attendu (obligatoire)</h4>
    <p>Séparateur virgule, première ligne = en-têtes. Colonnes minimales :</p>
    <ul>
      <li><code>code_super</code> : code du superviseur (ex. A001, A002, A003)</li>
      <li><code>code_controleur</code> : code du contrôleur (ex. A0011, A0021)</li>
      <li><code>code_enqueteur</code> : code de l\'enquêteur (ex. A00111) — une ligne par enquêteur</li>
      <li><code>nom_super</code>, <code>nom_controleur</code>, <code>nom_enqueteur</code> : noms pour l\'affichage (recommandés)</li>
    </ul>
    <h4>Exemple de structure (codes à jour)</h4>
    <table>
      <thead><tr><th>code_super</th><th>code_controleur</th></tr></thead>
      <tbody>
        <tr><td>A001</td><td>A0011</td></tr>
        <tr><td>A001</td><td>A0012</td></tr>
        <tr><td>A002</td><td>A0021</td></tr>
        <tr><td>A002</td><td>A0022</td></tr>
        <tr><td>A003</td><td>A0031</td></tr>
        <tr><td>A003</td><td>A0032</td></tr>
        <tr><td>A003</td><td>A0033</td></tr>
      </tbody>
    </table>
    <p>Les superviseurs et contrôleurs sont déduits automatiquement à partir des valeurs uniques. Un compte <strong>administrateur</strong> est toujours ajouté : par défaut code <code>ADMIN01</code>, prénom « Administrateur », nom « Système ».</p>
    <h4>Personnalisation du compte admin (optionnel)</h4>
    <p>Vous pouvez ajouter des colonnes : <code>code_admin</code>, <code>nom_admin</code>, <code>prenom_admin</code> (valeurs sur la première ligne utilisées). Exemple : <code>ADMIN01</code>, <code>Diallo</code>, <code>Mamadou</code> pour afficher « Mamadou Diallo » à la connexion admin.</p>
    <div class="tip"><strong>Conseil :</strong> Créez un export nommé dans KOBO (DONNÉES &rarr; Téléchargements &rarr; Enregistrer la sélection sous…) pour que l\'export direct depuis l\'application fonctionne.</div>
  </section>

  <section id="donnees">
    <h2><i class="fas fa-table"></i> Données</h2>
    <p>L\'onglet <strong>Données</strong> affiche la liste des questionnaires chargés, <strong>filtrée selon votre rôle</strong> : l\'enquêteur ne voit que ses lignes, le contrôleur que celles de ses enquêteurs, le superviseur que celles de son équipe, l\'administrateur toutes les données. Cet onglet n\'est pas visible pour l\'enquêteur.</p>
    <h3>Contenu de la page</h3>
    <ul>
      <li><strong>Filtre par enquêteur</strong> : liste déroulante construite à partir des données de votre périmètre.</li>
      <li><strong>Résumé</strong> : nombre de soumissions par enquêteur (tableau).</li>
      <li><strong>Tableau des données</strong> : toutes les colonnes des questionnaires (avec barre de recherche et pagination). En-têtes de colonnes pouvant provenir du formulaire (noms techniques ou libellés selon l\'export KOBO).</li>
    </ul>
    <h3>Modifier un questionnaire</h3>
    <p>Sélectionnez <strong>une seule ligne</strong> dans le tableau, puis cliquez sur <strong>Modifier</strong>. Une fenêtre s\'ouvre avec tous les champs de la ligne (sauf l\'ID). Modifiez les valeurs souhaitées et enregistrez. Les modifications sont enregistrées localement et appliquées à l\'affichage et aux exports ; elles ne sont pas renvoyées vers KOBO.</p>
    <h3>Rejeter des questionnaires</h3>
    <p>Sélectionnez une ou plusieurs lignes et cliquez sur <strong>Rejeter la sélection</strong>. Les questionnaires rejetés sont exclus des statistiques, graphiques et exports. Utilisez <strong>Gérer les rejetés</strong> pour voir la liste des rejetés et éventuellement les restaurer.</p>
  </section>

  <section id="extraction">
    <h2><i class="fas fa-download"></i> Extraction</h2>
    <p>L\'onglet <strong>Extraction</strong> permet d\'exporter les données (selon votre périmètre de rôle) dans différents formats. Il n\'est pas visible pour l\'enquêteur.</p>
    <h3>Types d\'export</h3>
    <ul>
      <li><strong>Export direct KOBO (toutes les colonnes)</strong> : télécharge le fichier XLSX tel que généré par KOBO Toolbox. Nécessite une configuration avec URL et token. Les données exportées sont celles de KOBO (pas les modifications locales de l\'app).</li>
      <li><strong>Export des données de l\'app</strong> : exporte les données actuellement chargées dans l\'application (Excel ou CSV), avec les éventuelles modifications et sans les questionnaires rejetés. Filtres optionnels : période, type de commerçant. Cochez « Toutes les dates » pour ignorer le filtre de période.</li>
      <li><strong>Rapport professionnel</strong> : génère un rapport HTML (ANSD) avec indicateurs, tableaux et signature (utilisateur connecté, rôle, date).</li>
    </ul>
  </section>

  <section id="monitoring">
    <h2><i class="fas fa-chart-line"></i> Monitoring</h2>
    <p>Le <strong>Monitoring</strong> affiche les indicateurs et graphiques d\'avancement de la collecte, calculés sur les données de votre périmètre (rôle). Un bandeau d\'information rappelle le périmètre : « Vous consultez uniquement vos propres soumissions » (enquêteur), « … des enquêteurs sous votre contrôle » (contrôleur), « … de votre équipe » (superviseur).</p>
    <h3>Filtres</h3>
    <p>En haut de page : <strong>Période</strong> (date de début et fin), <strong>Région</strong>, <strong>Département</strong>, <strong>Commune</strong>, <strong>Milieu</strong> (urbain / rural), <strong>Enquêteur</strong>. Les listes (région, département, commune, enquêteur) sont construites à partir des données déjà filtrées par rôle ; seules les valeurs présentes dans votre périmètre sont proposées. L\'application accepte indifféremment les <strong>codes</strong> (ex. 01, 011) ou les <strong>libellés</strong> (ex. Dakar, DAKAR) dans les données pour la région et le département.</p>
    <p>Bouton <strong>Actualiser</strong> : recharge les données depuis KOBO si une configuration et un projet sont sélectionnés. Si aucun projet n\'est sélectionné, aucune notification d\'erreur n\'est affichée.</p>
    <h3>KPIs</h3>
    <p>Quatre cartes : <strong>Soumissions totales</strong>, <strong>Commerçants enquêtés</strong>, <strong>Commandes détaillées</strong> (nombre de lignes des données « repeat » associées), <strong>Taux de complétion</strong> (pourcentage de champs non vides).</p>
    <h3>Graphiques</h3>
    <ul>
      <li><strong>Évolution journalière des soumissions</strong> : nombre par jour et cumul.</li>
      <li><strong>Répartition par type de commerçant</strong>.</li>
      <li><strong>Soumissions par enquêteur</strong>.</li>
      <li><strong>Progression horaire de la collecte</strong> (si une colonne heure/debut est disponible).</li>
      <li><strong>Classement enquêteurs (Leaderboard)</strong>.</li>
    </ul>
    <h3>Comparaison temporelle</h3>
    <p>Deux plages de dates (Période 1 et Période 2) permettent de comparer le nombre de soumissions et la durée moyenne d\'enquête entre les deux périodes. Les pourcentages de variation et les valeurs sont affichés sans erreur même en l\'absence de données ou de colonne durée.</p>
    <h3>Dernières soumissions reçues</h3>
    <p>Tableau des dernières lignes chargées (selon les filtres et le rôle).</p>
  </section>

  <section id="cartographie">
    <h2><i class="fas fa-map"></i> Cartographie</h2>
    <p>La <strong>Cartographie</strong> affiche une carte (Leaflet) avec la répartition géographique des points de collecte, à condition que les données contiennent des colonnes <strong>latitude</strong> et <strong>longitude</strong> (ou des variantes reconnues : gps_boutique_latitude/longitude, BOUTIQUE)_LATITUDE/LONGITUDE, etc.). Un bandeau rappelle le périmètre (vos soumissions, enquêteurs sous contrôle, ou équipe).</p>
    <p>Filtres disponibles : type de commerçant, style de carte (standard, satellite, sombre). Un <strong>slider temporel</strong> (animation) permet de filtrer les points par date si une colonne de date est présente. Le tableau « Commerçants dans la zone visible » liste les questionnaires dont les coordonnées tombent dans la zone actuellement affichée sur la carte. Les popups des marqueurs affichent les informations du questionnaire (nom, type, enquêteur, date, coordonnées).</p>
  </section>

  <section id="qualite">
    <h2><i class="fas fa-clipboard-check"></i> Contrôle Qualité</h2>
    <p>L\'onglet <strong>Contrôle Qualité</strong> permet de détecter les erreurs et anomalies dans les données (périmètre selon le rôle). Il n\'est pas visible pour l\'enquêteur.</p>
    <h3>KPIs et filtres</h3>
    <p>Quatre cartes : Fiches analysées, Erreurs détectées, Doublons potentiels, Taux d\'erreur. Un <strong>panneau de filtres</strong> permet de filtrer par <strong>Type</strong> (type de commerçant), <strong>Statut</strong> (Valide, Erreur, Attention, Doublon), <strong>Enquêteur</strong>, <strong>Type d\'erreur</strong> (GPS manquant, Durée anormale, Doublon, etc.). Il faut cliquer sur le bouton <strong>Filtrer</strong> pour appliquer ces critères au tableau et aux exports ; les listes des filtres sont mises à jour automatiquement à partir des données.</p>
    <h3>Graphiques et tableau</h3>
    <p><strong>Erreurs par type</strong> et <strong>Erreurs par enquêteur</strong> : graphiques en barres. Le <strong>tableau détaillé</strong> liste les fiches avec colonnes utiles (nom commerçant, type, région, enquêteur, date, durée, statut QC, liste des erreurs). Bouton <strong>Exporter le rapport QC</strong> pour télécharger le tableau en Excel (données filtrées par le bouton Filtrer).</p>
    <h3>Paradata et enquêtes suspectes</h3>
    <p><strong>Paradata — Durée des enquêtes</strong> : répartition des durées par tranches (&lt;5 min, 5–15 min, …, &gt;2 h). <strong>Paradata — Performance par enquêteur</strong> : durée moyenne et médiane par enquêteur. <strong>Enquêtes suspectes</strong> : tableau des questionnaires dont la durée est &lt; 5 min ou &gt; 2 h.</p>
    <p>Ces indicateurs nécessitent une <strong>colonne de durée</strong> dans les données. Si le formulaire contient les champs <code>start</code> et <code>end</code> (début et fin d\'entretien), l\'application calcule automatiquement <code>duree_minutes</code>. Si la colonne est absente, un message explicatif s\'affiche à la place des graphiques (ex. « Le formulaire doit contenir les champs start et end »).</p>
  </section>

  <section id="alertes">
    <h2><i class="fas fa-bell"></i> Alertes</h2>
    <p>L\'onglet <strong>Alertes</strong> permet de configurer des seuils (inactivité, taux d\'erreur, prix aberrant, objectif fiches/jour) et de visualiser les alertes actives par type et par enquêteur. Cliquez sur <strong>Analyser</strong> pour recalculer les alertes. Cet onglet n\'est pas visible pour l\'enquêteur.</p>
  </section>

  <section id="roles">
    <h2><i class="fas fa-user-shield"></i> Rôles et permissions</h2>
    <p>La hiérarchie des rôles est : <strong>Administrateur</strong> | <strong>Superviseur</strong> &rarr; <strong>Contrôleur</strong> &rarr; <strong>Enquêteur</strong>. Chaque rôle ne voit que les données autorisées. La comparaison des codes (connexion, agents, données) est <strong>insensible à la casse</strong>.</p>
    <h3>Identification dans les données</h3>
    <p>Les données KOBO peuvent contenir l\'enquêteur sous forme de <strong>code</strong> (ex. A00111, Agent_01) ou de <strong>nom</strong> (ex. Ousmane Ba), selon la configuration du formulaire (champ calculé pulldata, libellé d\'export, etc.). L\'application accepte les deux : pour un <strong>enquêteur</strong>, les lignes sont conservées si la colonne enquêteur correspond à son code <em>ou</em> à son nom/prénom. Pour un <strong>superviseur</strong> ou un <strong>contrôleur</strong>, les lignes des enquêteurs de son équipe sont trouvées en comparant la colonne enquêteur aux codes <em>et</em> aux noms des enquêteurs listés dans <code>agents.csv</code>. Ainsi, même si l\'export KOBO contient des noms au lieu des codes, les filtres par rôle fonctionnent correctement.</p>
    <h3>Tableau des onglets par rôle</h3>
    <table>
      <thead><tr><th>Rôle</th><th>Onglets visibles</th><th>Données visibles</th></tr></thead>
      <tbody>
        <tr><td><strong>Administrateur</strong></td><td>Accueil, Monitoring, Cartographie, Contrôle Qualité, Alertes, Extraction, Données, Configuration</td><td>Toutes les soumissions</td></tr>
        <tr><td><strong>Superviseur</strong></td><td>Accueil, Monitoring, Cartographie, Contrôle Qualité, Alertes, Extraction, Données</td><td>Soumissions des enquêteurs dont le code superviseur (dans agents.csv) est le sien</td></tr>
        <tr><td><strong>Contrôleur</strong></td><td>Accueil, Monitoring, Cartographie, Contrôle Qualité, Alertes, Extraction, Données</td><td>Soumissions des enquêteurs dont le code contrôleur (dans agents.csv) est le sien</td></tr>
        <tr><td><strong>Enquêteur</strong></td><td>Accueil, Monitoring, Cartographie</td><td>Uniquement ses propres soumissions (code ou nom correspondant)</td></tr>
      </tbody>
    </table>
    <p>Sans colonne « enquêteur » détectée dans les données, les rôles enquêteur, contrôleur et superviseur ne voient aucune donnée (sécurité).</p>
    <h3>Champs du questionnaire utilisés</h3>
    <p>Enquêteur : <code>IG8</code>, <code>nom_enqueteuR</code> (pulldata), <code>code_enqueteur</code>, <code>id_enqueteur</code>, <code>_submitted_by</code> (KOBO). Date : <code>id3_date</code>, <code>_submission_time</code>. Entreprise : <code>a06a_raison_sociale</code>. Localisation : <code>region</code>, <code>departement</code>, <code>a03_commune</code>, <code>a04_milieu</code>. Type : <code>a11_nature_entreprise</code>. Téléphone : <code>a06b_tel</code>. Les noms de colonnes dans l\'export peuvent être en majuscules (REGION, DEPARTEMENT) ou avec des libellés ; l\'application les reconnaît et les normalise.</p>
  </section>

  <section id="variables">
    <h2><i class="fas fa-columns"></i> Variables et champs</h2>
    <p>Certaines variables utilisées dans l\'application ne figurent pas telles quelles dans le formulaire KOBO ; elles sont soit <strong>dérivées</strong> par l\'app, soit <strong>créées</strong> par le contrôle qualité.</p>
    <h3>Variables dérivées (calculées à partir du questionnaire)</h3>
    <ul>
      <li><strong>enqueteur</strong> : copie de <code>nom_enqueteuR</code>, <code>IG8</code>, <code>code_enqueteur</code>, <code>_submitted_by</code>, pour les filtres et le filtrage par rôle.</li>
      <li><strong>region</strong> / <strong>departement</strong> / <strong>commune</strong> : reconnus même si l\'export utilise REGION, DÉPARTEMENT, COMMUNE ou des libellés. Les filtres acceptent code (ex. 01, 011) ou libellé (ex. Dakar, DAKAR).</li>
      <li><strong>milieu</strong> : copie de <code>a04_milieu</code> (urbain / rural).</li>
      <li><strong>submission_date</strong> / <strong>submission_time</strong> : dérivés de <code>_submission_time</code> ou <code>id3_date</code>.</li>
      <li><strong>duree_minutes</strong> : calculée à partir des champs <code>start</code> et <code>end</code> (début et fin d\'entretien) si présents. Utilisée pour le Contrôle Qualité, les paradata et les enquêtes suspectes (&lt;5 min ou &gt;2 h).</li>
      <li><strong>latitude</strong> / <strong>longitude</strong> : dérivées des colonnes GPS (ex. <code>gps_boutique_latitude</code>/<code>longitude</code>, <code>BOUTIQUE)_LATITUDE</code>/<code>LONGITUDE</code>) pour la cartographie et le QC.</li>
    </ul>
    <h3>Variables créées par l\'application</h3>
    <ul>
      <li><strong>qc_statut</strong> : Valide, Erreur ou Attention (selon les contrôles).</li>
      <li><strong>qc_erreurs</strong> : liste des erreurs détectées (GPS manquant, Durée trop courte/longue, Doublon potentiel, champs vides, etc.).</li>
    </ul>
    <p>Pour que la durée et la cartographie fonctionnent correctement, le formulaire doit contenir les champs <code>start</code> et <code>end</code> (type date/heure) et un champ de géolocalisation (ex. <code>gps_boutique</code>) ; KOBO peut exporter les coordonnées en colonnes séparées.</p>
  </section>

  <div class="footer-manual">
    <p>&copy; ANSD-2026 — Tableau de Bord Suivi de la Collecte</p>
    <p>Enquête sur les Marges de Commerce et de Transport</p>
    <p>Manuel généré depuis l\'application. Pour toute question, contactez votre administrateur.</p>
  </div>
</div>
</body>
</html>')
  html
}
