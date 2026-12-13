# **AHALAB Intelligence — Application Shiny interactive d'exploration et d'analyse statistique de données avec R**

> **Module :** Statistique et Analyse de Données  
> **Encadré par :** M. Khalid Qbouche  
> **Réalisé par :**  
> - **Aimen Younous**  
> - **Abdelaziz Ait Mhind Oubrahim**  
> - **Hamza Alahyane**  
>
> **Sujet :** Application Shiny interactive d'exploration et d'analyse statistique de données avec R

---

## **1. Présentation générale du projet**

**AHALAB Intelligence** est une application web analytique développée en **R et Shiny** dans une interface moderne de type **Power BI**. Elle permet à tout utilisateur — sans écrire une seule ligne de code R — d'importer ses propres jeux de données (**CSV** ou **Excel**), d'évaluer et nettoyer leur qualité, de réaliser des analyses statistiques descriptives et avancées, de produire des visualisations adaptées accompagnées d'interprétations **Explainable AI** (via **Google Gemini**), d'obtenir un accompagnement stratégique via un **Consultant IA**, et de générer automatiquement des rapports professionnels complets en **PDF** et **Word (.docx)**.

---

## **2. Problématiques adressées et solutions apportées**

| Problème rencontré en analyse de données | Solution apportée par AHALAB Intelligence |
| --- | --- |
| **Données brutes imparfaites** (`NULL`, `NA`, `NaN`, chaînes vides, doublons, nombres stockés en texte) faussant les calculs. | Audit automatique (**Data Quality**) dès l'importation, alerte visuelle sur le Dashboard et **nettoyage sécurisé à la demande** avec possibilité de restaurer les données brutes. |
| **Barrière technique** : besoin de maîtriser R pour explorer un tableau, calculer des indicateurs ou tracer des graphiques. | Interface visuelle intuitive style **Power BI** (barre latérale fixe, cartes KPI, tableaux filtrables) compatible avec n'importe quel fichier CSV/Excel. |
| **Graphiques mal configurés** (ex. variable textuelle choisie sur l'axe numérique d'un nuage de points). | **Filtrage intelligent des axes** (`chart_builder.R`) selon le type de chaque colonne et le type de graphique sélectionné. |
| **Difficulté d'interprétation** des graphiques et recommandations pour un public non spécialiste, et risque d'hallucination IA. | Module **Explainable AI** (`explainable_ai.R`) basé uniquement sur les **statistiques exactes tracées** (jamais sur des données brutes ni des chiffres inventés), distinguant corrélation et causalité. |
| **Rédaction longue et manuelle** de comptes rendus d'analyse. | Générateur **Automatic Professional Report** exportant en un clic un rapport structuré multi-pages en **PDF** ou **Word (.docx)** modifiable, ainsi que les graphiques PNG et données CSV. |

---

## **3. Guide des pages de l'application (à quoi sert chaque page ?)**

L'application démarre volontairement **sans données préchargées** afin de respecter le cycle réel d'analyse de l'utilisateur. La navigation s'effectue via la barre latérale gauche :

1. **Dashboard (`Tableau de bord exécutif`)**
   - **Contenu :** Bouton d'importation directe (**Upload Data CSV / Excel**), sélecteur de feuille Excel, alerte automatique Data Quality, 4 cartes KPI (Observations, Variables, Variables numériques, Score Qualité), aperçu matriciel des 8 premières lignes, graphique de répartition des types, graphique des valeurs manquantes (`NULL / NaN`) et métadonnées de la source.
   - **Utilité :** Donner immédiatement une vue d'ensemble de la santé et de la structure du fichier importé, et déclencher si besoin le nettoyage ou le passage vers la qualité / l'export.

2. **Exploration (`Importation & Exploration des données`)**
   - **Contenu :** Zone d'importation CSV/XLSX/XLS, bouton *« Vider les données »*, tableau interactif complet avec filtres par colonne (`DT`), dictionnaire des variables (type, manquants, valeurs distinctes) et structure technique `str()`.
   - **Utilité :** Inspecter en détail les lignes, filtrer ou rechercher des observations précises et comprendre la structure exacte de chaque colonne.

3. **Data Quality (`Automatic Data Quality & Nettoyage`)**
   - **Contenu :** Score global sur `100` avec statut (*Excellente*, *Bonne*, *Moyenne*, *Faible*), tableau récapitulatif des problèmes (valeurs manquantes, doublons, cellules vides/invalides), tableau détaillé par colonne (`NULL_NA_NaN`, `% NA`, cellules vides), recommandations de nettoyage et boutons **« Nettoyer les données »** / **« Restaurer données originales »**.
   - **Utilité :** Garantir la fiabilité des résultats statistiques et graphiques avant toute modélisation ou exportation.

4. **Analyse statistique (`Analyse statistique descriptive`)**
   - **Contenu :** Sélecteur de variable numérique avec tableau des indicateurs (nombre de valeurs, moyenne, médiane, écart-type, minimum, maximum, Q1, Q3) et sélecteur de variable qualitative avec table des effectifs et pourcentages.
   - **Utilité :** Résumer quantitativement et qualitativement chaque variable du jeu de données.

5. **Data Visualisation (`Studio Multi-Graphiques & Explainable AI`)**
   - **Contenu :** Configuration libre de `1` à `10` graphiques simultanés, choix parmi 9 types (*Bar Chart, Line Chart, Scatter Plot, Histogram, Boxplot, Pie Chart, Area Chart, Heatmap, Courbe de densité*), axes X/Y et groupement/couleur filtrés selon les types, titre personnalisable, bascule vers le mode interactif **Plotly**, et bouton **« Expliquer avec l'IA (8 points) »**.
   - **Utilité :** Explorer visuellement les distributions, relations et comparaisons par segments tout en obtenant une explication pédagogique complète en 8 rubriques.

6. **Analyse avancée (`Corrélation & Régression`)**
   - **Contenu :** Matrice de corrélation entre variables numériques non constantes, sélection de `X` et `Y` pour la régression linéaire simple (`lm()`), nuage de points avec droite d'ajustement et intervalle de confiance, et résumé statistique complet du modèle (`R²`, p-value, coefficients).
   - **Utilité :** Mesurer la force des relations linéaires et quantifier l'effet statistique d'une variable sur une autre.

7. **Consultant IA (`Stratégie & Smart Recommendations Expliquées`)**
   - **Contenu :** Carte récapitulative du jeu de données, panneau **Smart Recommendations Expliquées (Explainable AI)** détaillant chaque recommandation automatique, tableau **Explainable AI** des indicateurs de base, options contextuelles (localisation, budget, modèle Gemini, clé API) et bouton **« Lancer la consultation »** générant un verdict (`GO`, `GO_CONDITIONNEL`, `NO_GO`), un score `/100`, un niveau de confiance et un plan d'exécution complet téléchargeable en `.md`.
   - **Utilité :** Transformer les signaux statistiques d'un fichier en diagnostic stratégique argumenté et en plan d'action concret.

8. **Rapports & Export (`Automatic Professional Report`)**
   - **Contenu :** Personnalisation du rapport (titre, sous-titre, auteur, sections à inclure), configurateur de `0` à `12` graphiques (raccourcis `1`, `2`, `5`, `10`) avec aperçu instantané, analyse IA individuelle ou groupée, bouton **« Prévisualiser le rapport »** et téléchargements **PDF**, **Word (.docx)**, **Graphiques PNG (.zip)** et **Données (.csv)**.
   - **Utilité :** Produire en quelques secondes un livrable exécutif ou académique prêt à être partagé ou modifié.

---

## **4. Architecture du projet**

```text
Shiny_Statistical_Analysis/
├── shiny_app.R                      # Application Shiny principale (interface Power BI + serveur unifié)
├── chart_builder.R                  # Moteur graphique, filtrage des axes et extraction de stats exactes
├── explainable_ai.R                 # Moteur Explainable AI (Google Gemini + repli statistique local)
├── data_quality.R                   # Calcul du score Data Quality, détection anomalies & recommandations
├── data_visualisation.R             # Module UI/Server du studio multi-graphiques + XAI
├── ai_consultant.R                  # Module UI/Server du Consultant IA + Smart Recommendations
├── report_templates.R               # Design SaaS PDF/DOCX, logo et découverte automatique de Pandoc
├── report_generator.R               # Assemblage du bundle et génération des rapports PDF & Word DOCX
├── exportation.R                    # Module UI/Server du configurateur de rapports & exports multi-formats
├── Shiny_Statistical_Analysis.Rproj # Projet RStudio configuré (UTF-8, pdfLaTeX)
├── logo/
│   └── ahalab.png                   # Logo officiel AHALAB Intelligence (PNG transparent 740x529)
├── datasets/                        # Jeux de données d'exemple (CSV et Excel) pour les tests
└── README.md                        # Documentation complète du projet
```

---

## **5. Bibliothèques R utilisées et rôle technique**

| Bibliothèque | Rôle dans le projet |
| --- | --- |
| `shiny` | Architecture réactive (`reactive()`, `observeEvent()`, `moduleServer()`, `downloadHandler()`, `validate()`) et interface web. |
| `readxl` | Lecture des classeurs Excel `.xlsx` / `.xls` et listage des feuilles (`excel_sheets()`, `read_excel()`). |
| `DT` | Tableaux HTML interactifs avec recherche, tri, pagination et filtres par colonne (`datatable()`). |
| `ggplot2` | Génération de tous les graphiques statistiques haute résolution (`300 dpi`) et des graphiques du Dashboard. |
| `dplyr` | Agrégations rapides (`count()`, `group_by()`, `summarise()`) pour les graphiques et résumés statistiques. |
| `scales` | Formatage lisible des axes et valeurs numériques dans les visualisations. |
| `plotly` | Conversion interactive au survol (`ggplotly()`) dans le studio *Data Visualisation*. |
| `httr2` | Appels HTTP sécurisés (`REST API v1beta`) vers les modèles **Google Gemini** avec gestion des timeouts et erreurs HTTP. |
| `jsonlite` | Parsing structuré des réponses JSON renvoyées par Google Gemini pour garantir l'affichage par rubriques. |
| `commonmark` | Conversion du plan d'exécution Markdown généré par le Consultant IA en HTML stylé. |
| `officer` | Construction native de documents **Word (.docx)** modifiables (sections, marges, en-têtes, pieds de page `PAGE`/`NUMPAGES`, images, encadrés). |
| `flextable` | Mise en forme professionnelle des tableaux dans les rapports Word (en-têtes bleu nuit, zébrage, bordures). |
| `zip` | Compression des graphiques PNG haute résolution en archive `.zip` (`zipr()`). |
| `rmarkdown` & `knitr` | Génération dynamique de documents R Markdown (`.Rmd`) et tableaux LaTeX (`kable(..., booktabs = TRUE)`). |
| `tinytex` | Distribution LaTeX (`pdflatex`) utilisée par `rmarkdown::render()` pour compiler les rapports **PDF**. |

---

## **6. Fonctionnement détaillé des fonctionnalités clés**

### **6.1. Importation et nettoyage sécurisé des données**
1. À l'import d'un `.csv` (`read.csv` UTF-8) ou `.xlsx`/`.xls` (`readxl::read_excel`), les chaînes `"NA"`, `"N/A"`, `"NULL"`, `"NaN"`, `""` sont normalisées en `NA`.
2. `convert_numeric_columns()` convertit automatiquement les colonnes textuelles contenant au moins `90%` de valeurs numériques (y compris avec virgule décimale `,` convertie en `.`).
3. `data_quality_report()` (dans [data_quality.R](file:///c:/Users/HP/OneDrive/Images/big%20data/Analyse%20des%20donnees/Shiny_Statistical_Analysis/data_quality.R)) calcule un score pondéré :
   $$\text{Score} = 100 \times \bigl(0.40 \times (1 - \text{taux}_{NA}) + 0.30 \times (1 - \text{taux}_{\text{doublons}}) + 0.30 \times (1 - \text{taux}_{\text{invalides}})\bigr)$$
4. Si le jeu de données présente un score `< 85`, `>= 5%` de cellules défectueuses ou des doublons, l'utilisateur reçoit une alerte et peut cliquer sur **« Nettoyer les données »** (`clean_dataset_safely()`), qui :
   - remplace `Inf` / `-Inf` / `NaN` et chaînes vides par `NA` ;
   - supprime les colonnes et lignes entièrement vides ainsi que les doublons exacts ;
   - impute les valeurs manquantes restantes par la **médiane** (variables numériques) ou le **mode** (variables catégorielles), tout en conservant `rv$raw_data` pour permettre une restauration à tout moment.

### **6.2. Moteur graphique adaptatif (`chart_builder.R`)**
- `classify_columns()` classe chaque colonne en `numeric`, `datetime`, `categorical`, `groupable` (`2` à `15` modalités) et `discrete_x`.
- `get_axis_choices()` empêche les combinaisons invalides (par exemple, aucune variable texte n'est proposée sur l'axe Y d'un `Scatter Plot`, `Line Chart`, `Area Chart` ou `Boxplot`, et l'axe Y est désactivé sur un `Histogram`).
- `prepare_chart_data()` filtre les valeurs manquantes, enregistre le nombre de lignes exclues et tronque proprement les variables très cardinales (ex. top 8 + *"Autres"* pour les camemberts) pour garder les graphiques lisibles.
- `extract_chart_stats()` calcule les indicateurs exacts des **seules données réellement tracées** (min, quartiles, moyenne, écart-type, classe modale, corrélations Pearson/Spearman, pente, $R^2$, p-value, outliers $1.5 \times \text{IQR}$, classements par groupe).

### **6.3. Explainable AI (`explainable_ai.R` & `ai_consultant.R`)**
- **Confidentialité & rigueur :** Aucune table brute n'est envoyée à l'API Google Gemini ; seul le résumé statistique produit par `extract_chart_stats()` ou `build_data_profile()` est transmis via `call_gemini_safe()`.
- **Interprétation de graphique (8 rubriques + recommandations) :** Gemini répond en JSON structuré couvrant : *1. Titre et objectif*, *2. Explication simple*, *3. Principales observations*, *4. Tendances*, *5. Comparaisons*, *6. Valeurs remarquables et anomalies*, *7. Conclusion statistique*, *8. Limites de l'interprétation* (avec distinction explicite corrélation $\neq$ causalité).
- **Smart Recommendations Expliquées (Consultant IA) :** Chaque recommandation détectée par `build_smart_recommendations()` est enrichie avec *Pourquoi*, *Variables à l'appui*, *Chiffres justificatifs*, *Avantages*, *Inconvénients / risques*, *Niveau de confiance* et *Informations supplémentaires nécessaires*.
- **Gestion de secours (Fallback) :** Si `GEMINI_API_KEY` est absente ou si l'appel réseau échoue, un message clair est affiché et une synthèse statistique déterministe locale prend automatiquement le relais sans bloquer l'application.

### **6.4. Génération automatique des rapports PDF et Word DOCX (`report_templates.R` & `report_generator.R`)**
Les deux formats partagent un unique pipeline `prepare_report_bundle()` garantissant la cohérence exacte des chiffres, des graphiques et des commentaires IA :

1. **Préparation du bundle (`prepare_report_bundle`) :**
   - Récupère le logo [ahalab.png](file:///c:/Users/HP/OneDrive/Images/big%20data/Analyse%20des%20donnees/Shiny_Statistical_Analysis/logo/ahalab.png) via `generate_datalab_logo()`.
   - Calcule l'audit Data Quality, les statistiques descriptives (`.compute_descriptive_stats`) et les corrélations notables (`.compute_top_correlations`).
   - Exporte chaque graphique configuré en PNG haute résolution (`300 dpi`, `8.6 × 4.9 in`) via `ggplot2::ggsave()` et récupère son interprétation IA (en réutilisant celles déjà prévisualisées pour éviter des appels API redondants).
   - Génère le résumé exécutif et la conclusion finale (`generate_report_narratives_with_ai()`).

2. **Comment est généré le PDF (`generate_pdf_report`) :**
   - `ensure_pandoc_available()` vérifie ou localise automatiquement `pandoc.exe` (notamment celui embarqué avec RStudio/Quarto).
   - `write_datalab_latex_header()` écrit un préambule LaTeX (`babel-french`, `fancyhdr`, `lastpage`, `titlesec`, `tcolorbox`, palette `#142B4A` / `#2878BD` / `#EAF1F9`) assurant en-têtes, pieds de page et numérotation `Page X / Y`.
   - Le bundle est sauvegardé en `.rds`, un fichier `rapport_datalab.Rmd` est généré dynamiquement, puis compilé en PDF via `rmarkdown::render()` avec le moteur **`pdflatex`** de **TinyTeX**.

3. **Comment est généré le Word modifiable (`generate_docx_report`) :**
   - Construit directement en R avec `officer::read_docx()` (sans dépendance Pandoc/LaTeX).
   - Intègre des tableaux stylés via `datalab_flextable()` (`flextable`), des encadrés colorés (`docx_add_callout_box()`), les graphiques PNG `300 dpi`, des sauts de page par section et des champs Word dynamiques (`PAGE` / `NUMPAGES`) dans le pied de page.

---

## **7. Installation et lancement**

### **7.1. Prérequis et installation des packages**
Ouvrez R / RStudio et exécutez une seule fois :
```r
install.packages(c(
  "shiny", "readxl", "DT", "ggplot2", "dplyr", "scales",
  "plotly", "httr2", "jsonlite", "commonmark",
  "officer", "flextable", "zip", "rmarkdown", "knitr", "tinytex"
))

# Si TinyTeX (LaTeX) n'est pas encore installé sur votre poste :
tinytex::install_tinytex()
```

### **7.2. Configuration de l'API Google Gemini (optionnel)**
Définissez votre clé API dans un fichier `.Renviron` à la racine du projet ou dans votre environnement système (ou saisissez-la directement dans les panneaux *Options* de l'application) :
```text
GEMINI_API_KEY=votre_cle_api_google_gemini
```

### **7.3. Lancer l'application**
- **Dans RStudio :** ouvrez [Shiny_Statistical_Analysis.Rproj](file:///c:/Users/HP/OneDrive/Images/big%20data/Analyse%20des%20donnees/Shiny_Statistical_Analysis/Shiny_Statistical_Analysis.Rproj), ouvrez [shiny_app.R](file:///c:/Users/HP/OneDrive/Images/big%20data/Analyse%20des%20donnees/Shiny_Statistical_Analysis/shiny_app.R), puis cliquez sur **Run App**.
- **En ligne de commande :**
```r
shiny::runApp("shiny_app.R", launch.browser = TRUE)
```
