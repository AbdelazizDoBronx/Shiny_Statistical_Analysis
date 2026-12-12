# =====================================================================
# DATALAB INTELLIGENCE - INTERFACE POWER BI PROFESSIONNELLE (shiny_app.R)
# Demarrage sans donnees prechargees, upload direct depuis le Dashboard,
# verification Data Quality + alerte & nettoyage NULL/NaN, Explainable AI
# et Automatic Professional Report (PDF / DOCX / PNG / CSV).
# =====================================================================

library(shiny)
library(readxl)
library(DT)
library(ggplot2)
library(dplyr)
library(scales)
library(httr2)
library(officer)
library(flextable)
library(rmarkdown)
library(knitr)

source("ai_consultant.R", encoding = "UTF-8")
source("data_quality.R", encoding = "UTF-8")
source("chart_builder.R", encoding = "UTF-8")
source("explainable_ai.R", encoding = "UTF-8")
source("data_visualisation.R", encoding = "UTF-8")
source("report_templates.R", encoding = "UTF-8")
source("report_generator.R", encoding = "UTF-8")
source("exportation.R", encoding = "UTF-8")

if (dir.exists("logo")) {
  shiny::addResourcePath("logo", normalizePath("logo", winslash = "/", mustWork = FALSE))
}

# ------------------------- FONCTIONS UTILES -------------------------

convert_numeric_columns <- function(data) {
  data[] <- lapply(data, function(col) {
    if (is.character(col)) {
      cleaned <- trimws(col)
      cleaned[cleaned == ""] <- NA
      candidate <- suppressWarnings(as.numeric(gsub(",", ".", cleaned, fixed = TRUE)))
      valid_original <- sum(!is.na(cleaned))
      valid_numeric <- sum(!is.na(candidate))
      if (valid_original > 0 && valid_numeric / valid_original >= 0.90) {
        return(candidate)
      }
    }
    col
  })
  data
}

safe_numeric <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.finite(x)]
}

# Nettoyage securise a la demande (NULL / NA / NaN / Inf / chaines vides / doublons)
clean_dataset_safely <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  orig_rows <- nrow(df)

  # 1. Convertir chaines vides / "NULL" / "NaN" / "N/A" en NA, et NaN/Inf numeriques en NA
  for (nm in names(df)) {
    col <- df[[nm]]
    if (is.numeric(col)) {
      col[!is.finite(col)] <- NA_real_
      df[[nm]] <- col
    } else if (is.character(col)) {
      tr <- trimws(col)
      tr[tr == "" | tolower(tr) %in% c("null", "nan", "na", "n/a", "none")] <- NA_character_
      df[[nm]] <- tr
    } else if (is.factor(col)) {
      ch <- trimws(as.character(col))
      ch[ch == "" | tolower(ch) %in% c("null", "nan", "na", "n/a", "none")] <- NA_character_
      df[[nm]] <- factor(ch)
    }
  }

  # 2. Supprimer les colonnes 100% vides
  non_empty_cols <- vapply(df, function(x) any(!is.na(x)), logical(1))
  removed_cols <- sum(!non_empty_cols)
  df <- df[, non_empty_cols, drop = FALSE]

  # 3. Supprimer les lignes entierement vides et les doublons exacts
  non_empty_rows <- rowSums(!is.na(df)) > 0
  df <- df[non_empty_rows, , drop = FALSE]
  before_dedup <- nrow(df)
  df <- df[!duplicated(df), , drop = FALSE]
  removed_dups <- before_dedup - nrow(df)

  # 4. Imputation legere des valeurs manquantes restantes (mediane pour numerique, mode pour categoriel)
  imputed_cells <- 0L
  for (nm in names(df)) {
    col <- df[[nm]]
    na_idx <- is.na(col)
    n_na <- sum(na_idx)
    if (n_na > 0 && n_na < length(col)) {
      if (is.numeric(col)) {
        med <- stats::median(col[!na_idx], na.rm = TRUE)
        if (is.finite(med)) {
          col[na_idx] <- med
          df[[nm]] <- col
          imputed_cells <- imputed_cells + n_na
        }
      } else if (is.character(col)) {
        tab <- sort(table(col[!na_idx]), decreasing = TRUE)
        if (length(tab) > 0) {
          col[na_idx] <- names(tab)[1]
          df[[nm]] <- col
          imputed_cells <- imputed_cells + n_na
        }
      } else if (is.factor(col)) {
        tab <- sort(table(as.character(col[!na_idx])), decreasing = TRUE)
        if (length(tab) > 0) {
          ch <- as.character(col)
          ch[na_idx] <- names(tab)[1]
          df[[nm]] <- factor(ch)
          imputed_cells <- imputed_cells + n_na
        }
      }
    }
  }

  list(
    data          = df,
    removed_rows  = orig_rows - nrow(df),
    removed_dups  = removed_dups,
    removed_cols  = removed_cols,
    imputed_cells = imputed_cells
  )
}

# Helper pour creer un item du menu lateral Power BI
pbi_nav_item <- function(input_id, label, icon_name, active = FALSE) {
  tags$button(
    id = input_id,
    type = "button",
    class = paste("pbi-nav-btn action-button", if (active) "active" else ""),
    `data-tab` = input_id,
    tags$span(class = "pbi-nav-icon", icon(icon_name)),
    tags$span(class = "pbi-nav-label", label)
  )
}

# ------------------------- INTERFACE POWER BI -------------------------

ui <- fluidPage(
  tags$head(
    tags$title("AHALAB Intelligence | BI & Explainable AI"),
    tags$style(HTML("
      * { box-sizing: border-box; }
      html, body {
        margin: 0; padding: 0;
        background-color: #f1f5f9;
        color: #0f172a;
        font-family: 'Segoe UI', -apple-system, BlinkMacSystemFont, Roboto, Arial, sans-serif;
        height: 100%;
      }
      .container-fluid { padding: 0 !important; margin: 0 !important; }

      /* ---- POWER BI TOP HEADER RIBBON ---- */
      .pbi-header {
        position: fixed; top: 0; left: 0; right: 0; height: 54px; z-index: 1000;
        background: linear-gradient(90deg, #0f213a 0%, #142b4a 60%, #17365d 100%);
        color: #ffffff;
        display: flex; align-items: center; justify-content: space-between;
        padding: 0 22px;
        border-bottom: 2px solid #2878bd;
        box-shadow: 0 2px 8px rgba(15, 23, 42, 0.22);
      }
      .pbi-brand {
        display: flex; align-items: center; gap: 10px;
      }
      .pbi-logo-wrap {
        background: transparent;
        padding: 0;
        height: 40px;
        display: inline-flex;
        align-items: center;
        justify-content: center;
      }
      .pbi-logo-img {
        height: 36px;
        width: auto;
        display: block;
        object-fit: contain;
      }
      .pbi-brand-title {
        font-size: 16.5px; font-weight: 700; letter-spacing: 0.2px; color: #ffffff;
      }
      .pbi-brand-sub {
        font-size: 11.5px; color: #93c5fd; font-weight: 500; margin-left: 6px;
        padding-left: 10px; border-left: 1px solid rgba(147, 197, 253, 0.35);
      }
      .pbi-header-right {
        display: flex; align-items: center; gap: 12px;
      }
      .pbi-dataset-pill {
        background: rgba(255, 255, 255, 0.10);
        border: 1px solid rgba(147, 197, 253, 0.28);
        border-radius: 20px; padding: 5px 14px;
        font-size: 12px; color: #e2e8f0;
        display: inline-flex; align-items: center; gap: 7px;
      }

      /* ---- POWER BI WORKSPACE SHELL ---- */
      .pbi-shell {
        display: flex;
        padding-top: 54px;
        min-height: 100vh;
      }

      /* ---- LEFT NAVIGATION RAIL ---- */
      .pbi-sidebar {
        position: fixed; top: 54px; left: 0; bottom: 0; width: 228px;
        background: #0f172a;
        color: #cbd5e1;
        display: flex; flex-direction: column;
        padding: 14px 10px;
        border-right: 1px solid #1e293b;
        overflow-y: auto;
        z-index: 900;
      }
      .pbi-nav-group {
        font-size: 10.5px; font-weight: 700; text-transform: uppercase;
        letter-spacing: 0.9px; color: #64748b;
        padding: 10px 10px 6px 10px;
      }
      .pbi-nav-btn {
        width: 100%; text-align: left;
        background: transparent; border: 0;
        color: #cbd5e1;
        padding: 9px 12px; margin-bottom: 3px;
        border-radius: 6px;
        display: flex; align-items: center; gap: 10px;
        font-size: 13px; font-weight: 500;
        cursor: pointer;
        border-left: 3px solid transparent;
        transition: all 0.15s ease;
      }
      .pbi-nav-btn:hover {
        background: rgba(255, 255, 255, 0.07);
        color: #ffffff;
      }
      .pbi-nav-btn.active {
        background: linear-gradient(90deg, rgba(40, 120, 189, 0.28) 0%, rgba(40, 120, 189, 0.08) 100%);
        color: #ffffff;
        font-weight: 600;
        border-left: 3px solid #38bdf8;
      }
      .pbi-nav-icon {
        width: 18px; text-align: center; color: #60a5fa; font-size: 13.5px;
      }
      .pbi-nav-btn.active .pbi-nav-icon { color: #38bdf8; }

      .pbi-sidebar-footer {
        margin-top: auto;
        padding: 12px 10px 4px 10px;
        border-top: 1px solid #1e293b;
        font-size: 11px; color: #64748b;
      }

      /* ---- MAIN CANVAS ---- */
      .pbi-main {
        margin-left: 228px;
        flex: 1;
        padding: 20px 26px 36px 26px;
        min-width: 0;
      }

      /* ---- POWER BI CARDS & TILES ---- */
      .page-title {
        color: #0f172a; font-weight: 700; font-size: 21px;
        margin: 0 0 4px 0;
      }
      .page-subtitle {
        color: #64748b; font-size: 13px; margin: 0 0 18px 0;
      }
      .pbi-section-bar {
        display: flex; justify-content: space-between; align-items: center;
        border-bottom: 1px solid #e2e8f0;
        padding-bottom: 10px; margin-bottom: 18px;
      }
      .well, .panel, .pbi-card {
        background: #ffffff !important;
        border: 1px solid #e2e8f0 !important;
        border-radius: 8px !important;
        box-shadow: 0 1px 3px rgba(15, 23, 42, 0.06) !important;
        padding: 16px 18px;
      }
      .pbi-tile-header {
        font-size: 13.5px; font-weight: 700; color: #142b4a;
        border-bottom: 1px solid #f1f5f9;
        padding-bottom: 8px; margin-bottom: 12px;
        display: flex; justify-content: space-between; align-items: center;
      }
      .stat-card {
        background: #ffffff;
        border: 1px solid #e2e8f0;
        border-top: 3px solid #2878bd;
        border-radius: 8px;
        padding: 14px 16px;
        margin-bottom: 16px;
        box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
        min-height: 94px;
      }
      .stat-card.accent-navy { border-top-color: #142b4a; }
      .stat-card.accent-teal { border-top-color: #0d9488; }
      .stat-card.accent-amber { border-top-color: #d97706; }
      .stat-label {
        color: #64748b; font-size: 11.5px; font-weight: 700;
        text-transform: uppercase; letter-spacing: 0.5px;
      }
      .stat-number {
        color: #0f172a; font-size: 26px; font-weight: 700;
        margin-top: 6px; line-height: 1.1;
      }
      .stat-meta {
        color: #64748b; font-size: 11.5px; margin-top: 5px;
      }
      .pbi-empty-state {
        background: #ffffff;
        border: 2px dashed #cbd5e1;
        border-radius: 10px;
        padding: 36px 24px;
        text-align: center;
        margin: 14px 0;
      }
      .btn-primary {
        background-color: #2463a6 !important; border-color: #2463a6 !important;
        font-weight: 600; border-radius: 6px;
      }
      .btn-primary:hover { background-color: #142b4a !important; border-color: #142b4a !important; }
      .btn { border-radius: 6px; font-weight: 600; }
      .dataTables_wrapper { background: #ffffff; padding: 6px; border-radius: 6px; }
      .form-control, .selectize-input {
        border-radius: 6px !important; border-color: #cbd5e1 !important;
      }

      @media (max-width: 900px) {
        .pbi-sidebar { width: 185px; }
        .pbi-main { margin-left: 185px; padding: 14px; }
        .pbi-brand-sub { display: none; }
      }
    ")),
    tags$script(HTML("
      $(document).on('click', '.pbi-nav-btn', function() {
        $('.pbi-nav-btn').removeClass('active');
        $(this).addClass('active');
      });
      if (typeof Shiny !== 'undefined') {
        Shiny.addCustomMessageHandler('pbi_activate_tab', function(tabId) {
          $('.pbi-nav-btn').removeClass('active');
          $('#' + tabId).addClass('active');
        });
      } else {
        $(document).on('shiny:connected', function() {
          Shiny.addCustomMessageHandler('pbi_activate_tab', function(tabId) {
            $('.pbi-nav-btn').removeClass('active');
            $('#' + tabId).addClass('active');
          });
        });
      }
    "))
  ),

  # ---- TOP BAR POWER BI (EPUREE) ----
  div(
    class = "pbi-header",
    div(
      class = "pbi-brand",
      if (file.exists("logo/ahalab.png")) {
        div(
          class = "pbi-logo-wrap",
          tags$img(src = "logo/ahalab.png", alt = "AHALAB Logo", class = "pbi-logo-img")
        )
      },
      span(class = "pbi-brand-title", "AHALAB Intelligence"),
      span(class = "pbi-brand-sub", "Business Intelligence & Explainable AI")
    ),
    div(
      class = "pbi-header-right",
      div(
        class = "pbi-dataset-pill",
        icon("database"),
        textOutput("topbar_source", inline = TRUE)
      )
    )
  ),

  # ---- CORPS PRINCIPAL : SIDEBAR + WORKSPACE ----
  div(
    class = "pbi-shell",

    # Barre laterale gauche style Power BI
    div(
      class = "pbi-sidebar",
      div(class = "pbi-nav-group", "Donnees & Vue"),
      pbi_nav_item("nav_dashboard", "Dashboard", "chart-pie", active = TRUE),
      pbi_nav_item("nav_exploration", "Exploration", "table"),
      pbi_nav_item("nav_quality", "Data Quality", "shield-halved"),

      div(class = "pbi-nav-group", "Analytique & Studio"),
      pbi_nav_item("nav_stats", "Analyse statistique", "calculator"),
      pbi_nav_item("nav_dataviz", "Data Visualisation", "chart-column"),
      pbi_nav_item("nav_advanced", "Analyse avancee", "diagram-project"),

      div(class = "pbi-nav-group", "Intelligence & Rapports"),
      pbi_nav_item("nav_consultant", "Consultant IA", "brain"),
      pbi_nav_item("nav_export", "Rapports & Export", "file-pdf"),

      div(
        class = "pbi-sidebar-footer",
        "AHALAB Intelligence v2.0",
        tags$br(),
        "Workspace BI & XAI"
      )
    ),

    # Zone centrale de contenu
    div(
      class = "pbi-main",
      tabsetPanel(
        id = "main_nav",
        type = "hidden",

        # -------- 1. DASHBOARD --------
        tabPanelBody(
          "nav_dashboard",
          div(
            class = "pbi-section-bar",
            div(
              h2("Tableau de bord executif", class = "page-title"),
              p("Importez votre jeu de donnees puis verifiez sa qualite avant de lancer vos analyses.", class = "page-subtitle")
            ),
            div(
              style = "display:flex; gap:8px;",
              actionButton("dash_goto_quality", "Verifier Data Quality", class = "btn-info btn-sm", icon = icon("shield-halved")),
              actionButton("quick_goto_export", "Generer un rapport", class = "btn-primary btn-sm", icon = icon("file-export"))
            )
          ),

          # Carte d'importation directe sur le Dashboard
          div(
            class = "pbi-card",
            style = "margin-bottom:16px; border-left: 4px solid #2878bd !important;",
            div(
              class = "pbi-tile-header",
              span("Importer des donnees (CSV / Excel)"),
              span(style = "color:#64748b; font-size:11.5px; font-weight:500;", "Aucune donnee prechargee au demarrage")
            ),
            fluidRow(
              column(
                5,
                fileInput("dash_file", NULL,
                          buttonLabel = "Upload Data (CSV / Excel)",
                          placeholder = "Aucun fichier selectionne...",
                          accept = c(".csv", ".xlsx", ".xls"))
              ),
              column(
                3,
                selectInput("dash_sheet", "Feuille Excel (si .xlsx/.xls)", choices = NULL)
              ),
              column(
                2,
                div(style = "padding-top:24px;",
                    checkboxInput("dash_header", "En-tetes 1ere ligne", TRUE))
              ),
              column(
                2,
                div(style = "padding-top:22px; text-align:right;",
                    uiOutput("dash_quality_btn_ui"))
              )
            )
          ),

          # Alerte automatique si NULL / NaN / doublons detectes apres upload
          uiOutput("dash_quality_alert"),

          # Contenu analytique du Dashboard (vide au demarrage, rempli apres upload)
          uiOutput("dashboard_content_ui")
        ),

        # -------- 2. EXPLORATION --------
        tabPanelBody(
          "nav_exploration",
          div(
            class = "pbi-section-bar",
            div(
              h2("Exploration & Importation des donnees", class = "page-title"),
              p("Chargez vos fichiers CSV ou Excel et inspectez la structure detaillee de chaque colonne.", class = "page-subtitle")
            )
          ),
          fluidRow(
            column(
              4,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Source de donnees (CSV / Excel)"), icon("upload")),
                fileInput("file", "Importer un fichier CSV ou Excel",
                          buttonLabel = "Upload Data",
                          accept = c(".csv", ".xlsx", ".xls")),
                selectInput("sheet", "Feuille Excel", choices = NULL),
                checkboxInput("header", "La premiere ligne contient les noms des colonnes", TRUE),
                actionButton("clear_data", "Vider les donnees", class = "btn-default", width = "100%"),
                br(), br(),
                helpText("Formats acceptes : CSV, XLSX et XLS.")
              )
            ),
            column(
              8,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Vue Tabulaire Complete"), icon("table")),
                DTOutput("data_table")
              )
            )
          ),
          br(),
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Dictionnaire et structure des variables")),
            DTOutput("summary_table"),
            br(),
            tags$details(
              tags$summary(style = "cursor:pointer; color:#2463a6; font-weight:600;", "Afficher la structure brute R (str)"),
              br(),
              verbatimTextOutput("structure_text")
            )
          )
        ),

        # -------- 3. DATA QUALITY --------
        tabPanelBody(
          "nav_quality",
          div(
            class = "pbi-section-bar",
            div(
              h2("Automatic Data Quality & Nettoyage", class = "page-title"),
              p("Diagnostic automatique des valeurs manquantes (NULL/NA/NaN), doublons et cellules vides.", class = "page-subtitle")
            ),
            uiOutput("quality_actions_ui")
          ),
          uiOutput("quality_warning_banner"),
          fluidRow(
            column(4, uiOutput("quality_score_card")),
            column(
              8,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Anomalies & Problemes detectes")),
                DTOutput("quality_issues")
              )
            )
          ),
          br(),
          fluidRow(
            column(
              7,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Detail NULL / NA / NaN par colonne")),
                DTOutput("quality_col_details")
              )
            ),
            column(
              5,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Recommandations de nettoyage")),
                uiOutput("quality_recommendations"),
                helpText("Les donnees originales ne sont modifiees que si vous cliquez sur 'Nettoyer les donnees'.")
              )
            )
          )
        ),

        # -------- 4. ANALYSE STATISTIQUE --------
        tabPanelBody(
          "nav_stats",
          div(
            class = "pbi-section-bar",
            div(
              h2("Analyse statistique descriptive", class = "page-title"),
              p("Indicateurs de tendance centrale, dispersion et tables de frequences.", class = "page-subtitle")
            )
          ),
          fluidRow(
            column(
              4,
              div(class = "pbi-card",
                  div(class = "pbi-tile-header", span("Variable numerique")),
                  uiOutput("numeric_select_ui"))
            ),
            column(
              8,
              div(class = "pbi-card",
                  div(class = "pbi-tile-header", span("Indicateurs descriptifs")),
                  DTOutput("descriptive_table"))
            )
          ),
          br(),
          fluidRow(
            column(
              4,
              div(class = "pbi-card",
                  div(class = "pbi-tile-header", span("Variable qualitative")),
                  uiOutput("categorical_select_ui"))
            ),
            column(
              8,
              div(class = "pbi-card",
                  div(class = "pbi-tile-header", span("Distribution des frequences")),
                  DTOutput("frequency_table"))
            )
          )
        ),

        # -------- 5. DATA VISUALISATION + EXPLAINABLE AI --------
        tabPanelBody(
          "nav_dataviz",
          data_visualisation_ui("visualisation")
        ),

        # -------- 6. ANALYSE AVANCEE --------
        tabPanelBody(
          "nav_advanced",
          div(
            class = "pbi-section-bar",
            div(
              h2("Analyse avancee : Correlation & Regression", class = "page-title"),
              p("Matrice des correlations numeriques et modelisation par regression lineaire simple.", class = "page-subtitle")
            )
          ),
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Matrice de correlation (variables numeriques)")),
            DTOutput("correlation_table")
          ),
          br(),
          fluidRow(
            column(
              4,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Parametres de regression")),
                uiOutput("reg_x_ui"),
                uiOutput("reg_y_ui")
              )
            ),
            column(
              8,
              div(
                class = "pbi-card",
                div(class = "pbi-tile-header", span("Nuage de points & droite de regression")),
                plotOutput("regression_plot", height = "340px")
              )
            )
          ),
          br(),
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Resume statistique du modele lineaire")),
            verbatimTextOutput("regression_text")
          )
        ),

        # -------- 7. CONSULTANT IA + EXPLAINABLE AI --------
        tabPanelBody(
          "nav_consultant",
          ai_consultant_ui("ai")
        ),

        # -------- 8. AUTOMATIC PROFESSIONAL REPORT & EXPORT --------
        tabPanelBody(
          "nav_export",
          exportation_ui("export_studio")
        )
      )
    )
  )
)

# ------------------------- SERVEUR -------------------------

server <- function(input, output, session) {

  # Demarrage VIDE : aucune donnee prechargee
  rv <- reactiveValues(
    data         = NULL,
    raw_data     = NULL,
    source       = "Aucune donnee chargee",
    last_upload  = NULL,
    excel_sheets = character(0),
    is_cleaned   = FALSE
  )

  # Navigation Power BI sidebar
  nav_ids <- c(
    "nav_dashboard", "nav_exploration", "nav_quality",
    "nav_stats", "nav_dataviz", "nav_advanced",
    "nav_consultant", "nav_export"
  )
  lapply(nav_ids, function(nid) {
    observeEvent(input[[nid]], {
      updateTabsetPanel(session, "main_nav", selected = nid)
    }, ignoreInit = TRUE)
  })

  switch_to_tab <- function(tab_id) {
    updateTabsetPanel(session, "main_nav", selected = tab_id)
    session$sendCustomMessage("pbi_activate_tab", tab_id)
  }

  observeEvent(input$quick_goto_export, { switch_to_tab("nav_export") }, ignoreInit = TRUE)
  observeEvent(input$dash_goto_quality, { switch_to_tab("nav_quality") }, ignoreInit = TRUE)
  observeEvent(input$alert_goto_quality, { switch_to_tab("nav_quality") }, ignoreInit = TRUE)

  output$topbar_source <- renderText({
    if (is.null(rv$data)) return("Aucune donnee chargee")
    d <- as.data.frame(rv$data)
    sprintf("%s | %s lignes x %d col.", rv$source, format(nrow(d), big.mark = " "), ncol(d))
  })

  # Helper commun d'import CSV / Excel (utilise par Dashboard ET Exploration)
  handle_uploaded_file <- function(file_info, sheet_val = NULL, use_header = TRUE) {
    req(file_info)
    ext <- tolower(tools::file_ext(file_info$name))
    loaded <- tryCatch({
      if (ext == "csv") {
        read.csv(file_info$datapath, header = isTRUE(use_header),
                 stringsAsFactors = FALSE, check.names = TRUE, fileEncoding = "UTF-8",
                 na.strings = c("", "NA", "N/A", "NULL", "null", "NaN", "nan"))
      } else if (ext %in% c("xlsx", "xls")) {
        sel <- sheet_val
        if (is.null(sel) || !nzchar(sel)) sel <- 1
        readxl::read_excel(file_info$datapath, sheet = sel, col_names = isTRUE(use_header),
                           na = c("", "NA", "N/A", "NULL", "null", "NaN", "nan"))
      } else {
        stop("Format non supporte. Choisissez un fichier CSV ou Excel.")
      }
    }, error = function(e) {
      showNotification(paste("Erreur de lecture :", e$message), type = "error", duration = 8)
      NULL
    })

    if (!is.null(loaded)) {
      loaded <- as.data.frame(loaded, check.names = TRUE)
      if (ncol(loaded) == 0 || nrow(loaded) == 0) {
        showNotification("Le fichier est vide ou ne contient aucune colonne.", type = "error")
      } else {
        names(loaded) <- make.unique(names(loaded))
        loaded <- convert_numeric_columns(loaded)
        rv$raw_data <- loaded
        rv$data <- loaded
        rv$source <- file_info$name
        rv$is_cleaned <- FALSE
        rv$last_upload <- file_info

        # Diagnostic qualite immediat apres upload
        q <- tryCatch(data_quality_report(loaded), error = function(e) NULL)
        if (!is.null(q)) {
          total_issues <- q$missing_count + q$invalid_count
          pct_issues <- round(100 * total_issues / max(1, nrow(loaded) * ncol(loaded)), 2)
          if (pct_issues >= 5 || q$score < 85 || q$duplicate_count > 0) {
            showNotification(
              sprintf(
                "Qualite des donnees (%d/100) : %d valeur(s) manquante(s)/NaN (%.1f%%) et %d doublon(s) detecte(s). Il est recommande de nettoyer vos donnees !",
                q$score, total_issues, pct_issues, q$duplicate_count
              ),
              type = "warning", duration = 12
            )
          } else {
            showNotification("Fichier importe avec succes. Qualite des donnees satisfaisante.", type = "message")
          }
        }
      }
    }
  }

  # Upload depuis Dashboard
  observeEvent(input$dash_file, {
    req(input$dash_file)
    ext <- tolower(tools::file_ext(input$dash_file$name))
    if (ext %in% c("xlsx", "xls")) {
      sheets <- tryCatch(readxl::excel_sheets(input$dash_file$datapath), error = function(e) character(0))
      rv$excel_sheets <- sheets
      updateSelectInput(session, "dash_sheet", choices = sheets, selected = if (length(sheets)) sheets[1] else NULL)
      updateSelectInput(session, "sheet", choices = sheets, selected = if (length(sheets)) sheets[1] else NULL)
      handle_uploaded_file(input$dash_file, if (length(sheets)) sheets[1] else NULL, input$dash_header)
    } else {
      rv$excel_sheets <- character(0)
      updateSelectInput(session, "dash_sheet", choices = character(0))
      updateSelectInput(session, "sheet", choices = character(0))
      handle_uploaded_file(input$dash_file, NULL, input$dash_header)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$dash_sheet, {
    if (!is.null(input$dash_file) && tolower(tools::file_ext(input$dash_file$name)) %in% c("xlsx", "xls")) {
      handle_uploaded_file(input$dash_file, input$dash_sheet, input$dash_header)
    }
  }, ignoreInit = TRUE)

  # Upload depuis Exploration
  observeEvent(input$file, {
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    if (ext %in% c("xlsx", "xls")) {
      sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character(0))
      rv$excel_sheets <- sheets
      updateSelectInput(session, "sheet", choices = sheets, selected = if (length(sheets)) sheets[1] else NULL)
      updateSelectInput(session, "dash_sheet", choices = sheets, selected = if (length(sheets)) sheets[1] else NULL)
      handle_uploaded_file(input$file, if (length(sheets)) sheets[1] else NULL, input$header)
    } else {
      rv$excel_sheets <- character(0)
      updateSelectInput(session, "sheet", choices = character(0))
      updateSelectInput(session, "dash_sheet", choices = character(0))
      handle_uploaded_file(input$file, NULL, input$header)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$sheet, {
    if (!is.null(input$file) && tolower(tools::file_ext(input$file$name)) %in% c("xlsx", "xls")) {
      handle_uploaded_file(input$file, input$sheet, input$header)
    }
  }, ignoreInit = TRUE)

  # Vider les donnees
  observeEvent(input$clear_data, {
    rv$data <- NULL
    rv$raw_data <- NULL
    rv$source <- "Aucune donnee chargee"
    rv$is_cleaned <- FALSE
    showNotification("Les donnees ont ete videes.", type = "message")
  })

  # Nettoyage des donnees a la demande (Dashboard ou onglet Data Quality)
  perform_cleaning <- function() {
    req(rv$data)
    res <- clean_dataset_safely(rv$data)
    rv$data <- res$data
    rv$is_cleaned <- TRUE
    showNotification(
      sprintf(
        "Nettoyage effectue : %d ligne(s) retiree(s) (dont %d doublon(s)), %d colonne(s) vide(s) retiree(s), %d cellule(s) NA/NaN imputee(s).",
        res$removed_rows, res$removed_dups, res$removed_cols, res$imputed_cells
      ),
      type = "message", duration = 10
    )
  }

  observeEvent(input$dash_clean_btn, { perform_cleaning() })
  observeEvent(input$quality_clean_btn, { perform_cleaning() })

  observeEvent(input$restore_raw_btn, {
    req(rv$raw_data)
    rv$data <- rv$raw_data
    rv$is_cleaned <- FALSE
    showNotification("Donnees originales restaurees.", type = "message")
  })

  data_current <- reactive({
    validate(
      need(!is.null(rv$data) && is.data.frame(rv$data) && nrow(rv$data) > 0,
           "Aucune donnee chargee. Importez un fichier CSV ou Excel depuis le Dashboard.")
    )
    as.data.frame(rv$data)
  })

  numeric_cols <- reactive({
    d <- data_current()
    names(d)[vapply(d, is.numeric, logical(1))]
  })

  categorical_cols <- reactive({
    d <- data_current()
    names(d)[vapply(d, function(x) is.character(x) || is.factor(x) || is.logical(x), logical(1))]
  })

  # ---------------- MODULES INTEGRES ----------------
  ai_consultant_server("ai", data = data_current, source_name = reactive(rv$source))
  data_visualisation_server("visualisation", data = data_current)
  exportation_server("export_studio", data = data_current, source_name = reactive(rv$source))

  # ---------------- DATA QUALITY ----------------
  quality_report <- reactive({
    data_quality_report(data_current())
  })

  output$dash_quality_btn_ui <- renderUI({
    if (is.null(rv$data)) return(NULL)
    actionButton("dash_goto_quality_2", "Verifier Data Quality",
                 class = "btn-warning btn-sm", icon = icon("shield-halved"))
  })
  observeEvent(input$dash_goto_quality_2, { switch_to_tab("nav_quality") }, ignoreInit = TRUE)

  # Alerte claire sur le Dashboard si beaucoup de NULL / NA / NaN / doublons
  output$dash_quality_alert <- renderUI({
    if (is.null(rv$data)) return(NULL)
    d <- as.data.frame(rv$data)
    q <- data_quality_report(d)
    total_bad <- q$missing_count + q$invalid_count
    pct_bad <- round(100 * total_bad / max(1, nrow(d) * ncol(d)), 2)
    needs_clean <- (pct_bad >= 5) || (q$score < 85) || (total_bad >= 10) || (q$duplicate_count > 0)

    if (needs_clean) {
      div(
        class = "alert alert-warning",
        style = "border-left: 5px solid #d97706; background:#fffbeb; color:#78350f; border-radius:8px; padding:14px 18px; margin-bottom:16px;",
        fluidRow(
          column(
            8,
            tags$strong(icon("triangle-exclamation"), " Alerte Qualite des Donnees — Nettoyage recommande !"),
            tags$p(
              style = "margin:5px 0 0 0; font-size:13px;",
              sprintf(
                "Votre fichier contient %d valeur(s) manquante(s)/NaN/NULL (%.2f%%), %d cellule(s) invalide(s) et %d ligne(s) dupliquee(s) (Score : %d/100). Nettoyez vos donnees pour eviter des biais dans les graphiques et analyses.",
                q$missing_count, pct_bad, q$invalid_count, q$duplicate_count, q$score
              )
            )
          ),
          column(
            4,
            style = "text-align:right; padding-top:6px;",
            actionButton("alert_goto_quality", "Voir Data Quality", class = "btn-default btn-sm", icon = icon("magnifying-glass")),
            actionButton("dash_clean_btn", "Nettoyer les donnees", class = "btn-warning btn-sm",
                         icon = icon("broom"), style = "margin-left:6px;")
          )
        )
      )
    } else {
      div(
        class = "alert alert-success",
        style = "border-left: 5px solid #1b7f3b; background:#f0fdf4; color:#14532d; border-radius:8px; padding:10px 16px; margin-bottom:16px;",
        fluidRow(
          column(
            8,
            tags$strong(icon("check-circle"), sprintf(" Qualite des donnees : %d/100 (%s)", q$score, q$status)),
            if (isTRUE(rv$is_cleaned)) tags$span(style = "margin-left:8px; font-size:12px;", "(Donnees nettoyees)")
          ),
          column(
            4,
            style = "text-align:right;",
            actionButton("alert_goto_quality", "Details Data Quality", class = "btn-default btn-xs"),
            if (isTRUE(rv$is_cleaned)) {
              actionButton("restore_raw_btn", "Restaurer brut", class = "btn-default btn-xs", style = "margin-left:6px;")
            }
          )
        )
      )
    }
  })

  output$quality_actions_ui <- renderUI({
    if (is.null(rv$data)) return(NULL)
    div(
      style = "display:flex; gap:8px;",
      actionButton("quality_clean_btn", "Nettoyer les donnees (NULL / NaN / doublons)",
                   class = "btn-warning btn-sm", icon = icon("broom")),
      if (isTRUE(rv$is_cleaned)) {
        actionButton("restore_raw_btn", "Restaurer donnees originales",
                     class = "btn-default btn-sm", icon = icon("rotate-left"))
      }
    )
  })

  output$quality_warning_banner <- renderUI({
    d <- data_current()
    q <- quality_report()
    total_bad <- q$missing_count + q$invalid_count
    pct_bad <- round(100 * total_bad / max(1, nrow(d) * ncol(d)), 2)
    if (pct_bad >= 5 || q$score < 85 || q$duplicate_count > 0) {
      div(
        class = "alert alert-danger",
        style = "border-left: 5px solid #b3261e; border-radius:8px;",
        tags$strong(icon("exclamation-circle"), " Beaucoup de valeurs NULL / NA / NaN ou doublons detectes : "),
        sprintf("%d manquants (%.2f%%), %d invalides, %d doublons. Cliquez sur 'Nettoyer les donnees' ci-dessus pour assainir le jeu de donnees.",
                q$missing_count, pct_bad, q$invalid_count, q$duplicate_count)
      )
    } else NULL
  })

  output$quality_score_card <- renderUI({
    q <- quality_report()
    score_color <- if (q$score >= 75) "#1b7f3b" else if (q$score >= 60) "#c77700" else "#b3261e"
    div(
      class = "stat-card accent-teal",
      div(class = "stat-label", "Data Quality Score"),
      div(class = "stat-number", style = paste0("color:", score_color, ";"), paste0(q$score, "/100")),
      div(class = "stat-meta", tags$strong(q$status))
    )
  })

  output$quality_issues <- renderDT({
    datatable(quality_report()$issues, options = list(dom = "t", paging = FALSE, searching = FALSE), rownames = FALSE)
  })

  output$quality_col_details <- renderDT({
    d <- data_current()
    det <- data.frame(
      Colonne = names(d),
      Type = vapply(d, function(x) class(x)[1], character(1)),
      NULL_NA_NaN = vapply(d, function(x) sum(is.na(x)) + if (is.numeric(x)) sum(!is.na(x) & !is.finite(x)) else 0L, integer(1)),
      Pourcentage_NA = vapply(d, function(x) round(100 * mean(is.na(x)), 2), numeric(1)),
      Cellules_vides = vapply(d, function(x) if (is.character(x)) sum(!is.na(x) & trimws(x) == "") else 0L, integer(1)),
      stringsAsFactors = FALSE
    )
    det <- det[order(det$NULL_NA_NaN, decreasing = TRUE), , drop = FALSE]
    datatable(det, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  output$quality_recommendations <- renderUI({
    tags$ul(lapply(quality_report()$recommendations, tags$li))
  })

  # ---------------- DASHBOARD (VIDE AU DEMARRAGE) ----------------
  output$dashboard_content_ui <- renderUI({
    if (is.null(rv$data)) {
      return(
        div(
          class = "pbi-empty-state",
          tags$div(style = "font-size:38px; color:#2878bd; margin-bottom:10px;", icon("cloud-arrow-up")),
          h3(style = "color:#142b4a; margin-top:0;", "Aucune donnee chargee pour le moment"),
          p(style = "color:#64748b; max-width:560px; margin:0 auto 12px auto;",
            "Utilisez le bouton 'Upload Data (CSV / Excel)' ci-dessus pour importer votre fichier. Des l'importation, AHALAB Intelligence affichera les KPIs, verifiera les valeurs NULL/NaN et activera tous les modules analytiques.")
        )
      )
    }

    tagList(
      fluidRow(
        column(3, uiOutput("card_rows")),
        column(3, uiOutput("card_cols")),
        column(3, uiOutput("card_numeric")),
        column(3, uiOutput("card_quality_kpi"))
      ),
      fluidRow(
        column(
          7,
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Apercu matriciel des donnees"), span(style = "color:#64748b; font-size:11px; font-weight:500;", "8 premieres lignes")),
            DTOutput("dashboard_preview")
          )
        ),
        column(
          5,
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Repartition des types de variables"), span(style = "color:#64748b; font-size:11px; font-weight:500;", "Structure")),
            plotOutput("type_plot", height = "290px")
          )
        )
      ),
      br(),
      fluidRow(
        column(
          6,
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Completude & Valeurs manquantes (NULL / NaN)"), span(style = "color:#64748b; font-size:11px; font-weight:500;", "Top variables")),
            plotOutput("dash_missing_plot", height = "240px")
          )
        ),
        column(
          6,
          div(
            class = "pbi-card",
            div(class = "pbi-tile-header", span("Metadonnees de la source active"), icon("circle-info")),
            verbatimTextOutput("data_source")
          )
        )
      )
    )
  })

  output$card_rows <- renderUI({
    d <- data_current()
    div(class = "stat-card",
        div(class = "stat-label", "Observations"),
        div(class = "stat-number", format(nrow(d), big.mark = " ")),
        div(class = "stat-meta", "Lignes chargees"))
  })

  output$card_cols <- renderUI({
    d <- data_current()
    div(class = "stat-card accent-navy",
        div(class = "stat-label", "Variables"),
        div(class = "stat-number", ncol(d)),
        div(class = "stat-meta", sprintf("%d qual. / autres", ncol(d) - length(numeric_cols()))))
  })

  output$card_numeric <- renderUI({
    div(class = "stat-card accent-teal",
        div(class = "stat-label", "Variables numeriques"),
        div(class = "stat-number", length(numeric_cols())),
        div(class = "stat-meta", "Utilisables en modelisation"))
  })

  output$card_quality_kpi <- renderUI({
    q <- quality_report()
    col_hex <- if (q$score >= 75) "#1b7f3b" else if (q$score >= 60) "#c77700" else "#b3261e"
    div(class = "stat-card accent-amber",
        div(class = "stat-label", "Qualite & Completude"),
        div(class = "stat-number", style = paste0("color:", col_hex, ";"), paste0(q$score, "/100")),
        div(class = "stat-meta", sprintf("%s val. manquantes", format(q$missing_count, big.mark = " "))))
  })

  output$dashboard_preview <- renderDT({
    datatable(head(data_current(), 8), options = list(scrollX = TRUE, pageLength = 5, dom = "tip"), rownames = FALSE)
  })

  output$type_plot <- renderPlot({
    d <- data_current()
    types <- vapply(d, function(x) if (is.numeric(x)) "Numerique" else "Qualitative / autre", character(1))
    counts <- as.data.frame(table(types))
    ggplot(counts, aes(x = types, y = Freq, fill = types)) +
      geom_col(width = 0.52, show.legend = FALSE) +
      scale_fill_manual(values = c("#142b4a", "#2878bd")) +
      geom_text(aes(label = Freq), vjust = -0.4, size = 4.8, fontface = "bold", color = "#142b4a") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "Nombre de colonnes") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank())
  })

  output$dash_missing_plot <- renderPlot({
    d <- data_current()
    na_pct <- vapply(d, function(x) round(100 * mean(is.na(x)), 2), numeric(1))
    df_na <- data.frame(Variable = names(na_pct), Pct = as.numeric(na_pct), stringsAsFactors = FALSE)
    df_na <- df_na[order(df_na$Pct, decreasing = TRUE), , drop = FALSE]
    df_na <- head(df_na, 8)
    if (all(df_na$Pct == 0)) {
      return(
        ggplot() +
          annotate("text", x = 0.5, y = 0.5, label = "100% complet : aucune valeur manquante detectee",
                   color = "#1b7f3b", fontface = "bold", size = 4.5) +
          theme_void()
      )
    }
    ggplot(df_na, aes(x = reorder(Variable, Pct), y = Pct)) +
      geom_col(fill = "#d97706", width = 0.6) +
      coord_flip() +
      geom_text(aes(label = paste0(Pct, "%")), hjust = -0.15, size = 3.5, color = "#142b4a") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "% Valeurs manquantes") +
      theme_minimal(base_size = 11.5)
  })

  output$data_source <- renderText({
    paste(
      "Fichier utilise :", rv$source,
      "\nDimensions :", nrow(data_current()), "lignes x", ncol(data_current()), "colonnes",
      "\nScore Qualite :", paste0(quality_report()$score, "/100 (", quality_report()$status, ")")
    )
  })

  # ---------------- EXPLORATION ----------------
  output$data_table <- renderDT({
    datatable(data_current(), filter = "top", options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  output$structure_text <- renderPrint({ str(data_current()) })
  output$summary_table <- renderDT({
    d <- data_current()
    info <- data.frame(
      Variable = names(d),
      Type = vapply(d, function(x) paste(class(x), collapse = "/"), character(1)),
      Valeurs_manquantes = vapply(d, function(x) sum(is.na(x)), integer(1)),
      Valeurs_distinctes = vapply(d, function(x) length(unique(x[!is.na(x)])), integer(1)),
      row.names = NULL
    )
    datatable(info, options = list(dom = "tip", pageLength = 10), rownames = FALSE)
  })

  # ---------------- ANALYSE STATISTIQUE ----------------
  output$numeric_select_ui <- renderUI({
    cols <- numeric_cols()
    if (!length(cols)) return(helpText("Aucune variable numerique disponible."))
    selectInput("stat_var", "Variable numerique", choices = cols, selected = cols[1])
  })
  output$descriptive_table <- renderDT({
    req(input$stat_var)
    d <- data_current()
    req(input$stat_var %in% names(d))
    x <- safe_numeric(d[[input$stat_var]])
    validate(need(length(x) > 0, "Cette variable ne contient aucune valeur numerique exploitable."))
    res <- data.frame(
      Indicateur = c("Nombre de valeurs", "Moyenne", "Mediane", "Ecart-type",
                     "Minimum", "Maximum", "Premier quartile", "Troisieme quartile"),
      Valeur = round(c(length(x), mean(x), median(x), sd(x), min(x), max(x),
                       unname(quantile(x, 0.25)), unname(quantile(x, 0.75))), 4)
    )
    datatable(res, options = list(dom = "t"), rownames = FALSE)
  })
  output$categorical_select_ui <- renderUI({
    cols <- categorical_cols()
    if (!length(cols)) return(helpText("Aucune variable qualitative disponible."))
    selectInput("cat_var", "Variable qualitative", choices = cols, selected = cols[1])
  })
  output$frequency_table <- renderDT({
    req(input$cat_var)
    d <- data_current()
    req(input$cat_var %in% names(d))
    values <- as.character(d[[input$cat_var]])
    values[is.na(values)] <- "(Manquant)"
    freq <- as.data.frame(sort(table(values), decreasing = TRUE))
    names(freq) <- c("Modalite", "Effectif")
    freq$Pourcentage <- round(100 * freq$Effectif / sum(freq$Effectif), 2)
    datatable(freq, options = list(pageLength = 10), rownames = FALSE)
  })

  # ---------------- ANALYSE AVANCEE ----------------
  output$correlation_table <- renderDT({
    cols <- numeric_cols()
    validate(need(length(cols) >= 2, "Il faut au moins deux variables numeriques pour calculer la correlation."))
    d <- data_current()[, cols, drop = FALSE]
    d <- d[, vapply(d, function(x) sum(!is.na(x)) > 1 && length(unique(x[!is.na(x)])) > 1, logical(1)), drop = FALSE]
    validate(need(ncol(d) >= 2, "Il faut au moins deux variables numeriques non constantes."))
    cor_matrix <- suppressWarnings(cor(d, use = "pairwise.complete.obs"))
    datatable(round(cor_matrix, 3), options = list(scrollX = TRUE, dom = "t"), rownames = TRUE)
  })

  output$reg_x_ui <- renderUI({
    cols <- numeric_cols()
    if (length(cols) < 2) return(helpText("Deux variables numeriques sont necessaires."))
    selectInput("reg_x", "Variable explicative (X)", choices = cols, selected = cols[1])
  })
  output$reg_y_ui <- renderUI({
    cols <- numeric_cols()
    if (length(cols) < 2) return(helpText("Deux variables numeriques sont necessaires."))
    selectInput("reg_y", "Variable a expliquer (Y)", choices = cols, selected = cols[2])
  })

  regression_model <- reactive({
    d <- data_current()
    req(input$reg_x, input$reg_y)
    validate(need(input$reg_x != input$reg_y, "Choisissez deux variables differentes."))
    validate(need(input$reg_x %in% names(d) && input$reg_y %in% names(d), "Variables indisponibles."))
    validate(need(is.numeric(d[[input$reg_x]]) && is.numeric(d[[input$reg_y]]), "Deux variables numeriques requises."))
    model_data <- data.frame(x = d[[input$reg_x]], y = d[[input$reg_y]])
    model_data <- model_data[complete.cases(model_data), , drop = FALSE]
    validate(need(nrow(model_data) >= 3, "Il faut au moins trois lignes completes."))
    validate(need(length(unique(model_data$x)) > 1, "La variable X doit varier."))
    lm(y ~ x, data = model_data)
  })

  output$regression_text <- renderPrint({ print(summary(regression_model())) })
  output$regression_plot <- renderPlot({
    model <- regression_model()
    model_data <- model$model
    names(model_data) <- c("y", "x")
    ggplot(model_data, aes(x = x, y = y)) +
      geom_point(color = "#2878bd", alpha = 0.7, size = 2.2) +
      geom_smooth(method = "lm", se = TRUE, color = "#d97706", fill = "#fde68a") +
      labs(x = input$reg_x, y = input$reg_y, title = paste("Regression :", input$reg_y, "~", input$reg_x)) +
      theme_minimal(base_size = 12.5)
  })
}

# ------------------------- LANCEMENT -------------------------
shinyApp(ui = ui, server = server)
