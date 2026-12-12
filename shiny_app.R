# =====================================================================
# DATALAB INTELLIGENCE - POWER BI STYLE ANALYTICS SUITE (shiny_app.R)
# Interface professionnelle de type Power BI regroupant :
#   Dashboard, Exploration, Data Quality, Analyse statistique,
#   Data Visualisation (+ Explainable AI), Analyse avancee,
#   Consultant IA (+ Smart Recommendations XAI) & Exportation (PDF/DOCX).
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

make_demo_data <- function() {
  if (file.exists("datasets/dataset_movies_1000.xlsx")) {
    df <- tryCatch(as.data.frame(readxl::read_excel("datasets/dataset_movies_1000.xlsx")), error = function(e) NULL)
    if (!is.null(df) && nrow(df) > 0) return(convert_numeric_columns(df))
  }
  if (file.exists("datasets/cleaned_data.csv")) {
    df <- tryCatch(utils::read.csv("datasets/cleaned_data.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
    if (!is.null(df) && nrow(df) > 0) return(convert_numeric_columns(df))
  }
  data.frame(
    Annee        = rep(2020:2024, each = 4),
    Segment      = rep(c("Retail", "Corporate", "Public", "Online"), times = 5),
    Region       = rep(c("Nord", "Centre", "Sud", "Est"), length.out = 20),
    Ventes       = c(120, 185, 95, 210, 135, 195, 102, 240, 150, 210, 118, 275, 165, 230, 125, 310, 180, 255, 140, 345),
    Marge_Pct    = c(18, 22, 15, 28, 19, 23, 16, 29, 20, 24, 17, 30, 21, 25, 18, 31, 22, 26, 19, 32),
    Satisfaction = c(4.1, 4.3, 3.8, 4.6, 4.2, 4.4, 3.9, 4.7, 4.3, 4.4, 4.0, 4.8, 4.4, 4.5, 4.1, 4.8, 4.5, 4.6, 4.2, 4.9),
    stringsAsFactors = FALSE
  )
}

demo_source_label <- function() {
  if (file.exists("datasets/dataset_movies_1000.xlsx")) return("dataset_movies_1000.xlsx (demonstration)")
  if (file.exists("datasets/cleaned_data.csv")) return("cleaned_data.csv (demonstration)")
  "Jeu de donnees de demonstration integre"
}

# ------------------------- INTERFACE UTILISATEUR (POWER BI DESIGN) -------------------------

ui <- navbarPage(
  title = tags$span(
    class = "pbi-brand",
    tags$span(class = "pbi-logo-mark", icon("chart-column")),
    tags$span("DataLab"),
    tags$span(class = "pbi-brand-sub", "Intelligence BI")
  ),
  id = "main_nav",
  collapsible = TRUE,

  header = tags$head(
    tags$style(HTML("
      /* ===== POWER BI PROFESSIONAL THEME ===== */
      :root {
        --pbi-dark: #111827;
        --pbi-header: #1b2432;
        --pbi-gold: #f2c811;
        --pbi-blue: #0078d4;
        --pbi-blue-dark: #005a9e;
        --pbi-teal: #0d9488;
        --pbi-canvas: #f3f2f1;
        --pbi-card: #ffffff;
        --pbi-border: #e1dfdd;
        --pbi-text: #252423;
        --pbi-muted: #605e5c;
      }

      body {
        background-color: var(--pbi-canvas);
        color: var(--pbi-text);
        font-family: 'Segoe UI', -apple-system, BlinkMacSystemFont, Roboto, sans-serif;
        font-size: 13.5px;
      }

      /* Barre de navigation superieure facon Power BI Service */
      .navbar {
        background-color: var(--pbi-dark) !important;
        border: 0 !important;
        border-bottom: 2px solid #293548 !important;
        margin-bottom: 0 !important;
        min-height: 52px;
        box-shadow: 0 2px 8px rgba(0, 0, 0, 0.16);
      }
      .navbar-brand {
        padding: 13px 18px !important;
        height: 52px !important;
      }
      .pbi-brand {
        display: inline-flex;
        align-items: center;
        gap: 9px;
        color: #ffffff;
        font-weight: 700;
        font-size: 16px;
        letter-spacing: -0.01em;
      }
      .pbi-logo-mark {
        display: inline-flex;
        align-items: center;
        justify-content: center;
        width: 26px;
        height: 26px;
        border-radius: 5px;
        background: linear-gradient(135deg, #f2c811 0%, #e0a800 100%);
        color: #111827;
        font-size: 13px;
      }
      .pbi-brand-sub {
        font-weight: 400;
        font-size: 13px;
        color: #94a3b8;
        border-left: 1px solid #334155;
        padding-left: 8px;
      }

      .navbar-default .navbar-nav > li > a {
        color: #cbd5e1 !important;
        font-weight: 600;
        font-size: 13px;
        padding: 15px 14px !important;
        border-bottom: 3px solid transparent;
        transition: all 0.15s ease;
      }
      .navbar-default .navbar-nav > li > a:hover {
        color: #ffffff !important;
        background-color: rgba(255, 255, 255, 0.06) !important;
      }
      .navbar-default .navbar-nav > .active > a,
      .navbar-default .navbar-nav > .active > a:hover,
      .navbar-default .navbar-nav > .active > a:focus {
        background-color: #1e293b !important;
        color: #ffffff !important;
        border-bottom: 3px solid var(--pbi-gold) !important;
      }

      /* Ruban contextuel Power BI */
      .pbi-ribbon {
        background: #ffffff;
        border-bottom: 1px solid var(--pbi-border);
        padding: 8px 24px;
        margin-bottom: 16px;
        display: flex;
        justify-content: space-between;
        align-items: center;
        flex-wrap: wrap;
        gap: 12px;
        box-shadow: 0 1px 3px rgba(0, 0, 0, 0.04);
      }
      .pbi-ribbon-left {
        display: flex;
        align-items: center;
        gap: 14px;
        flex-wrap: wrap;
      }
      .pbi-pill {
        display: inline-flex;
        align-items: center;
        gap: 6px;
        background: #f3f2f1;
        border: 1px solid #edebe9;
        color: #323130;
        padding: 4px 10px;
        border-radius: 4px;
        font-size: 12px;
        font-weight: 600;
      }
      .pbi-pill-accent {
        background: #eff6fc;
        border-color: #c7e0f4;
        color: #005a9e;
      }

      .container-fluid { padding-left: 22px; padding-right: 22px; max-width: 1600px; }

      /* En-tetes de page BI */
      .page-title {
        color: #111827;
        font-weight: 700;
        font-size: 21px;
        margin: 4px 0 4px 0;
        letter-spacing: -0.01em;
      }
      .pbi-page-sub {
        color: var(--pbi-muted);
        font-size: 13px;
        margin-bottom: 16px;
      }

      /* Tuiles / Cartes Power BI */
      .panel, .well, .pbi-card {
        background: var(--pbi-card) !important;
        border: 1px solid var(--pbi-border) !important;
        border-radius: 6px !important;
        box-shadow: 0 1.6px 3.6px rgba(0, 0, 0, 0.06), 0 0.3px 0.9px rgba(0, 0, 0, 0.04) !important;
        padding: 16px 18px !important;
        margin-bottom: 16px;
      }
      .pbi-card-title {
        font-size: 12px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        color: #484644;
        border-bottom: 1px solid #f3f2f1;
        padding-bottom: 8px;
        margin: 0 0 12px 0;
        display: flex;
        justify-content: space-between;
        align-items: center;
      }

      /* Cartes KPI Power BI */
      .stat-card {
        background: #ffffff;
        border: 1px solid var(--pbi-border);
        border-top: 3px solid var(--pbi-blue);
        border-radius: 6px;
        padding: 14px 18px;
        margin-bottom: 16px;
        min-height: 102px;
        box-shadow: 0 1.6px 3.6px rgba(0, 0, 0, 0.06);
        transition: transform 0.12s ease, box-shadow 0.12s ease;
      }
      .stat-card:hover {
        transform: translateY(-1px);
        box-shadow: 0 4px 10px rgba(0, 0, 0, 0.09);
      }
      .stat-card.gold   { border-top-color: #f2c811; }
      .stat-card.teal   { border-top-color: #0d9488; }
      .stat-card.indigo { border-top-color: #4f46e5; }
      .stat-card.amber  { border-top-color: #d97706; }

      .stat-label {
        color: var(--pbi-muted);
        font-size: 11.5px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.04em;
      }
      .stat-number {
        color: #111827;
        font-size: 28px;
        font-weight: 700;
        line-height: 1.2;
        margin-top: 6px;
        font-variant-numeric: tabular-nums;
      }
      .stat-meta {
        color: #605e5c;
        font-size: 11.5px;
        margin-top: 4px;
      }

      /* Boutons style Microsoft Fluent / Power BI */
      .btn {
        border-radius: 4px !important;
        font-weight: 600 !important;
        font-size: 12.5px !important;
        padding: 7px 14px !important;
        transition: background-color 0.12s ease;
      }
      .btn-primary {
        background-color: var(--pbi-blue) !important;
        border-color: var(--pbi-blue) !important;
        color: #ffffff !important;
      }
      .btn-primary:hover {
        background-color: var(--pbi-blue-dark) !important;
        border-color: var(--pbi-blue-dark) !important;
      }
      .btn-info {
        background-color: #0f766e !important;
        border-color: #0f766e !important;
        color: #ffffff !important;
      }
      .btn-info:hover {
        background-color: #115e59 !important;
      }
      .btn-success {
        background-color: #107c10 !important;
        border-color: #107c10 !important;
      }
      .btn-danger {
        background-color: #a4262c !important;
        border-color: #a4262c !important;
      }

      /* Inputs & Tableaux DT */
      .form-control, .selectize-input {
        border-radius: 4px !important;
        border-color: #c8c6c4 !important;
        box-shadow: none !important;
      }
      .form-control:focus {
        border-color: var(--pbi-blue) !important;
      }
      .dataTables_wrapper {
        background: #ffffff;
        padding: 6px 2px;
        border-radius: 4px;
      }
      table.dataTable thead th {
        background-color: #1b2432 !important;
        color: #ffffff !important;
        font-size: 12px;
        font-weight: 600;
        border-bottom: 2px solid var(--pbi-blue) !important;
      }
      table.dataTable tbody td {
        font-size: 12.5px;
        color: #323130;
      }
      .help-text, .help-block { color: var(--pbi-muted); font-size: 12px; }
    ")),
    div(
      class = "pbi-ribbon",
      div(
        class = "pbi-ribbon-left",
        div(
          class = "pbi-pill pbi-pill-accent",
          icon("database"),
          tags$span("Source :"),
          textOutput("topbar_source", inline = TRUE)
        ),
        uiOutput("topbar_quality_pill")
      ),
      div(
        style = "display:flex; align-items:center; gap:10px;",
        if (!nzchar(Sys.getenv("GEMINI_API_KEY"))) {
          tags$div(
            style = "display:flex; align-items:center; gap:6px;",
            tags$label(`for` = "global_gemini_key",
                       style = "margin:0; font-size:12px; font-weight:600; color:#323130;",
                       icon("key"), " Cle Gemini :"),
            tags$input(id = "global_gemini_key", type = "password",
                       class = "form-control input-sm shiny-bound-input",
                       placeholder = "AIza... (partagee sur tous les onglets)",
                       style = "width:240px; display:inline-block;")
          )
        } else {
          tags$span(
            class = "pbi-pill",
            style = "background:#dff6dd; border-color:#bad8b6; color:#107c10;",
            icon("check-circle"), " GEMINI_API_KEY active"
          )
        }
      )
    )
  ),

  # ------------------------- 1. DASHBOARD (POWER BI CANVAS) -------------------------
  tabPanel(
    "Dashboard",
    fluidPage(
      h2("Vue Executive — Tableau de bord BI", class = "page-title"),
      p(class = "pbi-page-sub", "Synthese instantanee des indicateurs cles, structure des donnees et niveau de qualite."),
      fluidRow(
        column(3, uiOutput("card_rows")),
        column(3, uiOutput("card_cols")),
        column(3, uiOutput("card_numeric")),
        column(3, uiOutput("card_missing"))
      ),
      fluidRow(
        column(
          7,
          div(
            class = "pbi-card",
            div(class = "pbi-card-title", tags$span("Apercu rapide du jeu de donnees"), tags$span(style = "color:#0078d4;", "Table")),
            DTOutput("dashboard_preview")
          )
        ),
        column(
          5,
          div(
            class = "pbi-card",
            div(class = "pbi-card-title", tags$span("Repartition des types & qualite"), tags$span(style = "color:#0d9488;", "Profil")),
            plotOutput("type_plot", height = "250px"),
            hr(style = "margin:10px 0;"),
            uiOutput("dashboard_quality_bar")
          )
        )
      ),
      div(
        class = "pbi-card",
        div(class = "pbi-card-title", tags$span("Metadonnees de la source active"), tags$span("Infos")),
        verbatimTextOutput("data_source")
      )
    )
  ),

  # ------------------------- 2. EXPLORATION -------------------------
  tabPanel(
    "Exploration",
    fluidPage(
      h2("Importation & Exploration des donnees", class = "page-title"),
      p(class = "pbi-page-sub", "Importez un fichier CSV ou Excel et inspectez chaque colonne."),
      fluidRow(
        column(
          4,
          div(
            class = "pbi-card",
            div(class = "pbi-card-title", "Connecteur de donnees"),
            fileInput("file", "Importer un fichier CSV ou Excel", accept = c(".csv", ".xlsx", ".xls")),
            selectInput("sheet", "Feuille Excel", choices = NULL),
            checkboxInput("header", "La premiere ligne contient les noms des colonnes", TRUE),
            actionButton("reset_demo", "Recharger les donnees de demonstration", class = "btn-default", width = "100%"),
            br(), br(),
            helpText("Formats acceptes : CSV, XLSX et XLS.")
          )
        ),
        column(
          8,
          div(
            class = "pbi-card",
            div(class = "pbi-card-title", "Table des donnees (filtrable)"),
            DTOutput("data_table")
          )
        )
      ),
      div(
        class = "pbi-card",
        div(class = "pbi-card-title", "Structure et profil des variables"),
        verbatimTextOutput("structure_text"),
        DTOutput("summary_table")
      )
    )
  ),

  # ------------------------- 3. DATA QUALITY -------------------------
  tabPanel(
    "Data Quality",
    fluidPage(
      h2("Automatic Data Quality", class = "page-title"),
      p(class = "pbi-page-sub", "Audit automatique de completude, doublons et anomalies structurelles."),
      fluidRow(
        column(4, uiOutput("quality_score_card")),
        column(
          8,
          div(
            class = "pbi-card",
            div(class = "pbi-card-title", "Problemes detectes"),
            DTOutput("quality_issues")
          )
        )
      ),
      div(
        class = "pbi-card",
        div(class = "pbi-card-title", "Recommandations de nettoyage"),
        uiOutput("quality_recommendations"),
        helpText("Les donnees originales ne sont pas modifiees automatiquement.")
      )
    )
  ),

  # ------------------------- 4. ANALYSE STATISTIQUE -------------------------
  tabPanel(
    "Analyse statistique",
    fluidPage(
      h2("Analyse statistique descriptive", class = "page-title"),
      p(class = "pbi-page-sub", "Indicateurs de tendance centrale, dispersion et distribution des modalites."),
      fluidRow(
        column(4, div(class = "pbi-card", div(class = "pbi-card-title", "Variable numerique"), uiOutput("numeric_select_ui"))),
        column(8, div(class = "pbi-card", div(class = "pbi-card-title", "Indicateurs statistiques"), DTOutput("descriptive_table")))
      ),
      fluidRow(
        column(4, div(class = "pbi-card", div(class = "pbi-card-title", "Variable qualitative"), uiOutput("categorical_select_ui"))),
        column(8, div(class = "pbi-card", div(class = "pbi-card-title", "Frequences et proportions"), DTOutput("frequency_table")))
      )
    )
  ),

  # ------------------------- 5. DATA VISUALISATION STUDIO + EXPLAINABLE AI -------------------------
  tabPanel(
    "Data Visualisation",
    data_visualisation_ui("visualisation")
  ),

  # ------------------------- 6. ANALYSE AVANCEE -------------------------
  tabPanel(
    "Analyse avancee",
    fluidPage(
      h2("Correlation et regression", class = "page-title"),
      p(class = "pbi-page-sub", "Etude des relations lineaires entre variables numeriques."),
      div(
        class = "pbi-card",
        div(class = "pbi-card-title", "Matrice de correlation (Pearson)"),
        p(class = "help-text", "La correlation est calculee uniquement entre les variables numeriques."),
        DTOutput("correlation_table")
      ),
      div(
        class = "pbi-card",
        div(class = "pbi-card-title", "Regression lineaire simple"),
        fluidRow(
          column(3, uiOutput("reg_x_ui")),
          column(3, uiOutput("reg_y_ui")),
          column(6, verbatimTextOutput("regression_text"))
        ),
        plotOutput("regression_plot", height = "380px")
      )
    )
  ),

  # ------------------------- 7. CONSULTANT IA -------------------------
  tabPanel(
    "Consultant IA",
    ai_consultant_ui("ai")
  ),

  # ------------------------- 8. EXPORTATION & RAPPORTS -------------------------
  tabPanel(
    "Exportation",
    exportation_ui("export_studio")
  )
)

# ------------------------- SERVEUR -------------------------

server <- function(input, output, session) {

  rv <- reactiveValues(
    data         = make_demo_data(),
    source       = demo_source_label(),
    excel_sheets = character(0)
  )

  shared_key_r <- reactive({
    k <- if (!is.null(input$global_gemini_key)) trimws(input$global_gemini_key) else ""
    if (nzchar(k)) k else trimws(Sys.getenv("GEMINI_API_KEY", unset = ""))
  })

  output$topbar_source <- renderText({
    d <- data_current()
    sprintf("%s (%s x %d)", rv$source, format(nrow(d), big.mark = " "), ncol(d))
  })

  output$topbar_quality_pill <- renderUI({
    q <- quality_report()
    col <- if (q$score >= 75) "#107c10" else if (q$score >= 60) "#c77700" else "#a4262c"
    bg  <- if (q$score >= 75) "#dff6dd" else if (q$score >= 60) "#fff4ce" else "#fde7e9"
    tags$span(
      class = "pbi-pill",
      style = sprintf("background:%s; color:%s; border-color:transparent;", bg, col),
      icon("shield-halved"),
      sprintf("Qualite : %d/100 (%s)", q$score, q$status)
    )
  })

  # Mise a jour des feuilles Excel a l'import
  observeEvent(input$file, {
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    if (ext %in% c("xlsx", "xls")) {
      sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character(0))
      rv$excel_sheets <- sheets
      updateSelectInput(session, "sheet", choices = sheets, selected = if (length(sheets)) sheets[1] else NULL)
    } else {
      rv$excel_sheets <- character(0)
      updateSelectInput(session, "sheet", choices = character(0))
    }
  }, ignoreInit = TRUE)

  load_uploaded_file <- function() {
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    loaded <- tryCatch({
      if (ext == "csv") {
        read.csv(input$file$datapath, header = isTRUE(input$header),
                 stringsAsFactors = FALSE, check.names = TRUE, fileEncoding = "UTF-8")
      } else if (ext %in% c("xlsx", "xls")) {
        selected_sheet <- input$sheet
        if (is.null(selected_sheet) || !nzchar(selected_sheet)) selected_sheet <- 1
        readxl::read_excel(input$file$datapath, sheet = selected_sheet, col_names = isTRUE(input$header))
      } else {
        stop("Format non supporte. Choisissez un fichier CSV ou Excel.")
      }
    }, error = function(e) {
      showNotification(paste("Erreur de lecture :", e$message), type = "error", duration = 8)
      NULL
    })

    if (!is.null(loaded)) {
      loaded <- as.data.frame(loaded, check.names = TRUE)
      if (ncol(loaded) == 0) {
        showNotification("Le fichier ne contient aucune colonne.", type = "error")
      } else {
        names(loaded) <- make.unique(names(loaded))
        loaded <- convert_numeric_columns(loaded)
        rv$data <- loaded
        rv$source <- input$file$name
        showNotification("Fichier importe avec succes.", type = "message")
      }
    }
  }

  observeEvent(input$file, { load_uploaded_file() }, ignoreInit = TRUE)
  observeEvent(input$sheet, {
    if (!is.null(input$file) && tolower(tools::file_ext(input$file$name)) %in% c("xlsx", "xls")) {
      load_uploaded_file()
    }
  }, ignoreInit = TRUE)

  observeEvent(input$reset_demo, {
    rv$data <- make_demo_data()
    rv$source <- demo_source_label()
    showNotification("Les donnees de demonstration sont rechargees.")
  })

  data_current <- reactive({
    req(rv$data)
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
  ai_consultant_server("ai", data = data_current, source_name = reactive(rv$source), shared_api_key = shared_key_r)
  data_visualisation_server("visualisation", data = data_current, shared_api_key = shared_key_r)
  exportation_server("export_studio", data = data_current, source_name = reactive(rv$source), shared_api_key = shared_key_r)

  # ---------------- AUTOMATIC DATA QUALITY ----------------
  quality_report <- reactive({
    data_quality_report(data_current())
  })

  output$quality_score_card <- renderUI({
    q <- quality_report()
    score_color <- if (q$score >= 75) "#107c10" else if (q$score >= 60) "#c77700" else "#a4262c"
    div(
      class = "stat-card",
      style = paste0("border-top-color:", score_color, ";"),
      div(class = "stat-label", "Data Quality Score"),
      div(class = "stat-number", style = paste0("color:", score_color, ";"), paste0(q$score, " / 100")),
      div(class = "stat-meta", tags$strong(q$status))
    )
  })

  output$quality_issues <- renderDT({
    datatable(quality_report()$issues, options = list(dom = "t", paging = FALSE, searching = FALSE), rownames = FALSE)
  })

  output$quality_recommendations <- renderUI({
    tags$ul(lapply(quality_report()$recommendations, tags$li))
  })

  # ---------------- DASHBOARD (POWER BI KPI & VISUALS) ----------------
  output$card_rows <- renderUI({
    d <- data_current()
    div(
      class = "stat-card",
      div(class = "stat-label", "Observations (Lignes)"),
      div(class = "stat-number", format(nrow(d), big.mark = " ")),
      div(class = "stat-meta", sprintf("Doublons : %d", sum(duplicated(d))))
    )
  })

  output$card_cols <- renderUI({
    d <- data_current()
    div(
      class = "stat-card gold",
      div(class = "stat-label", "Variables (Colonnes)"),
      div(class = "stat-number", ncol(d)),
      div(class = "stat-meta", sprintf("%d num. | %d cat.", length(numeric_cols()), ncol(d) - length(numeric_cols())))
    )
  })

  output$card_numeric <- renderUI({
    d <- data_current()
    q <- quality_report()
    col <- if (q$score >= 75) "#0d9488" else if (q$score >= 60) "#d97706" else "#a4262c"
    div(
      class = "stat-card teal",
      style = paste0("border-top-color:", col, ";"),
      div(class = "stat-label", "Indice Data Quality"),
      div(class = "stat-number", style = paste0("color:", col, ";"), paste0(q$score, "%")),
      div(class = "stat-meta", q$status)
    )
  })

  output$card_missing <- renderUI({
    d <- data_current()
    miss <- sum(is.na(d))
    pct <- round(100 * miss / max(1, nrow(d) * ncol(d)), 2)
    div(
      class = "stat-card amber",
      div(class = "stat-label", "Valeurs manquantes"),
      div(class = "stat-number", format(miss, big.mark = " ")),
      div(class = "stat-meta", sprintf("Taux global : %.2f%%", pct))
    )
  })

  output$dashboard_preview <- renderDT({
    datatable(head(data_current(), 8), options = list(scrollX = TRUE, pageLength = 5, dom = "tip"), rownames = FALSE)
  })

  output$type_plot <- renderPlot({
    d <- data_current()
    types <- vapply(d, function(x) if (is.numeric(x)) "Numerique" else "Qualitative / autre", character(1))
    counts <- as.data.frame(table(types))
    ggplot(counts, aes(x = types, y = Freq, fill = types)) +
      geom_col(width = 0.48, show.legend = FALSE) +
      scale_fill_manual(values = c("#0078d4", "#111827")) +
      geom_text(aes(label = Freq), vjust = -0.35, size = 4.6, fontface = "bold", color = "#111827") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "Nombre de colonnes") +
      theme_minimal(base_size = 12.5) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "#323130", face = "bold")
      )
  })

  output$dashboard_quality_bar <- renderUI({
    q <- quality_report()
    col <- if (q$score >= 75) "#107c10" else if (q$score >= 60) "#d97706" else "#a4262c"
    div(
      div(style = "display:flex; justify-content:space-between; font-size:12px; font-weight:600; margin-bottom:4px;",
          tags$span("Sante du jeu de donnees"),
          tags$span(style = paste0("color:", col, ";"), paste0(q$score, " / 100"))),
      div(style = "background:#edebe9; height:8px; border-radius:4px; overflow:hidden;",
          div(style = sprintf("background:%s; width:%d%%; height:8px;", col, q$score)))
    )
  })

  output$data_source <- renderText({
    paste("Fichier utilise :", rv$source, "\nDimensions :", nrow(data_current()), "lignes x", ncol(data_current()), "colonnes")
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
      geom_point(color = "#0078d4", alpha = 0.72, size = 2.2) +
      geom_smooth(method = "lm", se = TRUE, color = "#d97706", fill = "#fde68a") +
      labs(x = input$reg_x, y = input$reg_y, title = paste("Regression lineaire :", input$reg_y, "~", input$reg_x)) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", color = "#111827"))
  })
}

# ------------------------- LANCEMENT -------------------------
shinyApp(ui = ui, server = server)
