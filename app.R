# ============================================================
# APPLICATION SHINY : EXPLORATION ET ANALYSE DE DONNEES
# Version generique : fonctionne avec des fichiers CSV et Excel
# Packages necessaires : shiny, readxl, DT, ggplot2
# Installation (une seule fois) :
# install.packages(c("shiny", "readxl", "DT", "ggplot2"))
# ============================================================

library(shiny)
library(readxl)
library(DT)
library(ggplot2)
library(httr2)
source("ai_consultant.R", encoding = "UTF-8")

# ------------------------- FONCTIONS UTILES -------------------------

# Convertit les colonnes de type texte en numerique lorsqu'elles
# contiennent presque uniquement des nombres.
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

# Donnees de demonstration utilisees avant le chargement d'un fichier.


# Evite les erreurs sur les colonnes vides ou sans valeurs numeriques.
safe_numeric <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.finite(x)]
}

# ------------------------- INTERFACE UTILISATEUR -------------------------

ui <- navbarPage(
  title = "DataLab | Analyse de donnees",
  id = "main_nav",
  collapsible = TRUE,
  
  header = tags$head(
    tags$style(HTML("
      body { background-color: #f4f7fb; color: #243247; }
      .navbar { background-color: #142b4a !important; border: 0; }
      .navbar-default .navbar-brand, .navbar-default .navbar-nav>li>a {
        color: white !important; font-weight: 600;
      }
      .navbar-default .navbar-nav>.active>a,
      .navbar-default .navbar-nav>.active>a:hover {
        background-color: #2463a6 !important; color: white !important;
      }
      .container-fluid { padding-left: 25px; padding-right: 25px; }
      .page-title { color: #17365d; font-weight: 700; margin: 22px 0; }
      .panel, .well, .stat-card {
        border: 0; border-radius: 12px;
        box-shadow: 0 3px 14px rgba(25, 50, 80, .08);
      }
      .panel-heading { border-radius: 12px 12px 0 0 !important;
        background: #eaf1f9 !important; color: #17365d !important;
        font-weight: 700;
      }
      .stat-card { background: white; padding: 20px; margin-bottom: 15px;
        border-left: 5px solid #2878bd; min-height: 105px; }
      .stat-label { color: #65758b; font-size: 13px; }
      .stat-number { color: #17365d; font-size: 27px; font-weight: 700; }
      .btn-primary { background: #2463a6; border-color: #2463a6; }
      .help-text { color: #65758b; font-size: 12px; }
      .dataTables_wrapper { background: white; padding: 12px; border-radius: 10px; }
    "))
  ),
  
  # ------------------------- 1. DASHBOARD -------------------------
  tabPanel(
    "Dashboard",
    fluidPage(
      h2("Tableau de bord", class = "page-title"),
      p("Vue generale du jeu de donnees charge dans l'application."),
      fluidRow(
        column(3, uiOutput("card_rows")),
        column(3, uiOutput("card_cols")),
        column(3, uiOutput("card_numeric")),
        column(3, uiOutput("card_missing"))
      ),
      fluidRow(
        column(7, wellPanel(
          h4("Apercu des donnees"),
          DTOutput("dashboard_preview")
        )),
        column(5, wellPanel(
          h4("Types des variables"),
          plotOutput("type_plot", height = "300px")
        ))
      ),
      wellPanel(
        h4("Source des donnees"),
        verbatimTextOutput("data_source")
      )
    )
  ),
  
  # ------------------------- 2. EXPLORATION -------------------------
  tabPanel(
    "Exploration",
    fluidPage(
      h2("Exploration des donnees", class = "page-title"),
      fluidRow(
        column(4,
               fileInput("file", "Importer un fichier CSV ou Excel",
                         accept = c(".csv", ".xlsx", ".xls")),
               selectInput("sheet", "Feuille Excel", choices = NULL),
               checkboxInput("header", "La premiere ligne contient les noms des colonnes", TRUE),
               actionButton("reset_demo", "Recharger les donnees de demonstration",
                            class = "btn-default"),
               helpText("Formats acceptes : CSV, XLSX et XLS.")
        ),
        column(8,
               h4("Apercu complet"),
               DTOutput("data_table")
        )
      ),
      hr(),
      h4("Structure et resume des variables"),
      verbatimTextOutput("structure_text"),
      DTOutput("summary_table")
    )
  ),
  
  # ------------------------- 3. ANALYSE STATISTIQUE -------------------------
  tabPanel(
    "Analyse statistique",
    fluidPage(
      h2("Analyse statistique descriptive", class = "page-title"),
      p("Choisissez une variable numerique pour calculer ses indicateurs."),
      fluidRow(
        column(4, uiOutput("numeric_select_ui")),
        column(8, DTOutput("descriptive_table"))
      ),
      hr(),
      h4("Frequences des variables qualitatives"),
      fluidRow(
        column(4, uiOutput("categorical_select_ui")),
        column(8, DTOutput("frequency_table"))
      )
    )
  ),
  
  # ------------------------- 4. VISUALISATION -------------------------
  tabPanel(
    "Visualisation",
    fluidPage(
      h2("Visualisation des donnees", class = "page-title"),
      fluidRow(
        column(3,
               selectInput("chart_type", "Type de graphique",
                           choices = c("Histogramme" = "hist",
                                       "Diagramme en barres" = "bar",
                                       "Nuage de points" = "scatter",
                                       "Boite a moustaches" = "box",
                                       "Courbe" = "line")),
               uiOutput("x_select_ui"),
               uiOutput("y_select_ui")
        ),
        column(9,
               wellPanel(plotOutput("main_plot", height = "480px"))
        )
      )
    )
  ),
  
  # ------------------------- 5. ANALYSE AVANCEE -------------------------
  tabPanel(
    "Analyse avancee",
    fluidPage(
      h2("Correlation et regression", class = "page-title"),
      h4("Matrice de correlation"),
      p("La correlation est calculee uniquement entre les variables numeriques."),
      DTOutput("correlation_table"),
      hr(),
      h4("Regression lineaire simple"),
      fluidRow(
        column(3, uiOutput("reg_x_ui")),
        column(3, uiOutput("reg_y_ui")),
        column(6, wellPanel(
          h5("Resultat du modele"),
          verbatimTextOutput("regression_text")
        ))
      ),
      plotOutput("regression_plot", height = "380px")
    )
  ),
  
  # ------------------------- 6. CONSULTANT IA -------------------------
  tabPanel(
    "Consultant IA",
    ai_consultant_ui("ai")
  ),
  
  
  # ------------------------- 7. EXPORTATION -------------------------
  tabPanel(
    "Exportation",
    fluidPage(
      h2("Exporter les resultats", class = "page-title"),
      p("Telechargez les donnees actuellement utilisees dans l'application."),
      downloadButton("download_csv", "Telecharger les donnees (CSV)",
                     class = "btn-primary"),
      br(), br(),
      p("Vous pouvez egalement exporter le graphique actuellement affiche."),
      downloadButton("download_plot", "Telecharger le graphique (PNG)",
                     class = "btn-primary")
    )
  )
)

# ------------------------- SERVEUR -------------------------

server <- function(input, output, session) {
  
  # Les donnees de demonstration sont disponibles au demarrage.
  rv <- reactiveValues(
    source = "Donnees de demonstration",
    excel_sheets = character(0)
  )
  
  # Met a jour la liste des feuilles lorsqu'un fichier Excel est importe.
  observeEvent(input$file, {
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    
    if (ext %in% c("xlsx", "xls")) {
      sheets <- tryCatch(excel_sheets(input$file$datapath),
                         error = function(e) character(0))
      rv$excel_sheets <- sheets
      updateSelectInput(session, "sheet",
                        choices = sheets,
                        selected = if (length(sheets)) sheets[1] else NULL)
    } else {
      rv$excel_sheets <- character(0)
      updateSelectInput(session, "sheet", choices = character(0))
    }
  }, ignoreInit = TRUE)
  
  # Lecture du fichier CSV ou Excel.
  observeEvent(input$file, {
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    
    loaded <- tryCatch({
      if (ext == "csv") {
        read.csv(input$file$datapath,
                 header = isTRUE(input$header),
                 stringsAsFactors = FALSE,
                 check.names = TRUE,
                 fileEncoding = "UTF-8")
      } else if (ext %in% c("xlsx", "xls")) {
        selected_sheet <- input$sheet
        if (is.null(selected_sheet) || !nzchar(selected_sheet)) {
          selected_sheet <- 1
        }
        read_excel(input$file$datapath, sheet = selected_sheet,
                   col_names = isTRUE(input$header))
      } else {
        stop("Format non supporte. Choisissez un fichier CSV ou Excel.")
      }
    }, error = function(e) {
      showNotification(paste("Erreur de lecture :", e$message),
                       type = "error", duration = 8)
      NULL
    })
    
    if (!is.null(loaded)) {
      loaded <- as.data.frame(loaded, check.names = TRUE)
      if (ncol(loaded) == 0) {
        showNotification("Le fichier ne contient aucune colonne.",
                         type = "error")
      } else {
        names(loaded) <- make.unique(names(loaded))
        loaded <- convert_numeric_columns(loaded)
        rv$data <- loaded
        rv$source <- input$file$name
        showNotification("Fichier importe avec succes.",
                         type = "message")
      }
    }
  }, ignoreInit = TRUE)
  
  # Retour aux donnees de demonstration.
  observeEvent(input$reset_demo, {
    rv$data <- make_demo_data()
    rv$source <- "Donnees de demonstration"
    showNotification("Les donnees de demonstration sont rechargees.")
  })
  
  # Reactive : donnees courantes.
  data_current <- reactive({
    req(rv$data)
    as.data.frame(rv$data)
  })
  
  # Colonnes numeriques et qualitatives, recalculees a chaque import.
  numeric_cols <- reactive({
    d <- data_current()
    names(d)[vapply(d, is.numeric, logical(1))]
  })
  
  categorical_cols <- reactive({
    d <- data_current()
    names(d)[vapply(d, function(x) {
      is.character(x) || is.factor(x) || is.logical(x)
    }, logical(1))]
  })
  
  # Module Consultant IA (utilise les donnees courantes de l'application)
  ai_consultant_server("ai", data = data_current, source_name = reactive(rv$source))
  
  # ---------------- DASHBOARD ----------------
  
  output$card_rows <- renderUI({
    d <- data_current()
    div(class = "stat-card",
        div(class = "stat-label", "Nombre de lignes"),
        div(class = "stat-number", format(nrow(d), big.mark = " ")))
  })
  
  output$card_cols <- renderUI({
    d <- data_current()
    div(class = "stat-card",
        div(class = "stat-label", "Nombre de colonnes"),
        div(class = "stat-number", ncol(d)))
  })
  
  output$card_numeric <- renderUI({
    div(class = "stat-card",
        div(class = "stat-label", "Variables numeriques"),
        div(class = "stat-number", length(numeric_cols())))
  })
  
  output$card_missing <- renderUI({
    d <- data_current()
    missing <- sum(is.na(d))
    div(class = "stat-card",
        div(class = "stat-label", "Valeurs manquantes"),
        div(class = "stat-number", format(missing, big.mark = " ")))
  })
  
  output$dashboard_preview <- renderDT({
    datatable(head(data_current(), 8), options = list(
      scrollX = TRUE, pageLength = 5, dom = "tip"
    ), rownames = FALSE)
  })
  
  output$type_plot <- renderPlot({
    d <- data_current()
    types <- vapply(d, function(x) {
      if (is.numeric(x)) "Numerique" else "Qualitative / autre"
    }, character(1))
    counts <- as.data.frame(table(types))
    ggplot(counts, aes(x = types, y = Freq, fill = types)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      geom_text(aes(label = Freq), vjust = -0.4, size = 5) +
      labs(x = NULL, y = "Nombre de colonnes") +
      theme_minimal(base_size = 13)
  })
  
  output$data_source <- renderText({
    paste("Fichier utilise :", rv$source,
          "\nDimensions :", nrow(data_current()), "lignes x",
          ncol(data_current()), "colonnes")
  })
  
  # ---------------- EXPLORATION ----------------
  
  output$data_table <- renderDT({
    datatable(data_current(), filter = "top",
              options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE)
  })
  
  output$structure_text <- renderPrint({
    str(data_current())
  })
  
  output$summary_table <- renderDT({
    d <- data_current()
    info <- data.frame(
      Variable = names(d),
      Type = vapply(d, function(x) paste(class(x), collapse = "/"),
                    character(1)),
      Valeurs_manquantes = vapply(d, function(x) sum(is.na(x)), integer(1)),
      Valeurs_distinctes = vapply(d, function(x) length(unique(x[!is.na(x)])),
                                  integer(1)),
      row.names = NULL
    )
    datatable(info, options = list(dom = "tip", pageLength = 10),
              rownames = FALSE)
  })
  
  # ---------------- ANALYSE STATISTIQUE ----------------
  
  output$numeric_select_ui <- renderUI({
    cols <- numeric_cols()
    if (!length(cols)) {
      return(helpText("Aucune variable numerique disponible dans ce fichier."))
    }
    selectInput("stat_var", "Variable numerique", choices = cols,
                selected = cols[1])
  })
  
  output$descriptive_table <- renderDT({
    req(input$stat_var)
    d <- data_current()
    req(input$stat_var %in% names(d))
    x <- safe_numeric(d[[input$stat_var]])
    validate(need(length(x) > 0, "Cette variable ne contient aucune valeur numerique exploitable."))
    
    result <- data.frame(
      Indicateur = c("Nombre de valeurs", "Moyenne", "Mediane",
                     "Ecart-type", "Minimum", "Maximum",
                     "Premier quartile", "Troisieme quartile"),
      Valeur = c(length(x), mean(x), median(x), sd(x),
                 min(x), max(x), unname(quantile(x, 0.25)),
                 unname(quantile(x, 0.75)))
    )
    datatable(result, options = list(dom = "t"), rownames = FALSE)
  })
  
  output$categorical_select_ui <- renderUI({
    cols <- categorical_cols()
    if (!length(cols)) {
      return(helpText("Aucune variable qualitative disponible."))
    }
    selectInput("cat_var", "Variable qualitative", choices = cols,
                selected = cols[1])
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
  
  # ---------------- VISUALISATION ----------------
  
  output$x_select_ui <- renderUI({
    d <- data_current()
    selectInput("x_var", "Variable X", choices = names(d),
                selected = names(d)[1])
  })
  
  output$y_select_ui <- renderUI({
    d <- data_current()
    nums <- numeric_cols()
    choices <- c("Aucune" = "", nums)
    selectInput("y_var", "Variable Y (si necessaire)", choices = choices,
                selected = if (length(nums)) nums[1] else "")
  })
  
  output$main_plot <- renderPlot({
    d <- data_current()
    req(input$x_var)
    validate(need(input$x_var %in% names(d), "Selectionnez une variable X."))
    
    x <- input$x_var
    y <- input$y_var
    type <- input$chart_type
    
    if (type == "hist") {
      validate(need(is.numeric(d[[x]]),
                    "Pour un histogramme, choisissez une variable numerique en X."))
      ggplot(d, aes(x = .data[[x]])) +
        geom_histogram(bins = 30, fill = "#2878bd", color = "white") +
        labs(x = x, y = "Effectif", title = paste("Distribution de", x)) +
        theme_minimal(base_size = 13)
      
    } else if (type == "bar") {
      counts <- as.data.frame(table(d[[x]], useNA = "ifany"))
      names(counts) <- c("Modalite", "Effectif")
      ggplot(counts, aes(x = reorder(Modalite, -Effectif), y = Effectif)) +
        geom_col(fill = "#2878bd") +
        labs(x = x, y = "Effectif", title = paste("Effectifs de", x)) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1))
      
    } else if (type == "scatter") {
      validate(need(nzchar(y) && y %in% names(d),
                    "Choisissez une variable numerique en Y."))
      validate(need(is.numeric(d[[x]]) && is.numeric(d[[y]]),
                    "Le nuage de points necessite deux variables numeriques."))
      ggplot(d, aes(x = .data[[x]], y = .data[[y]])) +
        geom_point(color = "#2878bd", alpha = 0.7, na.rm = TRUE) +
        labs(x = x, y = y, title = paste(y, "en fonction de", x)) +
        theme_minimal(base_size = 13)
      
    } else if (type == "box") {
      validate(need(nzchar(y) && y %in% names(d),
                    "Choisissez une variable numerique en Y."))
      validate(need(is.numeric(d[[y]]),
                    "La variable Y doit etre numerique pour une boite a moustaches."))
      plot_data <- data.frame(
        categorie = as.factor(d[[x]]),
        valeur = d[[y]]
      )
      ggplot(plot_data, aes(x = categorie, y = valeur)) +
        geom_boxplot(fill = "#7fb3d5", na.rm = TRUE) +
        labs(x = x, y = y, title = paste("Distribution de", y, "par", x)) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1))
      
    } else {
      validate(need(nzchar(y) && y %in% names(d),
                    "Choisissez une variable numerique en Y."))
      validate(need(is.numeric(d[[x]]) && is.numeric(d[[y]]),
                    "La courbe necessite deux variables numeriques."))
      plot_data <- d[order(d[[x]]), , drop = FALSE]
      ggplot(plot_data, aes(x = .data[[x]], y = .data[[y]])) +
        geom_line(color = "#2878bd", linewidth = 1, na.rm = TRUE) +
        geom_point(color = "#17365d", na.rm = TRUE) +
        labs(x = x, y = y, title = paste("Evolution de", y, "selon", x)) +
        theme_minimal(base_size = 13)
    }
  })
  
  # ---------------- ANALYSE AVANCEE ----------------
  
  output$correlation_table <- renderDT({
    cols <- numeric_cols()
    validate(need(length(cols) >= 2,
                  "Il faut au moins deux variables numeriques pour calculer la correlation."))
    d <- data_current()[, cols, drop = FALSE]
    d <- d[, vapply(d, function(x) sum(!is.na(x)) > 1 &&
                      length(unique(x[!is.na(x)])) > 1, logical(1)),
           drop = FALSE]
    validate(need(ncol(d) >= 2,
                  "Il faut au moins deux variables numeriques non constantes."))
    cor_matrix <- suppressWarnings(cor(d, use = "pairwise.complete.obs"))
    datatable(round(cor_matrix, 3),
              options = list(scrollX = TRUE, dom = "t"),
              rownames = TRUE)
  })
  
  output$reg_x_ui <- renderUI({
    cols <- numeric_cols()
    if (length(cols) < 2) return(helpText("Deux variables numeriques sont necessaires."))
    selectInput("reg_x", "Variable explicative (X)", choices = cols,
                selected = cols[1])
  })
  
  output$reg_y_ui <- renderUI({
    cols <- numeric_cols()
    if (length(cols) < 2) return(helpText("Deux variables numeriques sont necessaires."))
    selectInput("reg_y", "Variable a expliquer (Y)", choices = cols,
                selected = cols[2])
  })
  
  regression_model <- reactive({
    d <- data_current()
    req(input$reg_x, input$reg_y)
    validate(need(input$reg_x != input$reg_y,
                  "Choisissez deux variables differentes."))
    validate(need(input$reg_x %in% names(d) && input$reg_y %in% names(d),
                  "Les variables selectionnees ne sont plus disponibles."))
    validate(need(is.numeric(d[[input$reg_x]]) &&
                    is.numeric(d[[input$reg_y]]),
                  "La regression necessite deux variables numeriques."))
    
    model_data <- data.frame(
      x = d[[input$reg_x]],
      y = d[[input$reg_y]]
    )
    model_data <- model_data[complete.cases(model_data), , drop = FALSE]
    validate(need(nrow(model_data) >= 3,
                  "Il faut au moins trois lignes completes pour la regression."))
    validate(need(length(unique(model_data$x)) > 1,
                  "La variable X doit contenir plusieurs valeurs differentes."))
    lm(y ~ x, data = model_data)
  })
  
  output$regression_text <- renderPrint({
    model <- regression_model()
    print(summary(model))
  })
  
  output$regression_plot <- renderPlot({
    model <- regression_model()
    model_data <- model$model
    names(model_data) <- c("y", "x")
    ggplot(model_data, aes(x = x, y = y)) +
      geom_point(color = "#2878bd", alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "#d35400") +
      labs(x = input$reg_x, y = input$reg_y,
           title = "Regression lineaire") +
      theme_minimal(base_size = 13)
  })
  
  # ---------------- EXPORTATION ----------------
  
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("donnees_exportees_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(data_current(), file, row.names = FALSE,
                fileEncoding = "UTF-8")
    }
  )
  
  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("graphique_", Sys.Date(), ".png")
    },
    content = function(file) {
      d <- data_current()
      validate(need(nrow(d) > 0, "Aucune donnee a afficher."))
      p <- ggplot(d, aes(x = .data[[names(d)[1]]])) +
        geom_bar(fill = "#2878bd", na.rm = TRUE) +
        labs(x = names(d)[1], y = "Effectif",
             title = paste("Distribution de", names(d)[1])) +
        theme_minimal(base_size = 13)
      ggsave(file, plot = p, width = 9, height = 5, dpi = 300)
    }
  )
}

# ------------------------- LANCEMENT -------------------------
shinyApp(ui = ui, server = server)
