
# ============================================================
# PROJET : Application Shiny interactive d'exploration
#          et d'analyse statistique de données avec R
# GROUPE : P
# ============================================================


# ------------------------------------------------------------
# PARTIE 1 : INSTALLATION ET CHARGEMENT DES PACKAGES
# Ces packages permettent de créer l'application, lire les
# fichiers, afficher les tableaux et créer les graphiques.
# ------------------------------------------------------------

packages <- c("shiny", "readxl", "DT", "ggplot2")

# Installer uniquement les packages qui ne sont pas disponibles
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

# Charger les packages nécessaires
library(shiny)
library(readxl)
library(DT)
library(ggplot2)


# ------------------------------------------------------------
# PARTIE 2 : FONCTION POUR CALCULER LE MODE
# Le mode représente la valeur qui apparaît le plus souvent.
# ------------------------------------------------------------

mode_value <- function(x) {
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA)
  }
  
  frequencies <- table(x)
  modes <- names(frequencies)[frequencies == max(frequencies)]
  
  paste(modes, collapse = ", ")
}


# ------------------------------------------------------------
# PARTIE 3 : INTERFACE UTILISATEUR (UI)
# Cette partie définit l'apparence et l'organisation
# des différentes pages de l'application.
# ------------------------------------------------------------

ui <- fluidPage(
  
  # ----------------------------------------------------------
  # PARTIE 3.1 : STYLE CSS
  # Le CSS personnalise les couleurs, les boutons, les cartes,
  # les titres et les tableaux pour obtenir un design moderne.
  # ----------------------------------------------------------
  
  tags$head(
    tags$style(HTML("

      body {
        background-color: #f4f7fb;
        font-family: 'Segoe UI', Arial, sans-serif;
        color: #263445;
      }

      .main-header {
        background: linear-gradient(120deg, #142d4e, #2463a6);
        color: white;
        padding: 28px 30px;
        margin: -15px -15px 25px -15px;
        border-radius: 0 0 18px 18px;
        box-shadow: 0 4px 14px rgba(0,0,0,0.12);
      }

      .main-header h1 {
        font-size: 27px;
        font-weight: 700;
        margin-top: 0;
      }

      .main-header p {
        font-size: 14px;
        opacity: 0.9;
        margin-bottom: 0;
      }

      .sidebar {
        background: white;
        border-radius: 12px;
        padding: 18px;
        box-shadow: 0 3px 12px rgba(0,0,0,0.05);
      }

      .nav-tabs {
        border-bottom: 2px solid #dce5ef;
        margin-bottom: 20px;
      }

      .nav-tabs > li > a {
        color: #38516b;
        font-weight: 600;
        border-radius: 8px 8px 0 0;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #2463a6;
        border-top: 3px solid #2463a6;
        background: white;
        font-weight: 700;
      }

      .stat-card {
        background: white;
        border-radius: 12px;
        padding: 20px;
        margin-bottom: 18px;
        min-height: 115px;
        border-left: 4px solid #2878c8;
        box-shadow: 0 3px 12px rgba(0,0,0,0.06);
      }

      .stat-card h4 {
        color: #64758a;
        font-size: 13px;
        margin-top: 0;
        text-transform: uppercase;
        font-weight: 600;
      }

      .stat-card h2 {
        color: #173b63;
        font-size: 29px;
        font-weight: 700;
        margin-bottom: 0;
      }

      .section-card {
        background: white;
        padding: 22px;
        margin-bottom: 20px;
        border-radius: 12px;
        box-shadow: 0 3px 12px rgba(0,0,0,0.05);
      }

      .section-title {
        color: #173b63;
        font-weight: 700;
        font-size: 20px;
        margin-top: 0;
        margin-bottom: 18px;
      }

      .btn {
        border-radius: 7px;
        font-weight: 600;
      }

      .btn-primary {
        background-color: #2463a6;
        border-color: #2463a6;
      }

      .btn-primary:hover {
        background-color: #174b82;
        border-color: #174b82;
      }

      .form-control {
        border-radius: 7px;
        border-color: #d5dfeb;
      }

      .dataTables_wrapper {
        background: white;
        padding: 10px;
        border-radius: 8px;
      }

      .footer {
        text-align: center;
        color: #718096;
        padding: 20px;
        margin-top: 25px;
        font-size: 12px;
      }

      .help-text {
        color: #718096;
        font-size: 13px;
      }

    "))
  ),
  
  
  # ----------------------------------------------------------
  # PARTIE 3.2 : EN-TÊTE DE L'APPLICATION
  # Présente le titre et l'objectif du projet.
  # ----------------------------------------------------------
  
  div(
    class = "main-header",
    h1("Application d'analyse statistique"),
    p("Exploration, visualisation et analyse avancée des données avec R"),
    p("Groupe P | Projet Shiny")
  ),
  
  
  # ----------------------------------------------------------
  # PARTIE 3.3 : STRUCTURE PRINCIPALE
  # La page est divisée en une barre latérale et une zone
  # principale contenant les différents onglets.
  # ----------------------------------------------------------
  
  sidebarLayout(
    
    # --------------------------------------------------------
    # BARRE LATÉRALE : IMPORTATION DES DONNÉES
    # L'utilisateur peut importer un fichier CSV ou Excel.
    # --------------------------------------------------------
    
    sidebarPanel(
      width = 3,
      class = "sidebar",
      
      h4("Gestion des données"),
      
      p(
        class = "help-text",
        "Importez un fichier pour commencer l'analyse."
      ),
      
      fileInput(
        "file",
        "Choisir un fichier",
        accept = c(".csv", ".xlsx", ".xls")
      ),
      
      hr(),
      
      h4("Informations"),
      
      p("Formats acceptés :"),
      tags$ul(
        tags$li("CSV"),
        tags$li("Excel (.xlsx)"),
        tags$li("Excel (.xls)")
      ),
      
      p(
        class = "help-text",
        "Après l'importation, les résultats apparaissent dans les onglets."
      )
    ),
    
    
    # --------------------------------------------------------
    # ZONE PRINCIPALE : LES DIFFÉRENTS ONGLETS
    # Chaque onglet correspond à une fonctionnalité du projet.
    # --------------------------------------------------------
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        
        # ====================================================
        # ONGLET 1 : DASHBOARD
        # Affiche un résumé général du jeu de données.
        # ====================================================
        
        tabPanel(
          "Dashboard",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Tableau de bord"),
            p(
              class = "help-text",
              "Vue générale des données importées."
            )
          ),
          
          fluidRow(
            column(
              4,
              div(
                class = "stat-card",
                h4("Nombre de lignes"),
                h2(textOutput("n_rows", inline = TRUE))
              )
            ),
            
            column(
              4,
              div(
                class = "stat-card",
                h4("Nombre de colonnes"),
                h2(textOutput("n_cols", inline = TRUE))
              )
            ),
            
            column(
              4,
              div(
                class = "stat-card",
                h4("Valeurs manquantes"),
                h2(textOutput("missing_values", inline = TRUE))
              )
            )
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "stat-card",
                h4("Variables numériques"),
                h2(textOutput("numeric_count", inline = TRUE))
              )
            ),
            
            column(
              6,
              div(
                class = "stat-card",
                h4("Variables qualitatives"),
                h2(textOutput("categorical_count", inline = TRUE))
              )
            )
          ),
          
          div(
            class = "section-card",
            h4(class = "section-title", "Bienvenue"),
            
            p(
              "Cette application permet d'importer, explorer et analyser un jeu de données."
            ),
            
            tags$ul(
              tags$li("Explorer la structure des données."),
              tags$li("Calculer les statistiques descriptives."),
              tags$li("Créer des visualisations."),
              tags$li("Effectuer une corrélation et une régression."),
              tags$li("Exporter les résultats.")
            )
          )
        ),
        
        
        # ====================================================
        # ONGLET 2 : EXPLORATION DES DONNÉES
        # Affiche les premières lignes et les types de variables.
        # ====================================================
        
        tabPanel(
          "Exploration",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Exploration des données"),
            p(
              class = "help-text",
              "Consultez le contenu et la structure de votre fichier."
            ),
            
            h4("Aperçu des données"),
            DTOutput("data_table"),
            
            hr(),
            
            h4("Types des variables"),
            tableOutput("variable_types")
          )
        ),
        
        
        # ====================================================
        # ONGLET 3 : STATISTIQUES DESCRIPTIVES
        # Calcule les principaux indicateurs statistiques.
        # ====================================================
        
        tabPanel(
          "Analyse statistique",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Statistiques descriptives"),
            
            p(
              class = "help-text",
              "Sélectionnez une variable numérique pour calculer ses indicateurs."
            ),
            
            uiOutput("stats_controls"),
            
            hr(),
            
            tableOutput("statistics_table")
          )
        ),
        
        
        # ====================================================
        # ONGLET 4 : VISUALISATION
        # Permet de créer plusieurs types de graphiques.
        # ====================================================
        
        tabPanel(
          "Visualisation",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Visualisation des données"),
            
            uiOutput("plot_controls"),
            
            hr(),
            
            plotOutput("data_plot", height = "430px")
          )
        ),
        
        
        # ====================================================
        # ONGLET 5 : ANALYSE AVANCÉE
        # Calcule la corrélation et la régression linéaire.
        # ====================================================
        
        tabPanel(
          "Analyse avancée",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Corrélation et régression"),
            
            p(
              class = "help-text",
              "Choisissez deux variables numériques pour effectuer l'analyse."
            ),
            
            uiOutput("advanced_controls"),
            
            hr(),
            
            h4("Résultat de la corrélation"),
            tableOutput("correlation_table"),
            
            hr(),
            
            h4("Résultat de la régression linéaire"),
            tableOutput("regression_table"),
            
            hr(),
            
            h4("Graphique de régression"),
            plotOutput("regression_plot", height = "400px")
          )
        ),
        
        
        # ====================================================
        # ONGLET 6 : EXPORTATION
        # Permet de télécharger les données et les résultats.
        # ====================================================
        
        tabPanel(
          "Exportation",
          
          br(),
          
          div(
            class = "section-card",
            h3(class = "section-title", "Exporter les résultats"),
            
            p(
              class = "help-text",
              "Téléchargez les données et les résultats de votre analyse."
            ),
            
            downloadButton(
              "download_data",
              "Télécharger les données CSV"
            ),
            
            br(),
            br(),
            
            downloadButton(
              "download_stats",
              "Télécharger les statistiques CSV"
            ),
            
            br(),
            br(),
            
            downloadButton(
              "download_analysis",
              "Télécharger les résultats de l'analyse CSV"
            ),
            
            br(),
            br(),
            
            downloadButton(
              "download_plot",
              "Télécharger le graphique PNG"
            )
          )
        )
        
      )
    )
  ),
  
  # ----------------------------------------------------------
  # PARTIE 3.4 : PIED DE PAGE
  # Affiche le nom du projet.
  # ----------------------------------------------------------
  
  div(
    class = "footer",
    "Application Shiny | Projet d'analyse statistique avec R | Groupe P"
  )
)



# ------------------------------------------------------------
# PARTIE 4 : SERVEUR (SERVER)
# Cette partie contient les calculs et les traitements
# effectués lorsque l'utilisateur interagit avec l'application.
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  
  # ----------------------------------------------------------
  # PARTIE 4.1 : IMPORTATION DES DONNÉES
  # Cette fonction réactive lit le fichier importé par l'utilisateur.
  # ----------------------------------------------------------
  
  dataset <- reactive({
    
    req(input$file)
    
    extension <- tools::file_ext(input$file$name)
    
    if (tolower(extension) == "csv") {
      
      data <- read.csv(
        input$file$datapath,
        stringsAsFactors = FALSE,
        check.names = TRUE
      )
      
    } else if (tolower(extension) %in% c("xlsx", "xls")) {
      
      data <- read_excel(input$file$datapath)
      data <- as.data.frame(data)
      
    } else {
      
      validate(
        need(FALSE, "Format de fichier non accepté.")
      )
      
    }
    
    validate(
      need(nrow(data) > 0, "Le fichier ne contient aucune ligne."),
      need(ncol(data) > 0, "Le fichier ne contient aucune colonne.")
    )
    
    data
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.2 : IDENTIFICATION DES VARIABLES NUMÉRIQUES
  # Cette fonction récupère les colonnes numériques du fichier.
  # ----------------------------------------------------------
  
  numeric_vars <- reactive({
    
    data <- dataset()
    
    names(data)[sapply(data, is.numeric)]
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.3 : INDICATEURS DU DASHBOARD
  # Ces sorties affichent le nombre de lignes, colonnes,
  # valeurs manquantes et variables.
  # ----------------------------------------------------------
  
  output$n_rows <- renderText({
    nrow(dataset())
  })
  
  output$n_cols <- renderText({
    ncol(dataset())
  })
  
  output$missing_values <- renderText({
    sum(is.na(dataset()))
  })
  
  output$numeric_count <- renderText({
    length(numeric_vars())
  })
  
  output$categorical_count <- renderText({
    
    data <- dataset()
    
    sum(!sapply(data, is.numeric))
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.4 : EXPLORATION DES DONNÉES
  # Affiche un tableau interactif et les types des variables.
  # ----------------------------------------------------------
  
  output$data_table <- renderDT({
    
    datatable(
      dataset(),
      options = list(
        pageLength = 8,
        scrollX = TRUE
      ),
      filter = "top",
      rownames = FALSE
    )
    
  })
  
  
  output$variable_types <- renderTable({
    
    data <- dataset()
    
    data.frame(
      Variable = names(data),
      Type = sapply(data, function(x) {
        paste(class(x), collapse = ", ")
      })
    )
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.5 : STATISTIQUES DESCRIPTIVES
  # Permet de choisir une variable et de calculer :
  # moyenne, médiane, mode, minimum, maximum, variance,
  # écart-type et quartiles.
  # ----------------------------------------------------------
  
  output$stats_controls <- renderUI({
    
    vars <- numeric_vars()
    
    if (length(vars) == 0) {
      return(
        p("Aucune variable numérique disponible.")
      )
    }
    
    selectInput(
      "stats_variable",
      "Choisir une variable numérique :",
      choices = vars
    )
    
  })
  
  
  statistics_data <- reactive({
    
    req(input$stats_variable)
    
    data <- dataset()
    x <- data[[input$stats_variable]]
    
    x <- x[!is.na(x)]
    
    validate(
      need(length(x) > 0, "Cette variable ne contient aucune valeur valide.")
    )
    
    data.frame(
      Indicateur = c(
        "Nombre de valeurs",
        "Moyenne",
        "Médiane",
        "Mode",
        "Minimum",
        "Maximum",
        "Variance",
        "Écart-type",
        "Premier quartile (Q1)",
        "Troisième quartile (Q3)"
      ),
      
      Valeur = c(
        length(x),
        mean(x),
        median(x),
        mode_value(x),
        min(x),
        max(x),
        if (length(x) > 1) var(x) else NA,
        if (length(x) > 1) sd(x) else NA,
        quantile(x, 0.25),
        quantile(x, 0.75)
      ),
      
      check.names = FALSE
    )
    
  })
  
  
  output$statistics_table <- renderTable({
    
    statistics_data()
    
  }, striped = TRUE, bordered = TRUE)
  
  
  # ----------------------------------------------------------
  # PARTIE 4.6 : CONTRÔLES DES GRAPHIQUES
  # L'utilisateur choisit le type de graphique et les variables.
  # ----------------------------------------------------------
  
  output$plot_controls <- renderUI({
    
    data <- dataset()
    
    vars <- names(data)
    
    tagList(
      
      selectInput(
        "plot_type",
        "Type de graphique :",
        
        choices = c(
          "Histogramme" = "histogram",
          "Boxplot" = "boxplot",
          "Diagramme en barres" = "bar",
          "Nuage de points" = "scatter"
        )
      ),
      
      selectInput(
        "plot_x",
        "Variable X :",
        choices = vars
      ),
      
      selectInput(
        "plot_y",
        "Variable Y (pour le nuage de points) :",
        choices = c("Aucune" = "", vars)
      )
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.7 : CRÉATION DES GRAPHIQUES
  # Utilise ggplot2 pour produire les visualisations.
  # ----------------------------------------------------------
  
  output$data_plot <- renderPlot({
    
    data <- dataset()
    
    req(input$plot_type, input$plot_x)
    
    x <- input$plot_x
    
    validate(
      need(x %in% names(data), "Variable X invalide.")
    )
    
    if (input$plot_type == "histogram") {
      
      validate(
        need(is.numeric(data[[x]]),
             "L'histogramme nécessite une variable numérique.")
      )
      
      ggplot(data, aes(x = .data[[x]])) +
        geom_histogram(
          fill = "#2878c8",
          color = "white",
          bins = 30
        ) +
        labs(
          title = paste("Histogramme de", x),
          x = x,
          y = "Fréquence"
        ) +
        theme_minimal(base_size = 14)
      
    } else if (input$plot_type == "boxplot") {
      
      validate(
        need(is.numeric(data[[x]]),
             "Le boxplot nécessite une variable numérique.")
      )
      
      ggplot(data, aes(y = .data[[x]])) +
        geom_boxplot(
          fill = "#4a90c2",
          color = "#173b63"
        ) +
        labs(
          title = paste("Boxplot de", x),
          y = x
        ) +
        theme_minimal(base_size = 14)
      
    } else if (input$plot_type == "bar") {
      
      ggplot(data, aes(x = .data[[x]])) +
        geom_bar(
          fill = "#2878c8",
          color = "white"
        ) +
        labs(
          title = paste("Diagramme en barres de", x),
          x = x,
          y = "Effectif"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          axis.text.x = element_text(
            angle = 35,
            hjust = 1
          )
        )
      
    } else if (input$plot_type == "scatter") {
      
      req(input$plot_y)
      
      y <- input$plot_y
      
      validate(
        need(y %in% names(data), "Variable Y invalide."),
        need(is.numeric(data[[x]]) && is.numeric(data[[y]]),
             "Le nuage de points nécessite deux variables numériques.")
      )
      
      ggplot(data, aes(x = .data[[x]], y = .data[[y]])) +
        geom_point(
          color = "#2878c8",
          size = 2.5,
          alpha = 0.7
        ) +
        labs(
          title = paste("Nuage de points :", x, "et", y),
          x = x,
          y = y
        ) +
        theme_minimal(base_size = 14)
      
    }
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.8 : CONTRÔLES DE L'ANALYSE AVANCÉE
  # L'utilisateur choisit deux variables numériques :
  # X (explicative) et Y (à expliquer).
  # ----------------------------------------------------------
  
  output$advanced_controls <- renderUI({
    
    vars <- numeric_vars()
    
    if (length(vars) < 2) {
      
      return(
        p("Il faut au moins deux variables numériques.")
      )
      
    }
    
    tagList(
      
      selectInput(
        "advanced_x",
        "Variable explicative (X) :",
        choices = vars
      ),
      
      selectInput(
        "advanced_y",
        "Variable expliquée (Y) :",
        choices = vars,
        selected = vars[2]
      )
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.9 : PRÉPARATION DES DONNÉES AVANCÉES
  # Supprime les lignes contenant des valeurs manquantes
  # dans les variables X et Y sélectionnées.
  # ----------------------------------------------------------
  
  advanced_data <- reactive({
    
    req(input$advanced_x, input$advanced_y)
    
    validate(
      need(
        input$advanced_x != input$advanced_y,
        "Choisissez deux variables différentes."
      )
    )
    
    data <- dataset()
    
    df <- data.frame(
      X = data[[input$advanced_x]],
      Y = data[[input$advanced_y]]
    )
    
    df <- df[complete.cases(df), ]
    
    validate(
      need(nrow(df) >= 3,
           "Il faut au moins trois observations complètes."),
      need(sd(df$X) > 0 && sd(df$Y) > 0,
           "Les variables doivent contenir des valeurs différentes.")
    )
    
    df
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.10 : CORRÉLATION DE PEARSON
  # Mesure la force et le sens de la relation linéaire
  # entre les deux variables sélectionnées.
  # ----------------------------------------------------------
  
  output$correlation_table <- renderTable({
    
    df <- advanced_data()
    
    result <- cor.test(
      df$X,
      df$Y,
      method = "pearson"
    )
    
    data.frame(
      Indicateur = c(
        "Coefficient de corrélation",
        "P-value",
        "Nombre d'observations"
      ),
      
      Résultat = c(
        round(unname(result$estimate), 4),
        signif(result$p.value, 4),
        nrow(df)
      )
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  
  # ----------------------------------------------------------
  # PARTIE 4.11 : RÉGRESSION LINÉAIRE
  # Le modèle lm(Y ~ X) étudie la relation entre X et Y.
  # ----------------------------------------------------------
  
  regression_model <- reactive({
    
    df <- advanced_data()
    
    lm(Y ~ X, data = df)
    
  })
  
  
  output$regression_table <- renderTable({
    
    model <- regression_model()
    
    summary_model <- summary(model)
    
    coefficients <- summary_model$coefficients
    
    data.frame(
      Indicateur = c(
        "Constante",
        "Coefficient de X",
        "R-squared",
        "P-value du modèle"
      ),
      
      Résultat = c(
        round(coefficients[1, 1], 4),
        round(coefficients[2, 1], 4),
        round(summary_model$r.squared, 4),
        signif(
          pf(
            summary_model$fstatistic[1],
            summary_model$fstatistic[2],
            summary_model$fstatistic[3],
            lower.tail = FALSE
          ),
          4
        )
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  
  # ----------------------------------------------------------
  # PARTIE 4.12 : GRAPHIQUE DE RÉGRESSION
  # Affiche les observations et la droite de régression.
  # ----------------------------------------------------------
  
  output$regression_plot <- renderPlot({
    
    df <- advanced_data()
    
    ggplot(df, aes(x = X, y = Y)) +
      geom_point(
        color = "#2878c8",
        size = 2.5,
        alpha = 0.7
      ) +
      geom_smooth(
        method = "lm",
        se = TRUE,
        color = "#e07836"
      ) +
      labs(
        title = "Droite de régression linéaire",
        x = input$advanced_x,
        y = input$advanced_y
      ) +
      theme_minimal(base_size = 14)
    
  })
  
  
  # ----------------------------------------------------------
  # PARTIE 4.13 : EXPORTATION DES DONNÉES
  # Permet de télécharger le jeu de données original en CSV.
  # ----------------------------------------------------------
  
  output$download_data <- downloadHandler(
    
    filename = function() {
      "donnees_exportees.csv"
    },
    
    content = function(file) {
      
      write.csv(
        dataset(),
        file,
        row.names = FALSE
      )
      
    }
    
  )
  
  
  # ----------------------------------------------------------
  # PARTIE 4.14 : EXPORTATION DES STATISTIQUES
  # Télécharge les indicateurs descriptifs calculés.
  # ----------------------------------------------------------
  
  output$download_stats <- downloadHandler(
    
    filename = function() {
      "statistiques_descriptives.csv"
    },
    
    content = function(file) {
      
      write.csv(
        statistics_data(),
        file,
        row.names = FALSE
      )
      
    }
    
  )
  
  
  # ----------------------------------------------------------
  # PARTIE 4.15 : EXPORTATION DES RÉSULTATS AVANCÉS
  # Télécharge les résultats de corrélation et de régression.
  # ----------------------------------------------------------
  
  output$download_analysis <- downloadHandler(
    
    filename = function() {
      "resultats_analyse.csv"
    },
    
    content = function(file) {
      
      df <- advanced_data()
      
      correlation <- cor.test(df$X, df$Y)
      
      model <- regression_model()
      
      summary_model <- summary(model)
      
      results <- data.frame(
        Indicateur = c(
          "Corrélation de Pearson",
          "P-value de corrélation",
          "Constante de régression",
          "Coefficient de X",
          "R-squared"
        ),
        
        Résultat = c(
          unname(correlation$estimate),
          correlation$p.value,
          coef(model)[1],
          coef(model)[2],
          summary_model$r.squared
        )
      )
      
      write.csv(
        results,
        file,
        row.names = FALSE
      )
      
    }
    
  )
  
  
  # ----------------------------------------------------------
  # PARTIE 4.16 : EXPORTATION DU GRAPHIQUE
  # Télécharge le graphique de régression au format PNG.
  # ----------------------------------------------------------
  
  output$download_plot <- downloadHandler(
    
    filename = function() {
      "graphique_regression.png"
    },
    
    content = function(file) {
      
      df <- advanced_data()
      
      p <- ggplot(df, aes(x = X, y = Y)) +
        geom_point(
          color = "#2878c8",
          size = 2.5,
          alpha = 0.7
        ) +
        geom_smooth(
          method = "lm",
          se = TRUE,
          color = "#e07836"
        ) +
        labs(
          title = "Droite de régression linéaire",
          x = input$advanced_x,
          y = input$advanced_y
        ) +
        theme_minimal(base_size = 14)
      
      ggsave(
        filename = file,
        plot = p,
        width = 9,
        height = 6,
        dpi = 300
      )
      
    }
    
  )
  
}


# ------------------------------------------------------------
# PARTIE 5 : LANCEMENT DE L'APPLICATION
# shinyApp relie l'interface utilisateur au serveur.
# ------------------------------------------------------------

shinyApp(
  ui = ui,
  server = server
)
