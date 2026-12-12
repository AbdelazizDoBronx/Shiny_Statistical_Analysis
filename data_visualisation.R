# ============================================================
# DATALAB INTELLIGENCE - DATA VISUALISATION STUDIO & EXPLAINABLE AI
# Studio multi-graphiques avec filtrage intelligent des axes,
# apercu instantane et interpretation Explainable AI (8 rubriques).
# ============================================================

data_visualisation_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidPage(
    shiny::h2("Data Visualisation & Explainable AI", class = "page-title"),
    shiny::p("Configurez vos graphiques avec des axes adaptes au type de chaque variable, puis generez une interpretation Explainable AI basee sur les donnees exactes du graphique."),
    shiny::wellPanel(
      shiny::fluidRow(
        shiny::column(
          3,
          shiny::numericInput(
            ns("n_graphs"),
            "Nombre de graphiques",
            value = 2,
            min = 1,
            max = 10
          )
        ),
        shiny::column(
          4,
          shiny::checkboxInput(
            ns("interactive_mode"),
            "Mode interactif (Plotly) au survol",
            value = FALSE
          )
        ),
        shiny::column(
          5,
          if (!nzchar(Sys.getenv("GEMINI_API_KEY"))) {
            shiny::passwordInput(
              ns("api_key"),
              "Cle API Gemini (optionnel si GEMINI_API_KEY definie)",
              placeholder = "AIza..."
            )
          } else {
            shiny::div(
              style = "padding-top:25px; color:#1b7f3b; font-weight:600;",
              shiny::icon("check-circle"),
              " Cle API Gemini detectee (GEMINI_API_KEY)"
            )
          }
        )
      )
    ),
    shiny::uiOutput(ns("charts_ui"))
  )
}

data_visualisation_server <- function(id, data, shared_api_key = NULL, shared_model = NULL) {

  shiny::moduleServer(id, function(input, output, session) {

    max_slots <- 10L
    explanations <- shiny::reactiveValues()

    df <- shiny::reactive({
      d <- data()
      shiny::req(d)
      as.data.frame(d, stringsAsFactors = FALSE)
    })

    # Reinitialiser les explications quand les donnees changent
    shiny::observeEvent(df(), {
      for (k in seq_len(max_slots)) {
        explanations[[paste0("c", k)]] <- NULL
      }
    }, ignoreInit = TRUE)

    get_effective_key <- shiny::reactive({
      k_local <- if (!is.null(input$api_key)) trimws(input$api_key) else ""
      if (nzchar(k_local)) return(k_local)
      k_shared <- if (!is.null(shared_api_key)) {
        tryCatch(trimws(shared_api_key()), error = function(e) "")
      } else ""
      if (nzchar(k_shared)) return(k_shared)
      trimws(Sys.getenv("GEMINI_API_KEY", unset = ""))
    })

    get_effective_model <- shiny::reactive({
      m <- if (!is.null(shared_model)) {
        tryCatch(trimws(shared_model()), error = function(e) "")
      } else ""
      if (nzchar(m)) m else "gemini-3.5-flash-lite"
    })

    # Construction dynamique des panneaux de configuration (1..n_graphs)
    output$charts_ui <- shiny::renderUI({
      d <- df()
      n <- suppressWarnings(as.integer(input$n_graphs %||% 1L))
      if (is.na(n) || n < 1L) n <- 1L
      if (n > max_slots) n <- max_slots

      type_choices <- get_chart_type_choices(d)
      shiny::validate(shiny::need(length(type_choices) > 0, "Aucune colonne disponible dans le jeu de donnees."))

      shiny::tagList(
        lapply(seq_len(n), function(i) {
          default_type <- unname(type_choices[((i - 1L) %% length(type_choices)) + 1L])
          ax <- get_axis_choices(d, default_type)
          def_x <- if (length(ax$x_choices)) unname(ax$x_choices[1]) else ""
          def_y <- if (length(ax$y_choices)) {
            if (isTRUE(ax$y_required) && length(ax$y_choices) >= 2 && def_x == unname(ax$y_choices[1])) {
              unname(ax$y_choices[2])
            } else {
              unname(ax$y_choices[1])
            }
          } else ""

          shiny::wellPanel(
            style = "background:white; border-left: 5px solid #2878bd;",
            shiny::fluidRow(
              shiny::column(8, shiny::h3(style = "margin-top:0; color:#142b4a;", paste("Graphique", i))),
              shiny::column(
                4,
                style = "text-align:right;",
                shiny::actionButton(
                  session$ns(paste0("explain_btn_", i)),
                  "Expliquer avec l'IA (8 points)",
                  class = "btn-primary",
                  icon = shiny::icon("wand-magic-sparkles")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(
                3,
                shiny::selectInput(
                  session$ns(paste0("type_", i)),
                  "Type de graphique",
                  choices = type_choices,
                  selected = default_type
                )
              ),
              shiny::column(
                3,
                shiny::selectInput(
                  session$ns(paste0("x_", i)),
                  "Axe X",
                  choices = ax$x_choices,
                  selected = def_x
                )
              ),
              shiny::column(
                3,
                shiny::selectInput(
                  session$ns(paste0("y_", i)),
                  "Axe Y",
                  choices = ax$y_choices,
                  selected = def_y
                )
              ),
              shiny::column(
                3,
                shiny::selectInput(
                  session$ns(paste0("group_", i)),
                  "Groupement / Couleur",
                  choices = ax$group_choices,
                  selected = ""
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::textInput(
                  session$ns(paste0("custom_title_", i)),
                  "Titre personnalise (optionnel)",
                  placeholder = "Laisser vide pour un titre automatique"
                )
              ),
              shiny::column(
                6,
                shiny::div(
                  style = "padding-top:26px; color:#64748b; font-size:12.5px;",
                  shiny::textOutput(session$ns(paste0("helper_", i)), inline = TRUE)
                )
              )
            ),
            shiny::uiOutput(session$ns(paste0("title_", i))),
            shiny::uiOutput(session$ns(paste0("plot_container_", i))),
            shiny::uiOutput(session$ns(paste0("xai_card_", i)))
          )
        })
      )
    })

    # Enregistrement UNIQUE des observeurs et sorties pour les slots 1..max_slots
    for (slot in seq_len(max_slots)) {
      local({
        j <- slot

        # Mise a jour intelligente des axes quand le type de graphique change
        shiny::observeEvent(input[[paste0("type_", j)]], {
          d <- df()
          tp <- input[[paste0("type_", j)]]
          shiny::req(tp)
          ax <- get_axis_choices(d, tp)

          cur_x <- shiny::isolate(input[[paste0("x_", j)]])
          sel_x <- if (!is.null(cur_x) && cur_x %in% unname(ax$x_choices)) cur_x else {
            if (length(ax$x_choices)) unname(ax$x_choices[1]) else ""
          }
          shiny::updateSelectInput(session, paste0("x_", j), choices = ax$x_choices, selected = sel_x)

          cur_y <- shiny::isolate(input[[paste0("y_", j)]])
          sel_y <- if (!is.null(cur_y) && cur_y %in% unname(ax$y_choices)) cur_y else {
            if (isTRUE(ax$y_required) && length(ax$y_choices) >= 2 && sel_x == unname(ax$y_choices[1])) {
              unname(ax$y_choices[2])
            } else if (length(ax$y_choices)) {
              unname(ax$y_choices[1])
            } else ""
          }
          shiny::updateSelectInput(session, paste0("y_", j), choices = ax$y_choices, selected = sel_y)

          cur_g <- shiny::isolate(input[[paste0("group_", j)]])
          sel_g <- if (!is.null(cur_g) && cur_g %in% unname(ax$group_choices)) cur_g else ""
          shiny::updateSelectInput(session, paste0("group_", j), choices = ax$group_choices, selected = sel_g)
        }, ignoreInit = TRUE)

        output[[paste0("helper_", j)]] <- shiny::renderText({
          d <- df()
          tp <- input[[paste0("type_", j)]] %||% "bar"
          get_axis_choices(d, tp)$helper_text
        })

        current_spec <- shiny::reactive({
          tp <- input[[paste0("type_", j)]]
          x  <- input[[paste0("x_", j)]]
          shiny::req(tp, x)
          y  <- input[[paste0("y_", j)]] %||% ""
          g  <- input[[paste0("group_", j)]] %||% ""
          ct <- trimws(input[[paste0("custom_title_", j)]] %||% "")
          list(
            type  = tp,
            x     = x,
            y     = y,
            group = g,
            title = if (nzchar(ct)) ct else default_chart_title(tp, x, if (nzchar(y)) y else NULL, if (nzchar(g)) g else NULL)
          )
        })

        output[[paste0("title_", j)]] <- shiny::renderUI({
          sp <- current_spec()
          shiny::tagList(
            shiny::h4(style = "color:#17365d; margin-bottom:2px;", sp$title),
            shiny::p(
              style = "color:#64748b; font-size:12.5px; margin-bottom:8px;",
              sprintf("Type : %s | Axe X : %s%s%s",
                      sp$type, sp$x,
                      if (nzchar(sp$y)) paste(" | Axe Y :", sp$y) else "",
                      if (nzchar(sp$group)) paste(" | Groupe :", sp$group) else "")
            )
          )
        })

        output[[paste0("plot_container_", j)]] <- shiny::renderUI({
          if (isTRUE(input$interactive_mode) && requireNamespace("plotly", quietly = TRUE)) {
            plotly::plotlyOutput(session$ns(paste0("plotly_", j)), height = "380px")
          } else {
            shiny::plotOutput(session$ns(paste0("plot_", j)), height = "380px")
          }
        })

        output[[paste0("plot_", j)]] <- shiny::renderPlot({
          d <- df()
          sp <- current_spec()
          build_chart_plot(d, sp, base_size = 12)
        })

        if (requireNamespace("plotly", quietly = TRUE)) {
          output[[paste0("plotly_", j)]] <- plotly::renderPlotly({
            d <- df()
            sp <- current_spec()
            p <- build_chart_plot(d, sp, base_size = 11)
            plotly::ggplotly(p)
          })
        }

        # Declenchement Explainable AI sur demande pour ce graphique
        shiny::observeEvent(input[[paste0("explain_btn_", j)]], {
          d <- df()
          sp <- current_spec()
          key <- get_effective_key()
          if (!nzchar(key)) {
            shiny::showNotification(
              paste("Graphique", j, ": cle API Gemini absente. Affichage de la synthese statistique locale."),
              type = "warning", duration = 7
            )
          }
          res <- shiny::withProgress(message = paste("Analyse Explainable AI du Graphique", j, "..."), value = 0.4, {
            explain_chart_with_ai(
              df      = d,
              spec    = sp,
              api_key = key,
              model   = get_effective_model()
            )
          })
          explanations[[paste0("c", j)]] <- res
        })

        output[[paste0("xai_card_", j)]] <- shiny::renderUI({
          res <- explanations[[paste0("c", j)]]
          if (is.null(res)) return(NULL)
          render_chart_explanation_ui(res)
        })
      })
    }

  })
}
