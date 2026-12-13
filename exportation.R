# =====================================================================
# DATALAB INTELLIGENCE - EXPORTATION & AUTOMATIC PROFESSIONAL REPORT
# Configurateur dynamique de graphiques (1..12), apercu instantane,
# interpretation Explainable AI par graphique, previsualisation et export
# PDF, Word DOCX modifiable, PNG individuels / ZIP et CSV.
# =====================================================================

exportation_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidPage(
    shiny::h2("Automatic Professional Report & Exportation", class = "page-title"),
    shiny::p("Configurez un rapport professionnel complet (PDF / Word DOCX) avec graphiques sur mesure, statistiques descriptives, audit Data Quality et interpretations Explainable AI."),

    # ---- Bloc 1 : Personnalisation du rapport ----
    shiny::wellPanel(
      style = "background:white; border-left:5px solid #142b4a;",
      shiny::h4(style = "margin-top:0; color:#142b4a;", "1. Personnalisation du rapport"),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::textInput(ns("report_title"), "Titre du rapport",
                           value = "Rapport d'Analyse Statistique & Intelligence Donnees")
        ),
        shiny::column(
          4,
          shiny::textInput(ns("report_subtitle"), "Sous-titre",
                           value = "Audit Data Quality, Visualisations & Explainable AI")
        ),
        shiny::column(
          4,
          shiny::textInput(ns("report_author"), "Auteur / Organisation",
                           value = "AHALAB Intelligence")
        )
      ),
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::checkboxGroupInput(
            ns("sections"),
            "Sections a inclure dans le rapport",
            choices = c(
              "Page 1 : Cover Page (Logo & metadata)"        = "cover",
              "Page 2 : Executive Summary"                   = "summary",
              "Page 3 : Data Quality"                        = "quality",
              "Page 4 : Statistical Analysis"                = "stats",
              "Pages suivantes : Data Visualization + IA"    = "charts",
              "Derniere page : Final Conclusion"             = "conclusion"
            ),
            selected = c("cover", "summary", "quality", "stats", "charts", "conclusion"),
            inline = FALSE
          )
        ),
        shiny::column(
          6,
          shiny::checkboxInput(
            ns("use_ai"),
            "Activer l'interpretation automatique Google Gemini (Explainable AI)",
            value = TRUE
          ),
          shiny::textInput(ns("model"), "Modele Gemini", value = "gemini-3.5-flash-lite"),
          if (!nzchar(Sys.getenv("GEMINI_API_KEY"))) {
            shiny::passwordInput(ns("api_key"), "Cle API Gemini (ou GEMINI_API_KEY)", placeholder = "AIza...")
          } else {
            shiny::div(
              style = "color:#1b7f3b; font-weight:600; margin-top:6px;",
              shiny::icon("check-circle"), " Cle API Gemini detectee (GEMINI_API_KEY)"
            )
          }
        )
      )
    ),

    # ---- Bloc 2 : Configuration des graphiques ----
    shiny::wellPanel(
      style = "background:white; border-left:5px solid #2878bd;",
      shiny::h4(style = "margin-top:0; color:#142b4a;", "2. Configuration personnalisee des graphiques"),
      shiny::fluidRow(
        shiny::column(
          3,
          shiny::numericInput(ns("n_charts"), "Nombre de graphiques", value = 2, min = 0, max = 12)
        ),
        shiny::column(
          9,
          shiny::div(
            style = "padding-top:24px;",
            shiny::span(style = "color:#64748b; margin-right:8px;", "Raccourcis :"),
            shiny::actionButton(ns("preset_1"), "1 graphique", class = "btn-default btn-sm"),
            shiny::actionButton(ns("preset_2"), "2 graphiques", class = "btn-default btn-sm"),
            shiny::actionButton(ns("preset_5"), "5 graphiques", class = "btn-default btn-sm"),
            shiny::actionButton(ns("preset_10"), "10 graphiques", class = "btn-default btn-sm"),
            shiny::actionButton(ns("analyze_all_charts_btn"),
                                "Analyser tous les graphiques (IA)",
                                class = "btn-info btn-sm",
                                icon = shiny::icon("wand-magic-sparkles"),
                                style = "margin-left:10px;")
          )
        )
      ),
      shiny::uiOutput(ns("charts_config_ui"))
    ),

    # ---- Bloc 3 : Previsualisation et Export multi-formats ----
    shiny::wellPanel(
      style = "background:white; border-left:5px solid #1b7f3b;",
      shiny::h4(style = "margin-top:0; color:#142b4a;", "3. Previsualisation et Exportation"),
      shiny::fluidRow(
        shiny::column(
          3,
          shiny::actionButton(ns("preview_btn"), "Previsualiser le rapport",
                              class = "btn-default", width = "100%",
                              icon = shiny::icon("eye"))
        ),
        shiny::column(
          3,
          shiny::downloadButton(ns("download_pdf"), "Telecharger PDF",
                                class = "btn-danger", style = "width:100%;")
        ),
        shiny::column(
          3,
          shiny::downloadButton(ns("download_docx"), "Telecharger Word (.docx)",
                                class = "btn-primary", style = "width:100%;")
        ),
        shiny::column(
          3,
          shiny::div(
            style = "display:flex; gap:6px;",
            shiny::downloadButton(ns("download_all_png"), "Graphiques (.zip)",
                                  class = "btn-info", style = "flex:1;"),
            shiny::downloadButton(ns("download_csv"), "Donnees (.csv)",
                                  class = "btn-success", style = "flex:1;")
          )
        )
      ),
      shiny::br(),
      shiny::uiOutput(ns("report_preview_ui"))
    )
  )
}

exportation_server <- function(id, data, source_name = NULL, shared_api_key = NULL, shared_model = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    max_slots <- 12L
    chart_explanations <- shiny::reactiveValues()
    preview_trigger <- shiny::reactiveVal(0L)

    df <- shiny::reactive({
      d <- data()
      shiny::req(d)
      as.data.frame(d, stringsAsFactors = FALSE)
    })

    current_source <- shiny::reactive({
      if (is.null(source_name)) return("Jeu de donnees")
      tryCatch(source_name(), error = function(e) "Jeu de donnees") %||% "Jeu de donnees"
    })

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
      m_local <- trimws(input$model %||% "")
      if (nzchar(m_local)) return(m_local)
      m_shared <- if (!is.null(shared_model)) {
        tryCatch(trimws(shared_model()), error = function(e) "")
      } else ""
      if (nzchar(m_shared)) m_shared else "gemini-3.5-flash-lite"
    })

    # Reinitialiser les explications IA en cache si les donnees changent
    shiny::observeEvent(df(), {
      for (k in seq_len(max_slots)) {
        chart_explanations[[paste0("c", k)]] <- NULL
      }
      preview_trigger(0L)
    }, ignoreInit = TRUE)

    # Raccourcis nombre de graphiques
    shiny::observeEvent(input$preset_1,  { shiny::updateNumericInput(session, "n_charts", value = 1) })
    shiny::observeEvent(input$preset_2,  { shiny::updateNumericInput(session, "n_charts", value = 2) })
    shiny::observeEvent(input$preset_5,  { shiny::updateNumericInput(session, "n_charts", value = 5) })
    shiny::observeEvent(input$preset_10, { shiny::updateNumericInput(session, "n_charts", value = 10) })

    # UI dynamique des graphiques configures
    output$charts_config_ui <- shiny::renderUI({
      d <- df()
      n <- suppressWarnings(as.integer(input$n_charts %||% 0L))
      if (is.na(n) || n < 0L) n <- 0L
      if (n > max_slots) n <- max_slots

      if (n == 0L) {
        return(shiny::helpText("Aucun graphique selectionne (le rapport inclura uniquement les sections textuelles et tableaux)."))
      }

      type_choices <- get_chart_type_choices(d)
      shiny::validate(shiny::need(length(type_choices) > 0, "Aucune colonne disponible."))

      shiny::tagList(
        lapply(seq_len(n), function(i) {
          def_type <- unname(type_choices[((i - 1L) %% length(type_choices)) + 1L])
          ax <- get_axis_choices(d, def_type)
          def_x <- if (length(ax$x_choices)) unname(ax$x_choices[1]) else ""
          def_y <- if (length(ax$y_choices)) {
            if (isTRUE(ax$y_required) && length(ax$y_choices) >= 2 && def_x == unname(ax$y_choices[1])) {
              unname(ax$y_choices[2])
            } else {
              unname(ax$y_choices[1])
            }
          } else ""

          shiny::div(
            style = "border:1px solid #dbe6f3; border-radius:10px; padding:14px; margin-top:14px; background:#f8fafc;",
            shiny::fluidRow(
              shiny::column(6, shiny::h4(style = "margin:0; color:#142b4a;", sprintf("Graphique #%d", i))),
              shiny::column(
                6,
                style = "text-align:right;",
                shiny::actionButton(session$ns(paste0("explain_btn_", i)),
                                    "Analyser avec l'IA",
                                    class = "btn-info btn-sm",
                                    icon = shiny::icon("brain")),
                shiny::downloadButton(session$ns(paste0("dl_png_", i)),
                                      "Telecharger PNG",
                                      class = "btn-default btn-sm",
                                      style = "margin-left:6px;")
              )
            ),
            shiny::hr(style = "margin:8px 0 12px 0;"),
            shiny::fluidRow(
              shiny::column(3, shiny::selectInput(session$ns(paste0("type_", i)), "Type de graphique",
                                                  choices = type_choices, selected = def_type)),
              shiny::column(3, shiny::selectInput(session$ns(paste0("x_", i)), "Axe X",
                                                  choices = ax$x_choices, selected = def_x)),
              shiny::column(3, shiny::selectInput(session$ns(paste0("y_", i)), "Axe Y",
                                                  choices = ax$y_choices, selected = def_y)),
              shiny::column(3, shiny::selectInput(session$ns(paste0("group_", i)), "Groupement / Couleur",
                                                  choices = ax$group_choices, selected = ""))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::textInput(session$ns(paste0("title_", i)), "Titre personnalise",
                                                placeholder = "Titre automatique si vide")),
              shiny::column(6, shiny::div(style = "padding-top:26px; color:#64748b; font-size:12px;",
                                          shiny::textOutput(session$ns(paste0("helper_", i)), inline = TRUE)))
            ),
            shiny::fluidRow(
              shiny::column(7, shiny::plotOutput(session$ns(paste0("preview_plot_", i)), height = "310px")),
              shiny::column(5, shiny::uiOutput(session$ns(paste0("ai_preview_", i))))
            )
          )
        })
      )
    })

    # Enregistrement unique des slots 1..max_slots
    for (slot in seq_len(max_slots)) {
      local({
        j <- slot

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

        slot_spec <- shiny::reactive({
          tp <- input[[paste0("type_", j)]]
          x  <- input[[paste0("x_", j)]]
          shiny::req(tp, x)
          y  <- input[[paste0("y_", j)]] %||% ""
          g  <- input[[paste0("group_", j)]] %||% ""
          tt <- trimws(input[[paste0("title_", j)]] %||% "")
          list(
            type  = tp,
            x     = x,
            y     = y,
            group = g,
            title = if (nzchar(tt)) tt else default_chart_title(tp, x, if (nzchar(y)) y else NULL, if (nzchar(g)) g else NULL)
          )
        })

        output[[paste0("preview_plot_", j)]] <- shiny::renderPlot({
          d <- df()
          build_chart_plot(d, slot_spec(), base_size = 11)
        })

        output[[paste0("dl_png_", j)]] <- shiny::downloadHandler(
          filename = function() {
            paste0("ahalab_graphique_", j, "_", Sys.Date(), ".png")
          },
          content = function(file) {
            d <- df()
            p <- build_chart_plot(d, slot_spec(), base_size = 13)
            ggplot2::ggsave(file, plot = p, width = 9.5, height = 5.4, dpi = 300, bg = "white")
          }
        )

        shiny::observeEvent(input[[paste0("explain_btn_", j)]], {
          d <- df()
          sp <- slot_spec()
          key <- get_effective_key()
          res <- shiny::withProgress(message = sprintf("Analyse IA du graphique %d...", j), value = 0.4, {
            if (isTRUE(input$use_ai)) {
              explain_chart_with_ai(d, sp, api_key = key, model = get_effective_model())
            } else {
              st <- extract_chart_stats(d, sp)
              if (isTRUE(st$ok)) {
                list(ok = TRUE, used_ai = FALSE, api_message = "Mode statistique local selectionne.",
                     stats_text = st$text, spec = st$spec, meta = st$meta,
                     sections = .chart_fallback_explanation(st))
              } else {
                list(ok = FALSE, used_ai = FALSE, api_message = st$message, sections = NULL)
              }
            }
          })
          chart_explanations[[paste0("c", j)]] <- res
        })

        output[[paste0("ai_preview_", j)]] <- shiny::renderUI({
          res <- chart_explanations[[paste0("c", j)]]
          if (is.null(res)) {
            return(shiny::div(
              style = "background:white; border:1px dashed #cbd5e1; border-radius:8px; padding:12px; color:#64748b; font-size:12.5px;",
              shiny::strong("Apercu Explainable AI : "),
              "cliquez sur 'Analyser avec l'IA' ou sur 'Analyser tous les graphiques (IA)' pour previsualiser l'interpretation avant exportation."
            ))
          }
          render_chart_explanation_ui(res)
        })
      })
    }

    collect_charts_config <- function() {
      n <- suppressWarnings(as.integer(input$n_charts %||% 0L))
      if (is.na(n) || n <= 0L) return(list())
      n <- min(n, max_slots)
      d <- df()
      specs <- vector("list", n)
      for (i in seq_len(n)) {
        tp <- input[[paste0("type_", i)]] %||% "bar"
        x  <- input[[paste0("x_", i)]] %||% names(d)[1]
        y  <- input[[paste0("y_", i)]] %||% ""
        g  <- input[[paste0("group_", i)]] %||% ""
        tt <- trimws(input[[paste0("title_", i)]] %||% "")
        specs[[i]] <- list(
          type  = tp,
          x     = x,
          y     = y,
          group = g,
          title = if (nzchar(tt)) tt else default_chart_title(tp, x, if (nzchar(y)) y else NULL, if (nzchar(g)) g else NULL)
        )
      }
      # lapply preserve exactement la longueur n meme si certains elements sont NULL
      precomp <- lapply(seq_len(n), function(i) chart_explanations[[paste0("c", i)]])
      list(specs = specs, precomputed = precomp)
    }

    # Analyser tous les graphiques en serie
    shiny::observeEvent(input$analyze_all_charts_btn, {
      d <- df()
      collected <- collect_charts_config()
      n <- length(collected$specs)
      if (n == 0L) {
        shiny::showNotification("Aucun graphique configure a analyser.", type = "warning")
        return()
      }
      key <- get_effective_key()
      if (isTRUE(input$use_ai) && !nzchar(key)) {
        shiny::showNotification("Cle API Gemini absente : analyse en mode statistique local.", type = "warning", duration = 7)
      }
      shiny::withProgress(message = "Analyse Explainable AI des graphiques...", value = 0, {
        for (i in seq_len(n)) {
          shiny::incProgress(1 / n, detail = sprintf("Graphique %d / %d", i, n))
          sp <- collected$specs[[i]]
          res <- if (isTRUE(input$use_ai)) {
            explain_chart_with_ai(d, sp, api_key = key, model = get_effective_model())
          } else {
            st <- extract_chart_stats(d, sp)
            list(ok = isTRUE(st$ok), used_ai = FALSE, api_message = if (isTRUE(st$ok)) "Mode local" else st$message,
                 stats_text = st$text %||% "", spec = st$spec %||% sp, meta = st$meta,
                 sections = if (isTRUE(st$ok)) .chart_fallback_explanation(st) else NULL)
          }
          chart_explanations[[paste0("c", i)]] <- res
        }
      })
      shiny::showNotification("Analyses Explainable AI terminees.", type = "message")
    })

    # Previsualisation du rapport avant exportation
    shiny::observeEvent(input$preview_btn, {
      d_ok <- tryCatch({
        d <- data()
        is.data.frame(d) && nrow(d) > 0
      }, error = function(e) FALSE)
      if (!isTRUE(d_ok)) {
        shiny::showNotification("Veuillez d'abord importer un fichier CSV ou Excel avant de previsualiser le rapport.",
                                type = "warning", duration = 6)
        return()
      }
      preview_trigger(preview_trigger() + 1L)
    })

    output$report_preview_ui <- shiny::renderUI({
      req_cnt <- preview_trigger()
      if (req_cnt == 0L) return(NULL)
      d <- df()
      q <- data_quality_report(d)
      collected <- collect_charts_config()
      secs <- input$sections %||% character(0)

      sec_labels <- c(
        cover      = "Page 1 : Cover Page (Logo + titre + source)",
        summary    = "Page 2 : Executive Summary",
        quality    = "Page 3 : Data Quality",
        stats      = "Page 4 : Statistical Analysis",
        charts     = sprintf("Pages suivantes : Data Visualization (%d graphique(s))", length(collected$specs)),
        conclusion = "Derniere page : Final Conclusion"
      )

      shiny::div(
        style = "border:1px solid #cbd5e1; border-radius:10px; padding:16px; background:#f8fafc;",
        shiny::h4(style = "margin-top:0; color:#142b4a;",
                  paste("Previsualisation :", input$report_title %||% "Rapport AHALAB Intelligence")),
        shiny::p(style = "color:#475569;",
                 sprintf("Source : %s | %d lignes x %d colonnes | Score qualite : %d/100 (%s)",
                         current_source(), nrow(d), ncol(d), q$score, q$status)),
        if (length(secs) > 0) {
          shiny::tagList(
            shiny::strong("Sections incluses :"),
            shiny::tags$ul(lapply(secs, function(s) shiny::tags$li(sec_labels[[s]] %||% s)))
          )
        } else {
          shiny::p(style = "color:#b3261e;", "Aucune section selectionnee.")
        },
        if (length(collected$specs) > 0) {
          shiny::tagList(
            shiny::strong("Graphiques configures :"),
            shiny::tags$ol(lapply(seq_along(collected$specs), function(i) {
              sp <- collected$specs[[i]]
              has_ai <- length(collected$precomputed) >= i && !is.null(collected$precomputed[[i]])
              shiny::tags$li(sprintf("%s [%s : %s%s] — %s",
                                     sp$title, sp$type, sp$x,
                                     if (nzchar(sp$y)) paste(" vs", sp$y) else "",
                                     if (has_ai) "Analyse IA prete" else "Analyse generee a l'export"))
            }))
          )
        }
      )
    })

    build_bundle_for_export <- function(progress) {
      d <- df()
      collected <- collect_charts_config()
      cfg <- list(
        title                    = input$report_title,
        subtitle                 = input$report_subtitle,
        author                   = input$report_author,
        sections                 = input$sections %||% c("cover", "summary", "quality", "stats", "charts", "conclusion"),
        charts                   = collected$specs,
        precomputed_explanations = collected$precomputed,
        use_ai                   = isTRUE(input$use_ai)
      )
      prepare_report_bundle(
        df          = d,
        config      = cfg,
        source_name = current_source(),
        api_key     = get_effective_key(),
        model       = get_effective_model(),
        progress_cb = function(val, msg) progress$set(value = val, detail = msg)
      )
    }

    # Export Word DOCX
    output$download_docx <- shiny::downloadHandler(
      filename = function() {
        paste0("rapport_ahalab_intelligence_", format(Sys.Date(), "%Y%m%d"), ".docx")
      },
      content = function(file) {
        progress <- shiny::Progress$new()
        on.exit(progress$close(), add = TRUE)
        progress$set(message = "Generation du rapport Word DOCX...", value = 0.05)

        tryCatch({
          bundle <- build_bundle_for_export(progress)
          progress$set(value = 0.90, detail = "Assemblage du document DOCX...")
          generate_docx_report(bundle, file)
          progress$set(value = 1)
        }, error = function(e) {
          shiny::showNotification(paste("Erreur generation DOCX :", conditionMessage(e)),
                                  type = "error", duration = 12)
          stop(e)
        })
      }
    )

    # Export PDF professionnel
    output$download_pdf <- shiny::downloadHandler(
      filename = function() {
        paste0("rapport_ahalab_intelligence_", format(Sys.Date(), "%Y%m%d"), ".pdf")
      },
      content = function(file) {
        progress <- shiny::Progress$new()
        on.exit(progress$close(), add = TRUE)
        progress$set(message = "Generation du rapport PDF professionnel...", value = 0.05)

        tryCatch({
          bundle <- build_bundle_for_export(progress)
          progress$set(value = 0.88, detail = "Compilation LaTeX / PDF...")
          generate_pdf_report(bundle, file)
          progress$set(value = 1)
        }, error = function(e) {
          shiny::showNotification(paste("Erreur generation PDF :", conditionMessage(e)),
                                  type = "error", duration = 15)
          stop(e)
        })
      }
    )

    # Export de tous les graphiques configures en ZIP (PNG HD)
    output$download_all_png <- shiny::downloadHandler(
      filename = function() {
        paste0("graphiques_ahalab_", format(Sys.Date(), "%Y%m%d"), ".zip")
      },
      content = function(file) {
        d <- df()
        collected <- collect_charts_config()
        shiny::validate(shiny::need(length(collected$specs) > 0, "Configurez au moins 1 graphique."))
        tmp_dir <- tempfile("datalab_pngs_")
        dir.create(tmp_dir, recursive = TRUE)
        files <- character(0)
        for (i in seq_along(collected$specs)) {
          f <- file.path(tmp_dir, sprintf("graphique_%02d_%s.png", i, collected$specs[[i]]$type))
          p <- build_chart_plot(d, collected$specs[[i]], base_size = 13)
          ggplot2::ggsave(f, plot = p, width = 9.5, height = 5.4, dpi = 300, bg = "white")
          files <- c(files, f)
        }
        zip::zipr(zipfile = file, files = files)
      }
    )

    # Export CSV
    output$download_csv <- shiny::downloadHandler(
      filename = function() {
        paste0("ahalab_donnees_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        utils::write.csv(df(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
  })
}
