# =====================================================================
# DATALAB INTELLIGENCE - AUTOMATIC PROFESSIONAL REPORT GENERATOR
# Preparation des donnees analytiques du rapport + generation :
#   - Word DOCX modifiable (officer + flextable)
#   - PDF professionnel (rmarkdown + knitr + TinyTeX/LaTeX)
# =====================================================================

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || is.na(a[1]) || !nzchar(as.character(a[1]))) b else a
}

# ------------------------- 1. PREPARATION DU BUNDLE DE RAPPORT -------------------------

.compute_descriptive_stats <- function(df) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num_cols) == 0) {
    return(data.frame(
      Variable   = character(0),
      N_valides  = integer(0),
      Moyenne    = numeric(0),
      Mediane    = numeric(0),
      Minimum    = numeric(0),
      Maximum    = numeric(0),
      Ecart_type = numeric(0),
      stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(num_cols, function(nm) {
    v <- df[[nm]]
    v <- v[is.finite(v)]
    if (length(v) == 0) {
      return(data.frame(
        Variable = nm, N_valides = 0L, Moyenne = NA_real_, Mediane = NA_real_,
        Minimum = NA_real_, Maximum = NA_real_, Ecart_type = NA_real_,
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      Variable   = nm,
      N_valides  = length(v),
      Moyenne    = round(mean(v), 3),
      Mediane    = round(stats::median(v), 3),
      Minimum    = round(min(v), 3),
      Maximum    = round(max(v), 3),
      Ecart_type = round(if (length(v) > 1) stats::sd(v) else 0, 3),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

.compute_top_correlations <- function(df, max_cols = 12L) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num_cols) < 2) return(list(matrix = NULL, pairs = NULL))

  sub_df <- df[, utils::head(num_cols, max_cols), drop = FALSE]
  keep <- vapply(sub_df, function(x) {
    v <- x[is.finite(x)]
    length(v) >= 3 && length(unique(v)) >= 2
  }, logical(1))
  sub_df <- sub_df[, keep, drop = FALSE]
  if (ncol(sub_df) < 2) return(list(matrix = NULL, pairs = NULL))

  cm <- suppressWarnings(stats::cor(sub_df, use = "pairwise.complete.obs"))
  cm_work <- cm
  cm_work[lower.tri(cm_work, diag = TRUE)] <- NA
  idx <- which(!is.na(cm_work), arr.ind = TRUE)
  if (nrow(idx) == 0) return(list(matrix = round(cm, 3), pairs = NULL))

  pairs <- data.frame(
    Variable_1  = rownames(cm_work)[idx[, 1]],
    Variable_2  = colnames(cm_work)[idx[, 2]],
    Correlation = round(cm_work[idx], 3),
    stringsAsFactors = FALSE
  )
  pairs <- pairs[order(abs(pairs$Correlation), decreasing = TRUE), , drop = FALSE]
  pairs$Intensite <- ifelse(
    abs(pairs$Correlation) >= 0.7, "Forte",
    ifelse(abs(pairs$Correlation) >= 0.4, "Moderee", "Faible")
  )
  list(matrix = round(cm, 3), pairs = utils::head(pairs, 15))
}

.compute_variable_overview <- function(df) {
  data.frame(
    Variable           = names(df),
    Type               = vapply(df, function(x) class(x)[1], character(1)),
    Manquants          = vapply(df, function(x) sum(is.na(x)), integer(1)),
    Pourcentage_NA     = vapply(df, function(x) round(100 * mean(is.na(x)), 2), numeric(1)),
    Valeurs_distinctes = vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1)),
    stringsAsFactors   = FALSE
  )
}

#' Construit le bundle complet (tableaux, graphiques HD, interpretations IA) pour PDF/DOCX
prepare_report_bundle <- function(df,
                                  config = list(),
                                  source_name = "Jeu de donnees",
                                  api_key = NULL,
                                  model = DEFAULT_GEMINI_MODEL,
                                  progress_cb = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) == 0 || ncol(df) == 0) {
    stop("Le jeu de donnees est vide : impossible de generer le rapport.")
  }

  report_title    <- trimws(config$title %||% "Rapport Professionnel d'Analyse des Donnees")
  report_subtitle <- trimws(config$subtitle %||% "Synthese Statistique, Qualite des Donnees & Explainable AI")
  report_author   <- trimws(config$author %||% "AHALAB Intelligence")
  sections        <- config$sections %||% c("cover", "summary", "quality", "stats", "charts", "conclusion")
  charts_cfg      <- config$charts %||% list()
  use_ai          <- isTRUE(config$use_ai %||% TRUE)
  precomputed     <- config$precomputed_explanations %||% list()

  work_dir <- tempfile("datalab_report_")
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)

  if (is.function(progress_cb)) progress_cb(0.15, "Calcul de la qualite et des statistiques descriptives...")

  logo_path <- generate_datalab_logo(file.path(work_dir, "datalab_logo.png"))
  quality_res <- data_quality_report(df)
  var_overview <- .compute_variable_overview(df)
  desc_stats <- .compute_descriptive_stats(df)
  corr_info <- .compute_top_correlations(df)

  # Graphiques + interpretations
  chart_items <- list()
  n_charts <- length(charts_cfg)
  if ("charts" %in% sections && n_charts > 0) {
    for (i in seq_len(n_charts)) {
      sp <- charts_cfg[[i]]
      if (is.function(progress_cb)) {
        progress_cb(0.20 + 0.50 * (i / max(1, n_charts)),
                    sprintf("Generation et analyse IA du graphique %d / %d...", i, n_charts))
      }

      png_file <- file.path(work_dir, sprintf("chart_%02d.png", i))
      p <- build_chart_plot(df, sp, base_size = 12)
      ggplot2::ggsave(png_file, plot = p, width = 8.6, height = 4.9, dpi = 300, bg = "white")

      expl <- NULL
      if (length(precomputed) >= i && !is.null(precomputed[[i]]) && isTRUE(precomputed[[i]]$ok)) {
        prev_sp <- precomputed[[i]]$spec
        same_sp <- identical(prev_sp$type, sp$type) && identical(prev_sp$x, sp$x) &&
          identical(prev_sp$y %||% "", sp$y %||% "") && identical(prev_sp$group %||% "", sp$group %||% "")
        if (same_sp) expl <- precomputed[[i]]
      }

      if (is.null(expl)) {
        if (use_ai) {
          expl <- explain_chart_with_ai(df, sp, api_key = api_key, model = model)
        } else {
          st <- extract_chart_stats(df, sp)
          expl <- if (isTRUE(st$ok)) {
            list(ok = TRUE, used_ai = FALSE, api_message = "Mode statistique local selectionne.",
                 stats_text = st$text, spec = st$spec, meta = st$meta,
                 sections = .chart_fallback_explanation(st))
          } else {
            list(ok = FALSE, used_ai = FALSE, api_message = st$message, sections = NULL)
          }
        }
      }

      chart_items[[length(chart_items) + 1L]] <- list(
        index       = i,
        spec        = expl$spec %||% sp,
        png_path    = normalizePath(png_file, winslash = "/", mustWork = FALSE),
        explanation = expl
      )
    }
  }

  if (is.function(progress_cb)) progress_cb(0.78, "Redaction du resume executif et de la conclusion...")

  chart_expl_list <- lapply(chart_items, function(ci) ci$explanation)
  narratives <- if (use_ai) {
    generate_report_narratives_with_ai(
      df                 = df,
      quality_res        = quality_res,
      chart_explanations = chart_expl_list,
      source_name        = source_name,
      api_key            = api_key,
      model              = model
    )
  } else {
    generate_report_narratives_with_ai(
      df                 = df,
      quality_res        = quality_res,
      chart_explanations = chart_expl_list,
      source_name        = source_name,
      api_key            = "",
      model              = model
    )
  }

  list(
    work_dir     = work_dir,
    logo_path    = logo_path,
    generated_at = format(Sys.time(), "%d/%m/%Y a %H:%M"),
    date_only    = format(Sys.Date(), "%d/%m/%Y"),
    source_name  = source_name %||% "Jeu de donnees",
    title        = report_title,
    subtitle     = report_subtitle,
    author       = report_author,
    sections     = sections,
    n_rows       = nrow(df),
    n_cols       = ncol(df),
    n_numeric    = sum(vapply(df, is.numeric, logical(1))),
    n_other      = ncol(df) - sum(vapply(df, is.numeric, logical(1))),
    quality      = quality_res,
    var_overview = var_overview,
    desc_stats   = desc_stats,
    corr_info    = corr_info,
    chart_items  = chart_items,
    narratives   = narratives
  )
}

# ------------------------- 2. GENERATION WORD DOCX -------------------------

#' Genere le rapport Word DOCX modifiable avec officer et flextable
generate_docx_report <- function(bundle, out_path) {
  doc <- officer::read_docx()

  # En-tete et pied de page avec numerotation automatique
  hdr <- officer::block_list(
    officer::fpar(
      officer::ftext("AHALAB Intelligence  |  ", prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, bold = TRUE, font.size = 9, font.family = "Calibri")),
      officer::ftext(bundle$title, prop = officer::fp_text(color = DATALAB_COLORS$muted, font.size = 9, font.family = "Calibri")),
      fp_p = officer::fp_par(text.align = "right", border.bottom = officer::fp_border(color = DATALAB_COLORS$soft_border, width = 0.5))
    )
  )
  ftr <- officer::block_list(
    officer::fpar(
      officer::ftext(paste0("Source : ", bundle$source_name, "   |   Page "),
                     prop = officer::fp_text(color = DATALAB_COLORS$muted, font.size = 8.5, font.family = "Calibri")),
      officer::run_word_field("PAGE", prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, bold = TRUE, font.size = 8.5, font.family = "Calibri")),
      officer::ftext(" / ", prop = officer::fp_text(color = DATALAB_COLORS$muted, font.size = 8.5, font.family = "Calibri")),
      officer::run_word_field("NUMPAGES", prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, bold = TRUE, font.size = 8.5, font.family = "Calibri")),
      fp_p = officer::fp_par(text.align = "right", border.top = officer::fp_border(color = DATALAB_COLORS$soft_border, width = 0.5))
    )
  )
  sec_prop <- officer::prop_section(
    page_margins = officer::page_mar(top = 0.85, bottom = 0.85, left = 0.8, right = 0.8),
    header_default = hdr,
    footer_default = ftr
  )

  secs <- bundle$sections

  # PAGE 1 : COVER PAGE
  if ("cover" %in% secs) {
    if (file.exists(bundle$logo_path)) {
      doc <- officer::body_add_fpar(
        doc,
        officer::fpar(
          officer::external_img(src = bundle$logo_path, width = 2.6, height = 1.86),
          fp_p = officer::fp_par(text.align = "center", padding.bottom = 6)
        )
      )
    }
    doc <- officer::body_add_par(doc, "", style = "Normal")
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(bundle$title, prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, font.size = 24, bold = TRUE, font.family = "Calibri")),
        fp_p = officer::fp_par(padding.top = 18, padding.bottom = 6)
      )
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(bundle$subtitle, prop = officer::fp_text(color = DATALAB_COLORS$accent, font.size = 13, italic = TRUE, font.family = "Calibri")),
        fp_p = officer::fp_par(padding.bottom = 16, border.bottom = officer::fp_border(color = DATALAB_COLORS$accent, width = 2.5))
      )
    )
    doc <- officer::body_add_par(doc, "", style = "Normal")

    meta_df <- data.frame(
      Element = c("Plateforme", "Date de generation", "Fichier source", "Auteur / Equipe", "Dimensions du jeu de donnees", "Score Data Quality"),
      Detail  = c(
        "AHALAB Intelligence (SaaS Analytics & Explainable AI)",
        bundle$generated_at,
        bundle$source_name,
        bundle$author,
        sprintf("%d lignes x %d colonnes", bundle$n_rows, bundle$n_cols),
        sprintf("%d / 100 (%s)", bundle$quality$score, bundle$quality$status)
      ),
      stringsAsFactors = FALSE
    )
    doc <- flextable::body_add_flextable(doc, datalab_flextable(meta_df, font_size = 10))
    doc <- officer::body_add_par(doc, "", style = "Normal")
    doc <- docx_add_callout_box(
      doc,
      "Presentation du rapport",
      "Ce document professionnel presente une analyse complete des donnees chargees : synthese executive, audit automatise de la qualite, indicateurs statistiques descriptifs, visualisations haute resolution interpretees par Explainable AI et recommandations operationnelles.",
      border_hex = DATALAB_COLORS$dark_blue,
      bg_hex = DATALAB_COLORS$light_blue
    )
    doc <- officer::body_add_break(doc)
  }

  # PAGE 2 : EXECUTIVE SUMMARY
  if ("summary" %in% secs) {
    doc <- docx_add_section_title(doc, "1. Executive Summary", "Vue d'ensemble et principaux enseignements")

    kpi_df <- data.frame(
      Indicateur = c("Nombre de lignes", "Nombre de colonnes", "Variables numeriques", "Variables qualitatives / autres", "Score de qualite", "Valeurs manquantes"),
      Valeur     = c(
        format(bundle$n_rows, big.mark = " "),
        as.character(bundle$n_cols),
        as.character(bundle$n_numeric),
        as.character(bundle$n_other),
        sprintf("%d / 100 (%s)", bundle$quality$score, bundle$quality$status),
        sprintf("%d (%.2f%%)", bundle$quality$missing_count, 100 * bundle$quality$missing_count / max(1, bundle$n_rows * bundle$n_cols))
      ),
      stringsAsFactors = FALSE
    )
    doc <- flextable::body_add_flextable(doc, datalab_flextable(kpi_df))
    doc <- officer::body_add_par(doc, "", style = "Normal")

    doc <- docx_add_callout_box(doc, "Resume des resultats", bundle$narratives$executive_summary)
    doc <- docx_add_callout_box(doc, "Principales conclusions", bundle$narratives$key_findings, border_hex = DATALAB_COLORS$navy)

    doc <- docx_add_subsection_title(doc, "Variables analysees")
    doc <- flextable::body_add_flextable(doc, datalab_flextable(bundle$var_overview, max_rows = 30L))
    doc <- officer::body_add_break(doc)
  }

  # PAGE 3 : DATA QUALITY
  if ("quality" %in% secs) {
    doc <- docx_add_section_title(doc, "2. Data Quality", "Audit automatique de la qualite et de la fiabilite des donnees")

    doc <- docx_add_callout_box(
      doc,
      sprintf("Indicateur global : %d / 100 — %s", bundle$quality$score, bundle$quality$status),
      sprintf("Valeurs manquantes : %d | Lignes dupliquees : %d | Valeurs invalides ou vides : %d",
              bundle$quality$missing_count, bundle$quality$duplicate_count, bundle$quality$invalid_count),
      border_hex = if (bundle$quality$score >= 75) DATALAB_COLORS$success else DATALAB_COLORS$warning
    )

    doc <- docx_add_subsection_title(doc, "Problemes detectes")
    doc <- flextable::body_add_flextable(doc, datalab_flextable(bundle$quality$issues))
    doc <- officer::body_add_par(doc, "", style = "Normal")

    doc <- docx_add_subsection_title(doc, "Detail de completude et types par variable")
    doc <- flextable::body_add_flextable(doc, datalab_flextable(bundle$var_overview, max_rows = 35L))
    doc <- officer::body_add_par(doc, "", style = "Normal")

    doc <- docx_add_subsection_title(doc, "Recommandations de nettoyage")
    for (rec in bundle$quality$recommendations) {
      doc <- docx_add_body_text(doc, paste0("• ", rec))
    }
    doc <- officer::body_add_break(doc)
  }

  # PAGE 4 : STATISTICAL ANALYSIS
  if ("stats" %in% secs) {
    doc <- docx_add_section_title(doc, "3. Statistical Analysis", "Statistiques descriptives et correlations")

    doc <- docx_add_subsection_title(doc, "Statistiques descriptives des variables numeriques")
    if (nrow(bundle$desc_stats) > 0) {
      doc <- flextable::body_add_flextable(doc, datalab_flextable(bundle$desc_stats, max_rows = 30L))
    } else {
      doc <- docx_add_body_text(doc, "Aucune variable numerique disponible dans ce jeu de donnees.")
    }
    doc <- officer::body_add_par(doc, "", style = "Normal")

    doc <- docx_add_subsection_title(doc, "Analyse des correlations")
    if (!is.null(bundle$corr_info$pairs) && nrow(bundle$corr_info$pairs) > 0) {
      doc <- flextable::body_add_flextable(doc, datalab_flextable(bundle$corr_info$pairs, max_rows = 15L))
      doc <- officer::body_add_par(doc, "", style = "Normal")
      doc <- docx_add_body_text(doc, "Note methodologique : une correlation mesure une association lineaire et ne prouve jamais une relation de causalite.")
    } else {
      doc <- docx_add_body_text(doc, "Moins de deux variables numeriques non constantes disponibles pour le calcul des correlations.")
    }
    doc <- officer::body_add_break(doc)
  }

  # PAGES SUIVANTES : DATA VISUALIZATION
  if ("charts" %in% secs && length(bundle$chart_items) > 0) {
    for (ci in bundle$chart_items) {
      sp <- ci$spec
      ex <- ci$explanation
      doc <- docx_add_section_title(
        doc,
        sprintf("4.%d Data Visualization — %s", ci$index, sp$title),
        sprintf("Type : %s | Axe X : %s%s%s",
                sp$type, sp$x,
                if (nzchar(sp$y %||% "")) paste(" | Axe Y :", sp$y) else "",
                if (nzchar(sp$group %||% "")) paste(" | Groupement :", sp$group) else "")
      )
      if (file.exists(ci$png_path)) {
        doc <- officer::body_add_img(doc, src = ci$png_path, width = 6.6, height = 3.76)
      }
      doc <- officer::body_add_par(doc, "", style = "Normal")

      if (isTRUE(ex$ok) && !is.null(ex$sections)) {
        s <- ex$sections
        doc <- docx_add_callout_box(doc, "Description & Explication simple", s$explication_simple)
        doc <- docx_add_body_text(doc, s$observations, bold_prefix = "Observations statistiques : ")
        doc <- docx_add_body_text(doc, s$tendances, bold_prefix = "Tendances principales : ")
        doc <- docx_add_body_text(doc, s$comparaisons, bold_prefix = "Comparaisons importantes : ")
        doc <- docx_add_body_text(doc, s$anomalies, bold_prefix = "Anomalies eventuelles : ")
        doc <- docx_add_callout_box(doc, "Conclusion & Recommandations",
                                    paste0(s$conclusion, "\nRecommandation : ", s$recommandations),
                                    border_hex = DATALAB_COLORS$navy)
        doc <- docx_add_body_text(doc, s$limites, bold_prefix = "Limites : ")
      }
      doc <- officer::body_add_break(doc)
    }
  }

  # DERNIERE PAGE : FINAL CONCLUSION
  if ("conclusion" %in% secs) {
    doc <- docx_add_section_title(doc, "5. Final Conclusion", "Synthese generale, recommandations et limites")
    doc <- docx_add_callout_box(doc, "Synthese generale", bundle$narratives$final_synthesis, border_hex = DATALAB_COLORS$dark_blue, bg_hex = DATALAB_COLORS$light_blue)
    doc <- docx_add_callout_box(doc, "Resultats les plus importants", bundle$narratives$key_findings)
    doc <- docx_add_callout_box(doc, "Recommandations strategiques et techniques", bundle$narratives$final_recommendations, border_hex = DATALAB_COLORS$success)
    doc <- docx_add_callout_box(doc, "Limites de l'analyse", bundle$narratives$final_limits, border_hex = DATALAB_COLORS$muted)
  }

  doc <- officer::body_set_default_section(doc, sec_prop)
  print(doc, target = out_path)
  normalizePath(out_path, winslash = "/", mustWork = FALSE)
}

# ------------------------- 3. GENERATION PDF (R MARKDOWN + LATEX) -------------------------

#' Genere le rapport PDF professionnel via R Markdown et TinyTeX
generate_pdf_report <- function(bundle, out_path) {
  if (!ensure_pandoc_available()) {
    stop("Pandoc est introuvable pour generer le PDF. Utilisez le format Word DOCX ou installez Pandoc/RStudio.")
  }

  pdf_dir <- file.path(bundle$work_dir, "pdf_build")
  dir.create(pdf_dir, recursive = TRUE, showWarnings = FALSE)

  header_tex <- write_datalab_latex_header(
    file.path(pdf_dir, "datalab_header.tex"),
    bundle$title,
    bundle$source_name
  )

  # Sauvegarde du bundle RDS pour que le Rmd le charge proprement sans probleme d'environnement
  bundle_rds <- normalizePath(file.path(pdf_dir, "bundle.rds"), winslash = "/", mustWork = FALSE)
  saveRDS(bundle, bundle_rds)

  rmd_path <- file.path(pdf_dir, "rapport_datalab.Rmd")
  rmd_lines <- c(
    "---",
    "output:",
    "  pdf_document:",
    "    latex_engine: pdflatex",
    "    toc: false",
    "    number_sections: false",
    "    keep_tex: false",
    "    includes:",
    sprintf("      in_header: \"%s\"", header_tex),
    "geometry: margin=1.8cm",
    "fontsize: 10pt",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE)",
    sprintf("b <- readRDS(\"%s\")", bundle_rds),
    "secs <- b$sections",
    "esc <- function(x) {",
    "  x <- as.character(if (is.null(x) || length(x) == 0 || is.na(x[1])) '' else x[1])",
    "  x <- gsub('\\\\\\\\', '\\\\textbackslash{}', x)",
    "  x <- gsub('([#$%&_{}])', '\\\\\\\\\\\\1', x, perl = TRUE)",
    "  x <- gsub('~', '\\\\textasciitilde{}', x, fixed = TRUE)",
    "  x <- gsub('\\\\^', '\\\\textasciicircum{}', x)",
    "  x",
    "}",
    "```",
    "",
    "```{r cover, results='asis', eval=('cover' %in% b$sections)}",
    "cat('\\\\thispagestyle{empty}\\n')",
    "if (file.exists(b$logo_path)) {",
    "  cat(sprintf('\\\\begin{center}\\\\includegraphics[width=0.34\\\\textwidth]{%s}\\\\end{center}\\n', b$logo_path))",
    "}",
    "cat('\\\\vspace{1.2cm}\\n')",
    "cat(sprintf('{\\\\Huge\\\\bfseries\\\\color{datalabDark} %s}\\\\[0.4cm]\\n', esc(b$title)))",
    "cat(sprintf('{\\\\large\\\\itshape\\\\color{datalabBlue} %s}\\\\[0.5cm]\\n', esc(b$subtitle)))",
    "cat('\\\\noindent\\\\color{datalabBlue}\\\\rule{\\\\textwidth}{2pt}\\\\[0.8cm]\\n')",
    "meta_df <- data.frame(",
    "  Element = c('Plateforme', 'Date de generation', 'Fichier source', 'Auteur / Equipe', 'Dimensions', 'Score Data Quality'),",
    "  Detail = c('DataLab Intelligence', b$generated_at, b$source_name, b$author, sprintf('%d lignes x %d colonnes', b$n_rows, b$n_cols), sprintf('%d / 100 (%s)', b$quality$score, b$quality$status)),",
    "  stringsAsFactors = FALSE",
    ")",
    "print(knitr::kable(meta_df, format = 'latex', booktabs = TRUE))",
    "cat('\\\\vspace{0.8cm}\\n')",
    "cat('\\\\begin{datalabbox}{Presentation}\\n')",
    "cat('Ce rapport professionnel a ete genere automatiquement par \\\\textbf{AHALAB Intelligence}. Il reunit la synthese executive, l\\\\textquotesingle{}audit de qualite des donnees, les indicateurs statistiques, les visualisations haute resolution et leur interpretation Explainable AI.\\n')",
    "cat('\\\\end{datalabbox}\\n')",
    "cat('\\\\newpage\\n')",
    "```",
    "",
    "```{r exec_summary, results='asis', eval=('summary' %in% b$sections)}",
    "cat('\\\\section{Executive Summary}\\n')",
    "kpi_df <- data.frame(",
    "  Indicateur = c('Nombre de lignes', 'Nombre de colonnes', 'Variables numeriques', 'Autres variables', 'Score Data Quality', 'Valeurs manquantes'),",
    "  Valeur = c(format(b$n_rows, big.mark=' '), as.character(b$n_cols), as.character(b$n_numeric), as.character(b$n_other), sprintf('%d/100 (%s)', b$quality$score, b$quality$status), as.character(b$quality$missing_count)),",
    "  stringsAsFactors = FALSE",
    ")",
    "print(knitr::kable(kpi_df, format = 'latex', booktabs = TRUE))",
    "cat('\\\\vspace{0.3cm}\\n')",
    "cat('\\\\begin{datalabbox}{Resume des resultats}\\n')",
    "cat(esc(b$narratives$executive_summary), '\\n')",
    "cat('\\\\end{datalabbox}\\n')",
    "cat('\\\\begin{datalabbox}{Principales conclusions}\\n')",
    "cat(gsub('\\n', '\\\\\\\\ ', esc(b$narratives$key_findings)), '\\n')",
    "cat('\\\\end{datalabbox}\\n')",
    "cat('\\\\subsection{Variables analysees}\\n')",
    "print(knitr::kable(utils::head(b$var_overview, 30), format = 'latex', booktabs = TRUE, longtable = TRUE))",
    "cat('\\\\newpage\\n')",
    "```",
    "",
    "```{r quality_sec, results='asis', eval=('quality' %in% b$sections)}",
    "cat('\\\\section{Data Quality}\\n')",
    "cat('\\\\begin{datalabbox}{Indicateurs de qualite}\\n')",
    "cat(sprintf('Score global : \\\\textbf{%d / 100 (%s)} \\\\\\\\ Valeurs manquantes : %d \\\\textbar{} Doublons : %d \\\\textbar{} Cellules invalides/vides : %d\\n', b$quality$score, esc(b$quality$status), b$quality$missing_count, b$quality$duplicate_count, b$quality$invalid_count))",
    "cat('\\\\end{datalabbox}\\n')",
    "cat('\\\\subsection{Problemes detectes}\\n')",
    "print(knitr::kable(b$quality$issues, format = 'latex', booktabs = TRUE))",
    "cat('\\\\subsection{Detail par variable}\\n')",
    "print(knitr::kable(utils::head(b$var_overview, 30), format = 'latex', booktabs = TRUE, longtable = TRUE))",
    "cat('\\\\subsection{Recommandations de nettoyage}\\n\\\\begin{itemize}\\n')",
    "for (r in b$quality$recommendations) cat('\\\\item ', esc(r), '\\n')",
    "cat('\\\\end{itemize}\\n\\\\newpage\\n')",
    "```",
    "",
    "```{r stats_sec, results='asis', eval=('stats' %in% b$sections)}",
    "cat('\\\\section{Statistical Analysis}\\n')",
    "cat('\\\\subsection{Statistiques descriptives}\\n')",
    "if (nrow(b$desc_stats) > 0) {",
    "  print(knitr::kable(utils::head(b$desc_stats, 30), format = 'latex', booktabs = TRUE, longtable = TRUE))",
    "} else {",
    "  cat('Aucune variable numerique disponible.\\n')",
    "}",
    "cat('\\\\subsection{Correlations notables}\\n')",
    "if (!is.null(b$corr_info$pairs) && nrow(b$corr_info$pairs) > 0) {",
    "  print(knitr::kable(b$corr_info$pairs, format = 'latex', booktabs = TRUE))",
    "  cat('\\\\par\\\\small\\\\textit{Rappel : une correlation ne prouve pas une relation de causalite.}\\\\normalsize\\n')",
    "} else {",
    "  cat('Pas assez de variables numeriques non constantes pour calculer des correlations.\\n')",
    "}",
    "cat('\\\\newpage\\n')",
    "```",
    "",
    "```{r charts_sec, results='asis', eval=('charts' %in% b$sections && length(b$chart_items) > 0)}",
    "cat('\\\\section{Data Visualization \\\\& Explainable AI}\\n')",
    "for (ci in b$chart_items) {",
    "  sp <- ci$spec",
    "  ex <- ci$explanation",
    "  cat(sprintf('\\\\subsection{Graphique %d : %s}\\n', ci$index, esc(sp$title)))",
    "  cat(sprintf('\\\\textit{Type : %s \\\\textbar{} Axe X : %s%s%s}\\\\[0.2cm]\\n', esc(sp$type), esc(sp$x), if (nzchar(sp$y %||% '')) paste0(' \\\\textbar{} Axe Y : ', esc(sp$y)) else '', if (nzchar(sp$group %||% '')) paste0(' \\\\textbar{} Groupe : ', esc(sp$group)) else ''))",
    "  if (file.exists(ci$png_path)) {",
    "    cat(sprintf('\\\\begin{center}\\\\includegraphics[width=0.95\\\\textwidth]{%s}\\\\end{center}\\n', ci$png_path))",
    "  }",
    "  if (isTRUE(ex$ok) && !is.null(ex$sections)) {",
    "    s <- ex$sections",
    "    cat('\\\\begin{datalabbox}{Interpretation Explainable AI}\\n')",
    "    cat('\\\\textbf{Description :} ', esc(s$explication_simple), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Observations :} ', gsub('\\n', ' ', esc(s$observations)), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Tendances :} ', esc(s$tendances), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Comparaisons :} ', esc(s$comparaisons), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Anomalies :} ', esc(s$anomalies), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Conclusion :} ', esc(s$conclusion), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Recommandations :} ', esc(s$recommandations), '\\\\\\\\[0.15cm]\\n')",
    "    cat('\\\\textbf{Limites :} ', esc(s$limites), '\\n')",
    "    cat('\\\\end{datalabbox}\\n')",
    "  }",
    "  cat('\\\\newpage\\n')",
    "}",
    "```",
    "",
    "```{r conclusion_sec, results='asis', eval=('conclusion' %in% b$sections)}",
    "cat('\\\\section{Final Conclusion}\\n')",
    "cat('\\\\begin{datalabbox}{Synthese generale}\\n', esc(b$narratives$final_synthesis), '\\n\\\\end{datalabbox}\\n')",
    "cat('\\\\begin{datalabbox}{Resultats les plus importants}\\n', gsub('\\n', '\\\\\\\\ ', esc(b$narratives$key_findings)), '\\n\\\\end{datalabbox}\\n')",
    "cat('\\\\begin{datalabbox}{Recommandations}\\n', gsub('\\n', '\\\\\\\\ ', esc(b$narratives$final_recommendations)), '\\n\\\\end{datalabbox}\\n')",
    "cat('\\\\begin{datalabbox}{Limites de l\\\\textquotesingle{}analyse}\\n', esc(b$narratives$final_limits), '\\n\\\\end{datalabbox}\\n')",
    "```"
  )

  writeLines(enc2utf8(rmd_lines), rmd_path, useBytes = TRUE)

  rendered <- rmarkdown::render(
    input       = rmd_path,
    output_file = basename(out_path),
    output_dir  = dirname(out_path),
    quiet       = TRUE,
    envir       = new.env(parent = globalenv())
  )
  normalizePath(rendered, winslash = "/", mustWork = FALSE)
}
