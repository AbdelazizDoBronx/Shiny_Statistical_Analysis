# =====================================================================
# DATALAB INTELLIGENCE - REPORT TEMPLATES & SAAS DESIGN SYSTEM
# Identite visuelle (bleu fonce / blanc / bleu clair), logo vectoriel PNG,
# decouverte automatique de Pandoc, et helpers de mise en page PDF/DOCX.
# Packages : ggplot2, officer, flextable, rmarkdown, knitr
# =====================================================================

DATALAB_COLORS <- list(
  dark_blue   = "#142b4a",
  navy        = "#17365d",
  primary     = "#2463a6",
  accent      = "#2878bd",
  light_blue  = "#eaf1f9",
  soft_border = "#cbd5e1",
  slate       = "#475569",
  muted       = "#64748b",
  bg_card     = "#f8fafc",
  success     = "#1b7f3b",
  warning     = "#c77700",
  danger      = "#b3261e"
)

#' Localise Pandoc automatiquement (utile hors session RStudio)
#' @return logical TRUE si Pandoc est disponible
ensure_pandoc_available <- function() {
  if (isTRUE(rmarkdown::pandoc_available())) return(TRUE)
  candidates <- c(
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
    "C:/Program Files/RStudio/bin/quarto/bin/tools",
    "C:/Program Files/Pandoc",
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Pandoc")
  )
  for (d in candidates) {
    if (nzchar(d) && dir.exists(d)) {
      try(rmarkdown::find_pandoc(dir = d, cache = FALSE), silent = TRUE)
      if (isTRUE(rmarkdown::pandoc_available())) return(TRUE)
    }
  }
  isTRUE(rmarkdown::pandoc_available())
}

#' Retourne le logo officiel AHALAB Intelligence (utilise logo/ahalab.png si present)
#' @param out_path chemin du fichier PNG a creer
#' @return chemin normalise du logo
generate_datalab_logo <- function(out_path = tempfile(fileext = ".png")) {
  custom_logo <- "logo/ahalab.png"
  if (file.exists(custom_logo)) {
    file.copy(custom_logo, out_path, overwrite = TRUE)
    return(normalizePath(out_path, winslash = "/", mustWork = FALSE))
  }

  bar_df <- data.frame(
    x    = c(1, 2, 3, 4),
    y    = c(0.45, 0.72, 0.58, 0.95),
    fill = c("#2878bd", "#4f86c6", "#0d9488", "#142b4a")
  )

  p <- ggplot2::ggplot() +
    ggplot2::annotate(
      "rect", xmin = 0.2, xmax = 12.0, ymin = 0.0, ymax = 2.6,
      fill = "#142b4a", color = "#2878bd", linewidth = 1.2
    ) +
    ggplot2::annotate(
      "rect", xmin = 0.55, xmax = 2.55, ymin = 0.35, ymax = 2.25,
      fill = "#ffffff", color = NA
    ) +
    ggplot2::geom_rect(
      data = bar_df,
      ggplot2::aes(
        xmin = 0.48 + (x - 1) * 0.42 + 0.22,
        xmax = 0.48 + (x - 1) * 0.42 + 0.52,
        ymin = 0.55,
        ymax = 0.55 + y * 1.45,
        fill = fill
      ),
      show.legend = FALSE
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::annotate(
      "text", x = 3.05, y = 1.62,
      label = "AHALAB INTELLIGENCE",
      hjust = 0, vjust = 0.5,
      size = 7.2, fontface = "bold", color = "#ffffff"
    ) +
    ggplot2::annotate(
      "text", x = 3.08, y = 0.88,
      label = "Statistical Analytics  |  Explainable AI  |  Executive Reporting",
      hjust = 0, vjust = 0.5,
      size = 3.6, color = "#bfdbfe"
    ) +
    ggplot2::coord_cartesian(xlim = c(0.1, 12.1), ylim = c(-0.05, 2.65), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "transparent", color = NA))

  ggplot2::ggsave(out_path, plot = p, width = 7.5, height = 1.65, dpi = 300, bg = "transparent")
  normalizePath(out_path, winslash = "/", mustWork = FALSE)
}

# ------------------------- HELPERS WORD DOCX (officer + flextable) -------------------------

#' Cree une table flextable au design SaaS DataLab Intelligence
datalab_flextable <- function(df, max_rows = 40L, font_size = 9.5) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) > max_rows) {
    df <- utils::head(df, max_rows)
  }
  # Formater proprement les nombres
  df[] <- lapply(df, function(col) {
    if (is.numeric(col)) round(col, 3) else as.character(col)
  })

  ft <- flextable::flextable(df)
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::font(ft, fontname = "Calibri", part = "all")
  ft <- flextable::fontsize(ft, size = font_size, part = "body")
  ft <- flextable::fontsize(ft, size = font_size + 0.5, part = "header")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = "#ffffff", part = "header")
  ft <- flextable::bg(ft, bg = DATALAB_COLORS$dark_blue, part = "header")
  ft <- flextable::color(ft, color = "#1e293b", part = "body")

  if (nrow(df) >= 2) {
    even_rows <- seq(2, nrow(df), by = 2)
    ft <- flextable::bg(ft, i = even_rows, bg = "#f4f7fb", part = "body")
  }

  border_col <- officer::fp_border(color = DATALAB_COLORS$soft_border, width = 0.6)
  ft <- flextable::border_inner_h(ft, border = border_col, part = "body")
  ft <- flextable::border_outer(ft, border = officer::fp_border(color = DATALAB_COLORS$navy, width = 1))
  ft <- flextable::padding(ft, padding.top = 5, padding.bottom = 5, padding.left = 6, padding.right = 6, part = "all")
  ft <- flextable::set_table_properties(ft, layout = "autofit", width = 1)
  ft
}

docx_add_section_title <- function(doc, title, subtitle = NULL) {
  p_title <- officer::fpar(
    officer::ftext(
      title,
      prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, font.size = 16, bold = TRUE, font.family = "Calibri")
    ),
    fp_p = officer::fp_par(
      padding.top = 10, padding.bottom = 4,
      border.bottom = officer::fp_border(color = DATALAB_COLORS$accent, width = 2)
    )
  )
  doc <- officer::body_add_fpar(doc, p_title)
  if (!is.null(subtitle) && nzchar(subtitle)) {
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(
          subtitle,
          prop = officer::fp_text(color = DATALAB_COLORS$muted, font.size = 10, italic = TRUE, font.family = "Calibri")
        ),
        fp_p = officer::fp_par(padding.top = 2, padding.bottom = 8)
      )
    )
  }
  doc
}

docx_add_subsection_title <- function(doc, title) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(
        title,
        prop = officer::fp_text(color = DATALAB_COLORS$primary, font.size = 12, bold = TRUE, font.family = "Calibri")
      ),
      fp_p = officer::fp_par(padding.top = 8, padding.bottom = 3)
    )
  )
}

docx_add_body_text <- function(doc, text, bold_prefix = NULL) {
  chunks <- list()
  if (!is.null(bold_prefix) && nzchar(bold_prefix)) {
    chunks[[length(chunks) + 1L]] <- officer::ftext(
      bold_prefix,
      prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, font.size = 10.5, bold = TRUE, font.family = "Calibri")
    )
  }
  chunks[[length(chunks) + 1L]] <- officer::ftext(
    as.character(text %||% ""),
    prop = officer::fp_text(color = "#1e293b", font.size = 10.5, font.family = "Calibri")
  )
  fp_arg <- do.call(officer::fpar, c(chunks, list(fp_p = officer::fp_par(padding.top = 2, padding.bottom = 5, line_spacing = 1.15))))
  officer::body_add_fpar(doc, fp_arg)
}

docx_add_callout_box <- function(doc, heading, text, border_hex = "#2878bd", bg_hex = "#f8fafc") {
  p <- officer::fpar(
    officer::ftext(
      paste0(heading, "\n"),
      prop = officer::fp_text(color = DATALAB_COLORS$dark_blue, font.size = 10.5, bold = TRUE, font.family = "Calibri")
    ),
    officer::ftext(
      as.character(text %||% ""),
      prop = officer::fp_text(color = "#334155", font.size = 10, font.family = "Calibri")
    ),
    fp_p = officer::fp_par(
      shading.color = bg_hex,
      padding.top = 7, padding.bottom = 7, padding.left = 10, padding.right = 10,
      border.left = officer::fp_border(color = border_hex, width = 3)
    )
  )
  doc <- officer::body_add_fpar(doc, p)
  officer::body_add_par(doc, "", style = "Normal")
}

# ------------------------- HELPERS PDF (R Markdown / LaTeX) -------------------------

#' Echappe les caracteres speciaux LaTeX dans un texte dynamique
escape_latex <- function(x) {
  x <- as.character(x %||% "")
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("([#$%&_{}])", "\\\\\\1", x, perl = TRUE)
  x <- gsub("~", "\\\\textasciitilde{}", x, fixed = TRUE)
  x <- gsub("\\^", "\\\\textasciicircum{}", x)
  x
}

#' Cree le fichier header-includes.tex pour le design SaaS PDF DataLab Intelligence
write_datalab_latex_header <- function(header_tex_path, report_title, source_name) {
  safe_title  <- escape_latex(report_title)
  safe_source <- escape_latex(source_name)

  tex <- c(
    "\\usepackage[french]{babel}",
    "\\usepackage{xcolor}",
    "\\usepackage{fancyhdr}",
    "\\usepackage{lastpage}",
    "\\usepackage{booktabs}",
    "\\usepackage{longtable}",
    "\\usepackage{array}",
    "\\usepackage{float}",
    "\\usepackage{titlesec}",
    "\\usepackage{tcolorbox}",
    "\\definecolor{datalabDark}{HTML}{142B4A}",
    "\\definecolor{datalabBlue}{HTML}{2878BD}",
    "\\definecolor{datalabLight}{HTML}{EAF1F9}",
    "\\definecolor{datalabSlate}{HTML}{475569}",
    "\\titleformat{\\section}{\\Large\\bfseries\\color{datalabDark}}{\\thesection.}{0.5em}{}[\\color{datalabBlue}\\titlerule]",
    "\\titleformat{\\subsection}{\\large\\bfseries\\color{datalabBlue}}{\\thesubsection}{0.5em}{}",
    "\\pagestyle{fancy}",
    "\\fancyhf{}",
    sprintf("\\fancyhead[L]{\\small\\color{datalabSlate}\\textbf{AHALAB Intelligence} \\textbar{} %s}", safe_title),
    sprintf("\\fancyhead[R]{\\small\\color{datalabSlate}%s}", safe_source),
    "\\fancyfoot[L]{\\small\\color{datalabSlate}Rapport genere automatiquement par AHALAB Intelligence}",
    "\\fancyfoot[R]{\\small\\color{datalabDark}\\textbf{Page \\thepage\\ / \\pageref{LastPage}}}",
    "\\renewcommand{\\headrulewidth}{0.4pt}",
    "\\renewcommand{\\footrulewidth}{0.4pt}",
    "\\newtcolorbox{datalabbox}[1]{colback=datalabLight!55,colframe=datalabBlue,fonttitle=\\bfseries,title={#1},boxrule=0.8pt,arc=3pt,left=6pt,right=6pt,top=5pt,bottom=5pt}"
  )
  writeLines(enc2utf8(tex), header_tex_path, useBytes = TRUE)
  normalizePath(header_tex_path, winslash = "/", mustWork = FALSE)
}
