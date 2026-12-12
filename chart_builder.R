# =====================================================================
# DATALAB INTELLIGENCE - CHART BUILDER ENGINE
# Construction intelligente de graphiques, filtrage par type de variable
# et extraction exacte des statistiques affichees pour Explainable AI
# et Automatic Professional Report.
# Packages requis : ggplot2, dplyr, scales
# =====================================================================

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || is.na(a[1]) || !nzchar(as.character(a[1]))) b else a
}

# Palette officielle DataLab Intelligence (SaaS bleu fonce / blanc / bleu clair)
DATALAB_PALETTE <- c(
  "#17365d", # Bleu nuit principal
  "#2878bd", # Bleu accent
  "#0d9488", # Teal analytique
  "#4f86c6", # Bleu clair
  "#d97706", # Ambre contraste
  "#6366f1", # Indigo doux
  "#0284c7", # Cyan profond
  "#64748b", # Gris ardoise
  "#1e40af", # Bleu royal
  "#059669"  # Vert emeraude
)

CHART_TYPE_LABELS <- c(
  "Bar Chart"        = "bar",
  "Line Chart"       = "line",
  "Scatter Plot"     = "scatter",
  "Histogram"        = "hist",
  "Boxplot"          = "box",
  "Pie Chart"        = "pie",
  "Area Chart"       = "area",
  "Heatmap"          = "heatmap",
  "Courbe de densite"= "density"
)

# ------------------------- CLASSIFICATION DES COLONNES -------------------------

#' Classifie les colonnes d'un data.frame selon leur type analytique
#' @param df data.frame
#' @return liste nommee des vecteurs de noms de colonnes
classify_columns <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  cols <- names(df)
  if (length(cols) == 0) {
    return(list(
      all = character(0),
      numeric = character(0),
      datetime = character(0),
      categorical = character(0),
      groupable = character(0),
      discrete_x = character(0)
    ))
  }

  is_num <- vapply(df, is.numeric, logical(1))
  is_dt  <- vapply(df, function(x) inherits(x, c("Date", "POSIXt")), logical(1))
  is_cat <- vapply(df, function(x) {
    is.character(x) || is.factor(x) || is.logical(x)
  }, logical(1))

  # Colonnes numeriques a faible cardinalite utilisables comme categories (ex: notes 1..5, annees)
  is_low_card_num <- vapply(df, function(x) {
    if (!is.numeric(x)) return(FALSE)
    ux <- unique(x[is.finite(x)])
    length(ux) >= 2 && length(ux) <= 15
  }, logical(1))

  # Colonnes adaptees au groupement/couleur (2 a 15 modalites non manquantes)
  is_groupable <- vapply(cols, function(nm) {
    x <- df[[nm]]
    if (!(is_cat[[nm]] || is_low_card_num[[nm]])) return(FALSE)
    ux <- unique(x[!is.na(x)])
    length(ux) >= 2 && length(ux) <= 15
  }, logical(1))

  list(
    all         = cols,
    numeric     = cols[is_num],
    datetime    = cols[is_dt],
    categorical = cols[is_cat],
    groupable   = cols[is_groupable],
    discrete_x  = cols[is_cat | is_low_card_num]
  )
}

#' Retourne les types de graphiques compatibles avec le jeu de donnees
#' @param df data.frame
#' @return vecteur nomme (Label = code)
get_chart_type_choices <- function(df) {
  info <- classify_columns(df)
  n_num <- length(info$numeric)
  n_all <- length(info$all)
  if (n_all == 0) return(character(0))

  keep <- character(0)
  # Bar & Pie & Heatmap possibles des qu'il y a au moins 1 colonne
  keep <- c(keep, "bar", "pie")
  if (n_all >= 2 || n_num >= 1) keep <- c(keep, "heatmap")
  if (n_num >= 1) {
    keep <- c(keep, "hist", "density", "box", "line", "area")
  }
  if (n_num >= 2) {
    keep <- c(keep, "scatter")
  }

  CHART_TYPE_LABELS[CHART_TYPE_LABELS %in% keep]
}

#' Retourne les choix d'axes X, Y et Groupement adaptes au type de graphique
#' @param df data.frame
#' @param chart_type character (bar, line, scatter, hist, box, pie, area, heatmap, density)
#' @return liste avec x_choices, y_choices, y_required, group_choices, helper_text
get_axis_choices <- function(df, chart_type) {
  info <- classify_columns(df)
  chart_type <- tolower(chart_type %||% "bar")

  none_group <- c("Aucun groupement" = "")
  group_choices <- c(none_group, stats::setNames(info$groupable, info$groupable))

  if (chart_type %in% c("hist", "density")) {
    return(list(
      x_choices     = info$numeric,
      y_choices     = c("Non utilise (calcul automatique)" = ""),
      y_required    = FALSE,
      group_choices = group_choices,
      helper_text   = "Axe X : variable numerique requise. L'axe Y represente la frequence ou la densite."
    ))
  }

  if (chart_type == "scatter") {
    return(list(
      x_choices     = info$numeric,
      y_choices     = info$numeric,
      y_required    = TRUE,
      group_choices = group_choices,
      helper_text   = "Axes X et Y : deux variables numeriques requises."
    ))
  }

  if (chart_type %in% c("line", "area")) {
    # Priorite aux colonnes temporelles puis numeriques puis discretes
    x_pref <- unique(c(info$datetime, info$numeric, info$discrete_x, info$all))
    return(list(
      x_choices     = x_pref,
      y_choices     = info$numeric,
      y_required    = TRUE,
      group_choices = group_choices,
      helper_text   = "Axe X : temps, ordre ou numerique. Axe Y : variable numerique obligatoire."
    ))
  }

  if (chart_type == "box") {
    x_pref <- unique(c(info$discrete_x, info$categorical, info$all))
    return(list(
      x_choices     = x_pref,
      y_choices     = info$numeric,
      y_required    = TRUE,
      group_choices = group_choices,
      helper_text   = "Axe X : variable de categorie/groupe. Axe Y : variable numerique obligatoire."
    ))
  }

  if (chart_type %in% c("bar", "pie")) {
    x_pref <- unique(c(info$discrete_x, info$categorical, info$all))
    y_pref <- c("Effectif (nombre d'observations)" = "", stats::setNames(info$numeric, paste0("Moyenne / Somme : ", info$numeric)))
    if (chart_type == "pie") {
      y_pref <- c("Effectif (nombre d'observations)" = "", stats::setNames(info$numeric, paste0("Somme : ", info$numeric)))
    }
    return(list(
      x_choices     = x_pref,
      y_choices     = y_pref,
      y_required    = FALSE,
      group_choices = if (chart_type == "pie") none_group else group_choices,
      helper_text   = if (chart_type == "pie") {
        "Axe X : variable categorielle (top 8 modalites). Axe Y optionnel (somme d'une variable numerique positive)."
      } else {
        "Axe X : categorie/modalite. Axe Y optionnel (effectifs si vide, ou moyenne d'une variable numerique)."
      }
    ))
  }

  if (chart_type == "heatmap") {
    x_pref <- unique(c(info$discrete_x, info$all))
    y_pref <- unique(c(info$discrete_x, info$all))
    grp_pref <- c("Effectif (densite / comptage)" = "", stats::setNames(info$numeric, paste0("Moyenne de : ", info$numeric)))
    return(list(
      x_choices     = x_pref,
      y_choices     = y_pref,
      y_required    = TRUE,
      group_choices = grp_pref,
      helper_text   = "Axes X et Y : deux variables (categorielles ou numeriques). Couleur : comptage ou moyenne d'une variable numerique."
    ))
  }

  list(
    x_choices     = info$all,
    y_choices     = info$all,
    y_required    = FALSE,
    group_choices = group_choices,
    helper_text   = ""
  )
}

#' Genere un titre par defaut clair pour un graphique
#' @param chart_type character
#' @param x character
#' @param y character (optionnel)
#' @param group character (optionnel)
#' @return character
default_chart_title <- function(chart_type, x, y = NULL, group = NULL) {
  chart_type <- tolower(chart_type %||% "bar")
  has_y <- !is.null(y) && nzchar(y)
  has_g <- !is.null(group) && nzchar(group)
  g_txt <- if (has_g) paste0(" (par ", group, ")") else ""

  base <- switch(
    chart_type,
    bar     = if (has_y) paste("Moyenne de", y, "selon", x) else paste("Repartition de", x),
    pie     = if (has_y) paste("Part de", y, "par", x) else paste("Proportion des modalites de", x),
    hist    = paste("Distribution de", x),
    density = paste("Densite de", x),
    scatter = paste("Relation entre", x, "et", y),
    line    = paste("Evolution de", y, "selon", x),
    area    = paste("Evolution cumulee / aire de", y, "selon", x),
    box     = paste("Distribution de", y, "par", x),
    heatmap = paste("Carte thermique :", x, "vs", y),
    paste("Graphique de", x)
  )
  paste0(base, g_txt)
}

# ------------------------- PREPARATION DES DONNEES -------------------------

.format_num <- function(val) {
  if (length(val) == 0 || all(!is.finite(val))) return("NA")
  format(signif(val, 4), big.mark = " ", trim = TRUE, scientific = FALSE)
}

.truncate_top_levels <- function(vec, max_levels = 15, other_label = "Autres") {
  ch <- as.character(vec)
  ch[is.na(ch) | !nzchar(trimws(ch))] <- "(Manquant)"
  tab <- sort(table(ch), decreasing = TRUE)
  if (length(tab) <= max_levels) {
    return(list(values = factor(ch, levels = names(tab)), truncated = FALSE, total_levels = length(tab)))
  }
  keep <- names(tab)[seq_len(max_levels)]
  ch2 <- ifelse(ch %in% keep, ch, other_label)
  levels_ord <- c(keep, other_label)
  list(values = factor(ch2, levels = levels_ord), truncated = TRUE, total_levels = length(tab))
}

#' Valide et prepare exactement les donnees utilisees par le graphique
#' @param df data.frame
#' @param spec list(type, x, y, group, title, max_categories)
#' @return list(ok, message, data, spec, meta)
prepare_chart_data <- function(df, spec) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || ncol(df) == 0) {
    return(list(ok = FALSE, message = "Aucune donnee disponible pour tracer le graphique."))
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)
  type  <- tolower(spec$type %||% "bar")
  x_col <- spec$x %||% ""
  y_col <- spec$y %||% ""
  g_col <- spec$group %||% ""
  max_cat <- spec$max_categories %||% 15L

  if (!nzchar(x_col) || !(x_col %in% names(df))) {
    return(list(ok = FALSE, message = "Veuillez selectionner une colonne valide pour l'axe X."))
  }

  has_y <- nzchar(y_col) && (y_col %in% names(df))
  has_g <- nzchar(g_col) && (g_col %in% names(df))

  # Verification des types selon le graphique
  if (type %in% c("hist", "density")) {
    if (!is.numeric(df[[x_col]])) {
      return(list(ok = FALSE, message = paste0("'", x_col, "' doit etre numerique pour ce graphique.")))
    }
    y_col <- ""
    has_y <- FALSE
  } else if (type == "scatter") {
    if (!has_y) return(list(ok = FALSE, message = "Selectionnez une colonne numerique pour l'axe Y."))
    if (!is.numeric(df[[x_col]]) || !is.numeric(df[[y_col]])) {
      return(list(ok = FALSE, message = "Le nuage de points necessite deux variables numeriques (X et Y)."))
    }
  } else if (type %in% c("line", "area", "box")) {
    if (!has_y) return(list(ok = FALSE, message = "Selectionnez une colonne numerique pour l'axe Y."))
    if (!is.numeric(df[[y_col]])) {
      return(list(ok = FALSE, message = paste0("L'axe Y ('", y_col, "') doit etre numerique.")))
    }
  } else if (type %in% c("bar", "pie")) {
    if (has_y && !is.numeric(df[[y_col]])) {
      return(list(ok = FALSE, message = paste0("L'axe Y ('", y_col, "') doit etre numerique.")))
    }
    if (type == "pie") g_col <- ""
    has_g <- nzchar(g_col) && (g_col %in% names(df))
  } else if (type == "heatmap") {
    if (!has_y) return(list(ok = FALSE, message = "Selectionnez une colonne pour l'axe Y de la Heatmap."))
    if (has_g && !is.numeric(df[[g_col]])) {
      # Si group est categoriel sur heatmap, on ignore comme mesure numerique et on compte
      g_col <- ""
      has_g <- FALSE
    }
  } else {
    return(list(ok = FALSE, message = paste("Type de graphique non supporte :", type)))
  }

  n_total <- nrow(df)

  # Extraction et filtrage des lignes valides
  needed_cols <- unique(c(x_col, if (has_y) y_col, if (has_g) g_col))
  sub_df <- df[, needed_cols, drop = FALSE]

  valid <- rep(TRUE, nrow(sub_df))
  if (is.numeric(sub_df[[x_col]])) {
    valid <- valid & is.finite(sub_df[[x_col]])
  } else {
    valid <- valid & !is.na(sub_df[[x_col]])
  }
  if (has_y) {
    if (is.numeric(sub_df[[y_col]])) {
      valid <- valid & is.finite(sub_df[[y_col]])
    } else {
      valid <- valid & !is.na(sub_df[[y_col]])
    }
  }
  if (has_g) {
    if (is.numeric(sub_df[[g_col]])) {
      valid <- valid & is.finite(sub_df[[g_col]])
    } else {
      valid <- valid & !is.na(sub_df[[g_col]])
    }
  }

  clean_df <- sub_df[valid, , drop = FALSE]
  n_plotted <- nrow(clean_df)
  n_missing <- n_total - n_plotted

  if (n_plotted == 0) {
    return(list(ok = FALSE, message = "Aucune observation valide apres exclusion des valeurs manquantes."))
  }

  note <- character(0)
  if (n_missing > 0) {
    note <- c(note, sprintf("%d observation(s) avec valeurs manquantes exclue(s).", n_missing))
  }

  # Preparation specifique au type
  if (has_g && type != "heatmap") {
    grp_res <- .truncate_top_levels(clean_df[[g_col]], max_levels = 10L)
    clean_df[[g_col]] <- grp_res$values
    if (grp_res$truncated) {
      note <- c(note, sprintf("Groupement '%s' limite aux 10 principales modalites.", g_col))
    }
  }

  if (type == "bar") {
    x_tr <- .truncate_top_levels(clean_df[[x_col]], max_levels = max_cat)
    clean_df[[x_col]] <- x_tr$values
    if (x_tr$truncated) {
      note <- c(note, sprintf("'%s' affiche les %d principales modalites sur %d.", x_col, max_cat, x_tr$total_levels))
    }
  } else if (type == "pie") {
    x_tr <- .truncate_top_levels(clean_df[[x_col]], max_levels = 8L)
    clean_df[[x_col]] <- x_tr$values
    if (x_tr$truncated) {
      note <- c(note, sprintf("Camembert limite aux 8 principales modalites sur %d (le reste regroupe dans 'Autres').", x_tr$total_levels))
    }
    if (has_y && any(clean_df[[y_col]] < 0, na.rm = TRUE)) {
      return(list(ok = FALSE, message = "Le graphique circulaire (Pie Chart) requiert des valeurs Y positives ou nulles."))
    }
  } else if (type == "box") {
    x_tr <- .truncate_top_levels(clean_df[[x_col]], max_levels = 12L)
    clean_df[[x_col]] <- x_tr$values
    if (x_tr$truncated) {
      note <- c(note, sprintf("Boxplot limite aux 12 principales categories sur %d.", x_tr$total_levels))
    }
  } else if (type %in% c("line", "area")) {
    # Si X est textuel avec trop de modalites, avertir ou ordonner proprement
    if (!is.numeric(clean_df[[x_col]]) && !inherits(clean_df[[x_col]], c("Date", "POSIXt"))) {
      ux <- unique(as.character(clean_df[[x_col]]))
      if (length(ux) > 30) {
        x_tr <- .truncate_top_levels(clean_df[[x_col]], max_levels = 20L)
        clean_df[[x_col]] <- x_tr$values
        note <- c(note, sprintf("Axe X categoriel limite a 20 modalites sur %d.", length(ux)))
      } else {
        clean_df[[x_col]] <- factor(clean_df[[x_col]], levels = ux)
      }
    }
  } else if (type == "heatmap") {
    both_numeric <- is.numeric(clean_df[[x_col]]) && is.numeric(clean_df[[y_col]])
    if (!both_numeric) {
      if (!is.numeric(clean_df[[x_col]])) {
        x_tr <- .truncate_top_levels(clean_df[[x_col]], max_levels = 12L)
        clean_df[[x_col]] <- x_tr$values
        if (x_tr$truncated) note <- c(note, sprintf("'%s' limite aux 12 principales modalites.", x_col))
      } else {
        clean_df[[x_col]] <- factor(clean_df[[x_col]])
      }
      if (!is.numeric(clean_df[[y_col]])) {
        y_tr <- .truncate_top_levels(clean_df[[y_col]], max_levels = 12L)
        clean_df[[y_col]] <- y_tr$values
        if (y_tr$truncated) note <- c(note, sprintf("'%s' limite aux 12 principales modalites.", y_col))
      } else {
        clean_df[[y_col]] <- factor(clean_df[[y_col]])
      }
    }
  }

  title <- spec$title %||% default_chart_title(type, x_col, if (has_y) y_col else NULL, if (has_g) g_col else NULL)

  list(
    ok      = TRUE,
    message = NULL,
    data    = clean_df,
    spec    = list(
      type  = type,
      x     = x_col,
      y     = if (has_y) y_col else "",
      group = if (has_g) g_col else "",
      title = title
    ),
    meta    = list(
      n_total   = n_total,
      n_plotted = n_plotted,
      n_missing = n_missing,
      note      = paste(note, collapse = " ")
    )
  )
}

# ------------------------- GENERATION DU GRAPHIQUE -------------------------

.datalab_theme <- function(base_size = 12, rotate_x = FALSE) {
  th <- ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", color = "#142b4a", size = base_size + 2, margin = ggplot2::margin(b = 4)),
      plot.subtitle    = ggplot2::element_text(color = "#475569", size = base_size - 1.5, margin = ggplot2::margin(b = 10)),
      plot.caption     = ggplot2::element_text(color = "#64748b", size = base_size - 3, hjust = 0, margin = ggplot2::margin(t = 8)),
      axis.title       = ggplot2::element_text(face = "bold", color = "#17365d"),
      axis.text        = ggplot2::element_text(color = "#334155"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#e2e8f0", linewidth = 0.4),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_text(face = "bold", color = "#17365d"),
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
  if (rotate_x) {
    th <- th + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }
  th
}

.palette_values <- function(n) {
  if (n <= length(DATALAB_PALETTE)) {
    DATALAB_PALETTE[seq_len(n)]
  } else {
    grDevices::colorRampPalette(DATALAB_PALETTE)(n)
  }
}

#' Construit l'objet ggplot2 haute qualite a partir des donnees et de la configuration
#' @param df data.frame
#' @param spec list(type, x, y, group, title)
#' @param base_size numeric (12 pour UI, 13 pour export HD)
#' @return ggplot object
build_chart_plot <- function(df, spec, base_size = 12) {
  prep <- prepare_chart_data(df, spec)
  if (!isTRUE(prep$ok)) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0.5, y = 0.5, label = prep$message,
                          size = 4.5, color = "#b3261e", fontface = "bold") +
        ggplot2::theme_void()
    )
  }

  d <- prep$data
  s <- prep$spec
  m <- prep$meta

  has_y <- nzchar(s$y)
  has_g <- nzchar(s$group)

  sub_txt <- sprintf("n = %s observations valides%s",
                     format(m$n_plotted, big.mark = " "),
                     if (nzchar(m$note)) paste0(" | ", m$note) else "")

  rotate_x <- !is.numeric(d[[s$x]]) && !inherits(d[[s$x]], c("Date", "POSIXt"))
  p <- NULL

  if (s$type == "bar") {
    if (!has_y) {
      if (has_g) {
        agg <- d |>
          dplyr::count(.data[[s$x]], .data[[s$group]], name = "valeur")
        n_g <- length(unique(agg[[s$group]]))
        p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, fill = .data[[s$group]])) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.72) +
          ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
          ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = "Effectif", fill = s$group)
      } else {
        agg <- d |>
          dplyr::count(.data[[s$x]], name = "valeur")
        p <- ggplot2::ggplot(agg, ggplot2::aes(x = stats::reorder(.data[[s$x]], -valeur), y = valeur)) +
          ggplot2::geom_col(fill = "#2878bd", width = 0.72) +
          ggplot2::geom_text(ggplot2::aes(label = valeur), vjust = -0.35, size = 3.4, color = "#17365d") +
          ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
          ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = "Effectif")
      }
    } else {
      if (has_g) {
        agg <- d |>
          dplyr::group_by(.data[[s$x]], .data[[s$group]]) |>
          dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
        n_g <- length(unique(agg[[s$group]]))
        p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, fill = .data[[s$group]])) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.72) +
          ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
          ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = paste("Moyenne de", s$y), fill = s$group)
      } else {
        agg <- d |>
          dplyr::group_by(.data[[s$x]]) |>
          dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
        p <- ggplot2::ggplot(agg, ggplot2::aes(x = stats::reorder(.data[[s$x]], -valeur), y = valeur)) +
          ggplot2::geom_col(fill = "#17365d", width = 0.72) +
          ggplot2::geom_text(ggplot2::aes(label = .format_num(valeur)), vjust = -0.35, size = 3.3, color = "#17365d") +
          ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
          ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = paste("Moyenne de", s$y))
      }
    }
  } else if (s$type == "hist") {
    if (has_g) {
      n_g <- length(unique(d[[s$group]]))
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], fill = .data[[s$group]])) +
        ggplot2::geom_histogram(bins = 28, position = "identity", alpha = 0.55, color = "white") +
        ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = "Frequence", fill = s$group)
    } else {
      med <- stats::median(d[[s$x]], na.rm = TRUE)
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]])) +
        ggplot2::geom_histogram(bins = 28, fill = "#2878bd", color = "white", alpha = 0.9) +
        ggplot2::geom_vline(xintercept = med, color = "#d97706", linetype = "dashed", linewidth = 0.9) +
        ggplot2::labs(title = s$title, subtitle = paste0(sub_txt, " | Ligne pointillee : mediane"),
                      x = s$x, y = "Frequence")
    }
  } else if (s$type == "density") {
    if (has_g) {
      n_g <- length(unique(d[[s$group]]))
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], fill = .data[[s$group]], color = .data[[s$group]])) +
        ggplot2::geom_density(alpha = 0.35, linewidth = 0.9) +
        ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
        ggplot2::scale_color_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = "Densite", fill = s$group, color = s$group)
    } else {
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]])) +
        ggplot2::geom_density(fill = "#2878bd", color = "#17365d", alpha = 0.4, linewidth = 1) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = "Densite")
    }
  } else if (s$type == "scatter") {
    if (has_g) {
      n_g <- length(unique(d[[s$group]]))
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]], color = .data[[s$group]])) +
        ggplot2::geom_point(alpha = 0.72, size = 2.2) +
        ggplot2::scale_color_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, color = s$group)
    } else {
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]])) +
        ggplot2::geom_point(color = "#2878bd", alpha = 0.68, size = 2.2) +
        ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#d97706", fill = "#fde68a", linewidth = 0.9) +
        ggplot2::labs(title = s$title, subtitle = paste0(sub_txt, " | Droite : tendance lineaire"),
                      x = s$x, y = s$y)
    }
  } else if (s$type == "line") {
    if (has_g) {
      agg <- d |>
        dplyr::group_by(.data[[s$x]], .data[[s$group]]) |>
        dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
      agg <- agg[order(agg[[s$x]]), , drop = FALSE]
      n_g <- length(unique(agg[[s$group]]))
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, color = .data[[s$group]], group = .data[[s$group]])) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::geom_point(size = 2) +
        ggplot2::scale_color_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, color = s$group)
    } else {
      agg <- d |>
        dplyr::group_by(.data[[s$x]]) |>
        dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
      agg <- agg[order(agg[[s$x]]), , drop = FALSE]
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, group = 1)) +
        ggplot2::geom_line(color = "#17365d", linewidth = 1.1) +
        ggplot2::geom_point(color = "#2878bd", size = 2.3) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y)
    }
  } else if (s$type == "area") {
    if (has_g) {
      agg <- d |>
        dplyr::group_by(.data[[s$x]], .data[[s$group]]) |>
        dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
      agg <- agg[order(agg[[s$x]]), , drop = FALSE]
      n_g <- length(unique(agg[[s$group]]))
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, fill = .data[[s$group]], color = .data[[s$group]], group = .data[[s$group]])) +
        ggplot2::geom_area(alpha = 0.35, position = "identity") +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
        ggplot2::scale_color_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, fill = s$group, color = s$group)
    } else {
      agg <- d |>
        dplyr::group_by(.data[[s$x]]) |>
        dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
      agg <- agg[order(agg[[s$x]]), , drop = FALSE]
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = valeur, group = 1)) +
        ggplot2::geom_area(fill = "#2878bd", alpha = 0.30) +
        ggplot2::geom_line(color = "#17365d", linewidth = 1.1) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y)
    }
  } else if (s$type == "box") {
    if (has_g) {
      n_g <- length(unique(d[[s$group]]))
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]], fill = .data[[s$group]])) +
        ggplot2::geom_boxplot(alpha = 0.80, outlier.alpha = 0.5) +
        ggplot2::scale_fill_manual(values = .palette_values(n_g)) +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, fill = s$group)
    } else {
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]])) +
        ggplot2::geom_boxplot(fill = "#4f86c6", color = "#17365d", alpha = 0.78, outlier.color = "#d97706") +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y)
    }
  } else if (s$type == "pie") {
    if (!has_y) {
      agg <- d |>
        dplyr::count(.data[[s$x]], name = "valeur")
    } else {
      agg <- d |>
        dplyr::group_by(.data[[s$x]]) |>
        dplyr::summarise(valeur = sum(.data[[s$y]], na.rm = TRUE), .groups = "drop")
    }
    agg <- agg[order(agg$valeur, decreasing = TRUE), , drop = FALSE]
    tot <- sum(agg$valeur)
    agg$pct <- if (tot > 0) round(100 * agg$valeur / tot, 1) else 0
    agg$lbl <- ifelse(agg$pct >= 4, paste0(agg$pct, "%"), "")
    n_c <- nrow(agg)
    p <- ggplot2::ggplot(agg, ggplot2::aes(x = "", y = valeur, fill = .data[[s$x]])) +
      ggplot2::geom_col(width = 1, color = "white", linewidth = 0.6) +
      ggplot2::coord_polar(theta = "y") +
      ggplot2::geom_text(ggplot2::aes(label = lbl),
                         position = ggplot2::position_stack(vjust = 0.5),
                         color = "white", fontface = "bold", size = 3.5) +
      ggplot2::scale_fill_manual(values = .palette_values(n_c)) +
      ggplot2::labs(title = s$title, subtitle = sub_txt, fill = s$x) +
      .datalab_theme(base_size = base_size, rotate_x = FALSE) +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text  = ggplot2::element_blank(),
        panel.grid = ggplot2::element_blank()
      )
    return(p)
  } else if (s$type == "heatmap") {
    both_num <- is.numeric(d[[s$x]]) && is.numeric(d[[s$y]])
    if (both_num && !has_g) {
      p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]])) +
        ggplot2::geom_bin2d(bins = 20) +
        ggplot2::scale_fill_gradient(low = "#eaf1f9", high = "#142b4a") +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, fill = "Effectif")
    } else {
      if (has_g) {
        agg <- d |>
          dplyr::group_by(.data[[s$x]], .data[[s$y]]) |>
          dplyr::summarise(val = mean(.data[[s$group]], na.rm = TRUE), .groups = "drop")
        fill_lbl <- paste("Moy.", s$group)
      } else {
        agg <- d |>
          dplyr::count(.data[[s$x]], .data[[s$y]], name = "val")
        fill_lbl <- "Effectif"
      }
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .data[[s$x]], y = .data[[s$y]], fill = val)) +
        ggplot2::geom_tile(color = "white", linewidth = 0.5) +
        ggplot2::geom_text(ggplot2::aes(label = .format_num(val)), size = 3, color = "#0f172a") +
        ggplot2::scale_fill_gradient(low = "#eaf1f9", high = "#2878bd") +
        ggplot2::labs(title = s$title, subtitle = sub_txt, x = s$x, y = s$y, fill = fill_lbl)
    }
  }

  p + .datalab_theme(base_size = base_size, rotate_x = rotate_x)
}

# ------------------------- EXTRACTION DES STATISTIQUES EXACTES -------------------------

#' Extrait uniquement les statistiques chiffrees des donnees tracees sur le graphique
#' (Aucune donnee brute n'est envoyee a Gemini)
#' @param df data.frame
#' @param spec list(type, x, y, group, title)
#' @return list avec summary_lines, metrics, ok
extract_chart_stats <- function(df, spec) {
  prep <- prepare_chart_data(df, spec)
  if (!isTRUE(prep$ok)) {
    return(list(ok = FALSE, message = prep$message, lines = character(0)))
  }

  d <- prep$data
  s <- prep$spec
  m <- prep$meta
  has_y <- nzchar(s$y)
  has_g <- nzchar(s$group)

  lines <- c(
    sprintf("Titre du graphique : %s", s$title),
    sprintf("Type de graphique : %s", s$type),
    sprintf("Variable X : %s (type : %s)", s$x, class(df[[s$x]])[1]),
    if (has_y) sprintf("Variable Y : %s (type : %s)", s$y, class(df[[s$y]])[1]) else "Variable Y : Effectif / Frequence (calcul automatique)",
    if (has_g) sprintf("Variable de groupement/couleur : %s", s$group) else "Variable de groupement : aucune",
    sprintf("Observations totales dans le fichier : %d", m$n_total),
    sprintf("Observations valides utilisees sur ce graphique : %d (exclues car NA/invalides : %d, soit %.1f%%)",
            m$n_plotted, m$n_missing, 100 * m$n_missing / max(1, m$n_total))
  )
  if (nzchar(m$note)) {
    lines <- c(lines, paste("Note d'affichage :", m$note))
  }

  if (s$type %in% c("hist", "density")) {
    v <- d[[s$x]]
    q <- stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
    iqr <- q[3] - q[1]
    n_out <- if (iqr > 0) sum(v < q[1] - 1.5 * iqr | v > q[3] + 1.5 * iqr) else 0L
    mean_v <- mean(v)
    sd_v <- stats::sd(v)
    asym <- if (!is.na(sd_v) && sd_v > 0) {
      if (mean_v > q[2] + 0.15 * sd_v) "asymetrie positive (tiree vers les grandes valeurs)"
      else if (mean_v < q[2] - 0.15 * sd_v) "asymetrie negative (tiree vers les petites valeurs)"
      else "distribution approximativement symetrique"
    } else "dispersion nulle"

    h <- graphics::hist(v, breaks = 20, plot = FALSE)
    best_idx <- which.max(h$counts)
    modal_range <- sprintf("[%s ; %s] (%d obs.)",
                           .format_num(h$breaks[best_idx]),
                           .format_num(h$breaks[best_idx + 1]),
                           h$counts[best_idx])

    lines <- c(
      lines,
      "",
      "STATISTIQUES DE DISTRIBUTION :",
      sprintf("- Minimum : %s | Maximum : %s", .format_num(min(v)), .format_num(max(v))),
      sprintf("- Q1 : %s | Mediane : %s | Moyenne : %s | Q3 : %s",
              .format_num(q[1]), .format_num(q[2]), .format_num(mean_v), .format_num(q[3])),
      sprintf("- Ecart-type : %s | Ecart interquartile (IQR) : %s", .format_num(sd_v), .format_num(iqr)),
      sprintf("- Forme : %s | Classe modale : %s", asym, modal_range),
      sprintf("- Valeurs atypiques (regle 1.5*IQR) : %d (%.1f%%)", n_out, 100 * n_out / length(v))
    )
    if (has_g) {
      grp_stats <- d |>
        dplyr::group_by(.data[[s$group]]) |>
        dplyr::summarise(
          n = dplyr::n(),
          moy = mean(.data[[s$x]]),
          med = stats::median(.data[[s$x]]),
          sd = stats::sd(.data[[s$x]]),
          .groups = "drop"
        )
      lines <- c(lines, "", "COMPARAISON PAR GROUPE :")
      for (i in seq_len(nrow(grp_stats))) {
        lines <- c(lines, sprintf("- %s (n=%d) : moyenne=%s, mediane=%s, ecart-type=%s",
                                  as.character(grp_stats[[1]][i]), grp_stats$n[i],
                                  .format_num(grp_stats$moy[i]), .format_num(grp_stats$med[i]),
                                  .format_num(grp_stats$sd[i])))
      }
    }
  } else if (s$type %in% c("bar", "pie")) {
    if (!has_y) {
      agg <- d |>
        dplyr::count(.data[[s$x]], name = "valeur")
      metric_lbl <- "effectif"
    } else if (s$type == "pie") {
      agg <- d |>
        dplyr::group_by(.data[[s$x]]) |>
        dplyr::summarise(valeur = sum(.data[[s$y]], na.rm = TRUE), .groups = "drop")
      metric_lbl <- paste("somme de", s$y)
    } else {
      agg <- d |>
        dplyr::group_by(.data[[s$x]]) |>
        dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), n = dplyr::n(), .groups = "drop")
      metric_lbl <- paste("moyenne de", s$y)
    }
    agg <- agg[order(agg$valeur, decreasing = TRUE), , drop = FALSE]
    tot <- sum(agg$valeur, na.rm = TRUE)
    lines <- c(lines, "", sprintf("CLASSEMENT DES MODALITES (%s) :", metric_lbl))
    for (i in seq_len(min(15, nrow(agg)))) {
      pct_txt <- if (!has_y || s$type == "pie") {
        sprintf(" (%.1f%%)", if (tot > 0) 100 * agg$valeur[i] / tot else 0)
      } else {
        sprintf(" (n=%d)", agg$n[i])
      }
      lines <- c(lines, sprintf("- %s : %s%s", as.character(agg[[1]][i]), .format_num(agg$valeur[i]), pct_txt))
    }
    if (nrow(agg) >= 2 && agg$valeur[nrow(agg)] > 0) {
      ratio <- agg$valeur[1] / agg$valeur[nrow(agg)]
      lines <- c(lines, sprintf("- Ecart max/min entre modalites : facteur %.2f", ratio))
    }
  } else if (s$type == "scatter") {
    vx <- d[[s$x]]
    vy <- d[[s$y]]
    r_pearson  <- suppressWarnings(stats::cor(vx, vy, method = "pearson"))
    r_spearman <- suppressWarnings(stats::cor(vx, vy, method = "spearman"))
    fit_info <- if (length(vx) >= 3 && length(unique(vx)) >= 2) {
      fit <- stats::lm(vy ~ vx)
      sm <- summary(fit)
      cf <- stats::coef(sm)
      res_z <- as.numeric(scale(stats::residuals(fit)))
      n_out <- sum(abs(res_z) > 2.5, na.rm = TRUE)
      list(
        slope = cf[2, 1],
        intercept = cf[1, 1],
        r2 = sm$r.squared,
        p = if (nrow(cf) >= 2) cf[2, 4] else NA_real_,
        n_out = n_out
      )
    } else NULL

    lines <- c(
      lines,
      "",
      "STATISTIQUES BIVARIEES :",
      sprintf("- %s : min=%s, mediane=%s, moyenne=%s, max=%s",
              s$x, .format_num(min(vx)), .format_num(stats::median(vx)), .format_num(mean(vx)), .format_num(max(vx))),
      sprintf("- %s : min=%s, mediane=%s, moyenne=%s, max=%s",
              s$y, .format_num(min(vy)), .format_num(stats::median(vy)), .format_num(mean(vy)), .format_num(max(vy))),
      sprintf("- Correlation Pearson r = %.3f | Spearman rho = %.3f", r_pearson, r_spearman)
    )
    if (!is.null(fit_info)) {
      lines <- c(
        lines,
        sprintf("- Regression lineaire : pente = %s, R2 = %.3f, p-value = %.3g",
                .format_num(fit_info$slope), fit_info$r2, fit_info$p),
        sprintf("- Points atypiques (|residu std| > 2.5) : %d", fit_info$n_out)
      )
    }
    if (has_g) {
      grp_s <- d |>
        dplyr::group_by(.data[[s$group]]) |>
        dplyr::summarise(
          n = dplyr::n(),
          mean_x = mean(.data[[s$x]]),
          mean_y = mean(.data[[s$y]]),
          .groups = "drop"
        )
      lines <- c(lines, "", "MOYENNES PAR GROUPE :")
      for (i in seq_len(nrow(grp_s))) {
        lines <- c(lines, sprintf("- %s (n=%d) : moy(%s)=%s, moy(%s)=%s",
                                  as.character(grp_s[[1]][i]), grp_s$n[i],
                                  s$x, .format_num(grp_s$mean_x[i]),
                                  s$y, .format_num(grp_s$mean_y[i])))
      }
    }
  } else if (s$type %in% c("line", "area")) {
    agg <- d |>
      dplyr::group_by(.data[[s$x]]) |>
      dplyr::summarise(valeur = mean(.data[[s$y]], na.rm = TRUE), .groups = "drop")
    agg <- agg[order(agg[[s$x]]), , drop = FALSE]
    v_start <- agg$valeur[1]
    v_end   <- agg$valeur[nrow(agg)]
    idx_min <- which.min(agg$valeur)
    idx_max <- which.max(agg$valeur)
    pct_chg <- if (is.finite(v_start) && v_start != 0) 100 * (v_end - v_start) / abs(v_start) else NA_real_

    t_idx <- seq_len(nrow(agg))
    trend_txt <- "insuffisant pour tendance lineaire"
    if (nrow(agg) >= 3) {
      fit <- stats::lm(agg$valeur ~ t_idx)
      cf <- stats::coef(summary(fit))
      slope <- cf[2, 1]
      pval <- cf[2, 4]
      trend_txt <- sprintf("pente = %s par palier (p-value = %.3g, R2 = %.3f)",
                           .format_num(slope), pval, summary(fit)$r.squared)
    }

    lines <- c(
      lines,
      "",
      "STATISTIQUES D'EVOLUTION :",
      sprintf("- Nombre de points/paliers traces : %d", nrow(agg)),
      sprintf("- Premiere valeur (%s=%s) : %s | Derniere valeur (%s=%s) : %s",
              s$x, as.character(agg[[1]][1]), .format_num(v_start),
              s$x, as.character(agg[[1]][nrow(agg)]), .format_num(v_end)),
      if (is.finite(pct_chg)) sprintf("- Variation globale debut -> fin : %+.1f%%", pct_chg) else "- Variation relative : non calculable (depart = 0)",
      sprintf("- Point minimum : %s (a %s=%s)", .format_num(agg$valeur[idx_min]), s$x, as.character(agg[[1]][idx_min])),
      sprintf("- Point maximum : %s (a %s=%s)", .format_num(agg$valeur[idx_max]), s$x, as.character(agg[[1]][idx_max])),
      sprintf("- Tendance lineaire globale : %s", trend_txt)
    )
  } else if (s$type == "box") {
    grp_col_name <- s$x
    bx <- d |>
      dplyr::group_by(.data[[grp_col_name]]) |>
      dplyr::summarise(
        n   = dplyr::n(),
        min = min(.data[[s$y]], na.rm = TRUE),
        q1  = stats::quantile(.data[[s$y]], 0.25, names = FALSE, na.rm = TRUE),
        med = stats::median(.data[[s$y]], na.rm = TRUE),
        moy = mean(.data[[s$y]], na.rm = TRUE),
        q3  = stats::quantile(.data[[s$y]], 0.75, names = FALSE, na.rm = TRUE),
        max = max(.data[[s$y]], na.rm = TRUE),
        .groups = "drop"
      )
    bx <- bx[order(bx$med, decreasing = TRUE), , drop = FALSE]
    lines <- c(lines, "", sprintf("STATISTIQUES DES BOITES (%s par %s) :", s$y, s$x))
    for (i in seq_len(nrow(bx))) {
      iqr <- bx$q3[i] - bx$q1[i]
      vals_g <- d[[s$y]][d[[grp_col_name]] == bx[[1]][i]]
      n_out <- if (iqr > 0) sum(vals_g < bx$q1[i] - 1.5 * iqr | vals_g > bx$q3[i] + 1.5 * iqr) else 0L
      lines <- c(lines, sprintf(
        "- %s (n=%d) : min=%s, Q1=%s, mediane=%s, moy=%s, Q3=%s, max=%s, IQR=%s, outliers=%d",
        as.character(bx[[1]][i]), bx$n[i],
        .format_num(bx$min[i]), .format_num(bx$q1[i]), .format_num(bx$med[i]),
        .format_num(bx$moy[i]), .format_num(bx$q3[i]), .format_num(bx$max[i]),
        .format_num(iqr), n_out
      ))
    }
  } else if (s$type == "heatmap") {
    both_num <- is.numeric(d[[s$x]]) && is.numeric(d[[s$y]])
    if (both_num && !has_g) {
      r_val <- suppressWarnings(stats::cor(d[[s$x]], d[[s$y]]))
      lines <- c(
        lines,
        "",
        "STATISTIQUES CARTE THERMIQUE 2D :",
        sprintf("- %s : [%s ; %s] | %s : [%s ; %s]",
                s$x, .format_num(min(d[[s$x]])), .format_num(max(d[[s$x]])),
                s$y, .format_num(min(d[[s$y]])), .format_num(max(d[[s$y]]))),
        sprintf("- Correlation lineaire r = %.3f", r_val)
      )
    } else {
      if (has_g) {
        agg <- d |>
          dplyr::group_by(.data[[s$x]], .data[[s$y]]) |>
          dplyr::summarise(val = mean(.data[[s$group]], na.rm = TRUE), n = dplyr::n(), .groups = "drop")
        lbl <- paste("Moyenne de", s$group)
      } else {
        agg <- d |>
          dplyr::count(.data[[s$x]], .data[[s$y]], name = "val")
        lbl <- "Effectif"
      }
      agg <- agg[order(agg$val, decreasing = TRUE), , drop = FALSE]
      lines <- c(lines, "", sprintf("CELLULES CARTE THERMIQUE (%s) :", lbl))
      top_k <- utils::head(agg, 5)
      bot_k <- utils::tail(agg, 3)
      lines <- c(lines, "Top combinaisons :")
      for (i in seq_len(nrow(top_k))) {
        lines <- c(lines, sprintf("- (%s, %s) : %s", as.character(top_k[[1]][i]), as.character(top_k[[2]][i]), .format_num(top_k$val[i])))
      }
      lines <- c(lines, "Plus faibles combinaisons :")
      for (i in seq_len(nrow(bot_k))) {
        lines <- c(lines, sprintf("- (%s, %s) : %s", as.character(bot_k[[1]][i]), as.character(bot_k[[2]][i]), .format_num(bot_k$val[i])))
      }
    }
  }

  list(
    ok    = TRUE,
    spec  = s,
    meta  = m,
    lines = lines,
    text  = paste(lines, collapse = "\n")
  )
}
