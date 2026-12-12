# =====================================================================
# DATALAB INTELLIGENCE - EXPLAINABLE AI ENGINE
# Explications intelligentes (Google Gemini) pour :
#   1. Graphiques (Visualisation & Rapport Automatique)
#   2. Smart Recommendations (AI Consultant)
#   3. Syntheses Executif & Conclusion (Rapport Automatique)
# Principes : zero donnee brute envoyee a l'API, zero statistique inventee,
# distinction correlation/causalite, gestion claire cle API absente/erreur.
# Packages requis : httr2, jsonlite, shiny
# =====================================================================

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || is.na(a[1]) || !nzchar(as.character(a[1]))) b else a
}

DEFAULT_GEMINI_MODEL <- "gemini-3.5-flash-lite"

# ------------------------- GESTION CLE API & APPEL GEMINI -------------------------

#' Resout la cle API Gemini depuis l'argument utilisateur ou .Renviron
#' @param user_key character ou NULL
#' @return character (chaine vide si absente)
resolve_gemini_key <- function(user_key = NULL) {
  k <- trimws(as.character(user_key %||% ""))
  if (nzchar(k)) return(k)
  trimws(Sys.getenv("GEMINI_API_KEY", unset = ""))
}

#' Appel securise a Google Gemini (reutilise call_gemini si disponible)
#' @return list(ok = logical, text = character, error = character)
call_gemini_safe <- function(api_key, model = DEFAULT_GEMINI_MODEL, system_prompt, user_prompt, max_tokens = 3500) {
  key <- resolve_gemini_key(api_key)
  if (!nzchar(key)) {
    return(list(
      ok    = FALSE,
      text  = NULL,
      error = "Cle API Google Gemini absente. Definissez GEMINI_API_KEY ou saisissez votre cle dans les options."
    ))
  }

  model <- trimws(as.character(model %||% DEFAULT_GEMINI_MODEL))
  if (!nzchar(model)) model <- DEFAULT_GEMINI_MODEL

  tryCatch({
    txt <- if (exists("call_gemini", mode = "function")) {
      call_gemini(api_key = key, model = model, system = system_prompt, user = user_prompt, max_tokens = max_tokens)
    } else {
      url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model, ":generateContent")
      req <- httr2::request(url) |>
        httr2::req_headers(`x-goog-api-key` = key) |>
        httr2::req_body_json(list(
          system_instruction = list(parts = list(list(text = system_prompt))),
          contents = list(list(role = "user", parts = list(list(text = user_prompt)))),
          generationConfig = list(maxOutputTokens = max_tokens, temperature = 0.35)
        )) |>
        httr2::req_timeout(120) |>
        httr2::req_error(is_error = function(resp) FALSE)

      resp <- httr2::req_perform(req)
      status <- httr2::resp_status(resp)
      body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
      if (status != 200) {
        msg <- body$error$message %||% paste("Erreur HTTP", status)
        stop(msg, call. = FALSE)
      }
      cand <- body$candidates
      if (is.null(cand) || length(cand) == 0) {
        reason <- body$promptFeedback$blockReason %||% "inconnue"
        stop(paste0("Reponse vide ou bloquee par Gemini (", reason, ")."), call. = FALSE)
      }
      parts <- cand[[1]]$content$parts
      texts <- vapply(parts, function(p) if (is.null(p$text)) "" else p$text, character(1))
      out <- paste(texts, collapse = "\n")
      if (!nzchar(trimws(out))) stop("Gemini a renvoye une reponse vide.", call. = FALSE)
      out
    }

    list(ok = TRUE, text = txt, error = NULL)
  }, error = function(e) {
    list(
      ok    = FALSE,
      text  = NULL,
      error = paste("Echec de l'appel Google Gemini :", conditionMessage(e))
    )
  })
}

.extract_json_block <- function(txt) {
  if (is.null(txt) || !nzchar(txt)) return(NULL)
  cleaned <- trimws(txt)
  # Retire les fences ```json ... ``` eventuelles
  cleaned <- sub("^```[a-zA-Z]*\\s*", "", cleaned)
  cleaned <- sub("\\s*```$", "", cleaned)
  parsed <- tryCatch(jsonlite::fromJSON(cleaned, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.null(parsed)) return(parsed)

  # Tente d'extraire le premier objet/tableau JSON trouve dans la chaine
  m_obj <- regmatches(cleaned, regexpr("\\{[\\s\\S]*\\}", cleaned, perl = TRUE))
  if (length(m_obj) == 1 && nzchar(m_obj)) {
    parsed <- tryCatch(jsonlite::fromJSON(m_obj, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(parsed)) return(parsed)
  }
  m_arr <- regmatches(cleaned, regexpr("\\[[\\s\\S]*\\]", cleaned, perl = TRUE))
  if (length(m_arr) == 1 && nzchar(m_arr)) {
    parsed <- tryCatch(jsonlite::fromJSON(m_arr, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(parsed)) return(parsed)
  }
  NULL
}

# ------------------------- 1. EXPLAINABLE AI : GRAPHIQUES -------------------------

.chart_fallback_explanation <- function(stats_res) {
  s <- stats_res$spec
  m <- stats_res$meta
  has_y <- nzchar(s$y)
  has_g <- nzchar(s$group)

  type_label <- switch(
    s$type,
    bar     = "Diagramme en barres",
    line    = "Courbe d'evolution",
    scatter = "Nuage de points",
    hist    = "Histogramme",
    box     = "Boite a moustaches (Boxplot)",
    pie     = "Diagramme circulaire (Pie Chart)",
    area    = "Graphique en aires",
    heatmap = "Carte thermique (Heatmap)",
    density = "Courbe de densite",
    s$type
  )

  stat_bullets <- paste(stats_res$lines[-(1:min(7, length(stats_res$lines)))], collapse = "\n")
  if (!nzchar(trimws(stat_bullets))) {
    stat_bullets <- paste(stats_res$lines, collapse = "\n")
  }

  list(
    titre_objectif = sprintf(
      "%s (%s) : analyser %s%s%s.",
      s$title, type_label, s$x,
      if (has_y) paste(" en relation avec", s$y) else "",
      if (has_g) paste(" selon les groupes de", s$group) else ""
    ),
    explication_simple = sprintf(
      "Ce graphique de type '%s' repose sur %d observations valides (sur %d lignes au total, %d exclues pour valeurs manquantes). L'axe X represente '%s'%s.",
      type_label, m$n_plotted, m$n_total, m$n_missing, s$x,
      if (has_y) paste0(" et l'axe Y represente '", s$y, "'") else " et la hauteur indique la frequence ou l'effectif"
    ),
    observations = stat_bullets,
    tendances = if (s$type %in% c("scatter", "line", "area")) {
      "Consultez les indicateurs de correlation, pente ou variation debut-fin ci-dessus pour quantifier la direction generale."
    } else {
      "Les tendances directionnelles ne s'appliquent directement qu'aux series ordonnees ou bivariees ; examinez ici la concentration et les ecarts entre modalites ou classes."
    },
    comparaisons = if (has_g || s$type %in% c("bar", "pie", "box", "heatmap")) {
      "Comparez les ecarts de niveau, de mediane ou de part (%) entre les categories ou groupes affiches dans le resume statistique."
    } else {
      "Aucune variable de comparaison categorielle n'a ete appliquee sur ce graphique."
    },
    anomalies = "Verifiez les valeurs atypiques (regle 1.5*IQR ou residus > 2.5) et les modalites tres minoritaires mentionnees dans le bloc statistique.",
    conclusion = sprintf(
      "Synthese descriptive basee sur %d observations valides de '%s'%s. Aucune conclusion causale ne peut etre deduite d'une seule visualisation descriptive.",
      m$n_plotted, s$x, if (has_y) paste(" et", s$y) else ""
    ),
    recommandations = if (m$n_missing > 0) {
      sprintf("Verifier l'origine des %d observations manquantes/exclues avant toute prise de decision.", m$n_missing)
    } else {
      "Croiser ce constat avec d'autres variables explicatives ou segments metier avant de conclure."
    },
    limites = paste(
      "Analyse purement descriptive : une association visuelle ou une correlation n'implique pas une causalite.",
      if (m$n_missing > 0) sprintf("%d ligne(s) manquante(s) exclue(s).", m$n_missing) else "",
      if (nzchar(m$note)) m$note else ""
    )
  )
}

#' Genere une interpretation Explainable AI a 8 sections pour un graphique donne
#' @param df data.frame courant
#' @param spec list(type, x, y, group, title)
#' @param api_key character ou NULL
#' @param model character
#' @return list(ok, used_ai, api_message, stats_text, sections)
explain_chart_with_ai <- function(df, spec, api_key = NULL, model = DEFAULT_GEMINI_MODEL) {
  stats_res <- extract_chart_stats(df, spec)
  if (!isTRUE(stats_res$ok)) {
    return(list(
      ok          = FALSE,
      used_ai     = FALSE,
      api_message = stats_res$message,
      stats_text  = "",
      sections    = NULL
    ))
  }

  system_prompt <- paste(
    "Tu es un data analyst senior specialise en Explainable AI (IA explicable) pour l'application SaaS DataLab Intelligence.",
    "On te fournit UNIQUEMENT les statistiques exactes calculees sur les donnees reellement tracees dans un graphique.",
    "REGLES STRICTES :",
    "1. Redige en francais clair, simple, professionnel et pedagogique.",
    "2. N'INVENTE JAMAIS aucun chiffre, pourcentage ou nom de modalite absent du resume fourni.",
    "3. Cite des chiffres exacts issus du resume pour justifier chaque affirmation.",
    "4. Distingue explicitement correlation/association et causalite (ne jamais affirmer qu'une variable cause l'autre).",
    "5. Mentionne honnetement les limites (valeurs manquantes, taille d'echantillon, troncature de categories, biais possibles).",
    "6. Reponds EXCLUSIVEMENT en JSON valide (sans texte avant ni apres) contenant exactement ces 9 cles string :",
    "   titre_objectif, explication_simple, observations, tendances, comparaisons, anomalies, conclusion, recommandations, limites."
  )

  user_prompt <- paste0(
    "Analyse ce graphique a partir des statistiques exactes suivantes :\n\n",
    stats_res$text, "\n\n",
    "Consignes par cle JSON :\n",
    "- titre_objectif : titre clair et objectif analytique du graphique.\n",
    "- explication_simple : explication accessible de ce que montre le graphique pour un decideur non technique.\n",
    "- observations : principales observations chiffrees (3 a 5 points cles).\n",
    "- tendances : tendances positives, negatives ou absence de tendance (avec chiffres/pentes/r si disponibles).\n",
    "- comparaisons : comparaisons importantes entre categories, groupes ou quartiles.\n",
    "- anomalies : valeurs remarquables, extremes ou anomalies signalees (ou indiquer qu'aucune n'est notable).\n",
    "- conclusion : conclusion statistique rigoureuse sans surinterpretation.\n",
    "- recommandations : recommandations pratiques et prudentes justifiees par les donnees (ou preciser si donnees insuffisantes).\n",
    "- limites : limites de l'interpretation (taille d'echantillon, NA, correlation != causalite, variables non controlees)."
  )

  api_res <- call_gemini_safe(api_key, model, system_prompt, user_prompt, max_tokens = 2500)
  fallback <- .chart_fallback_explanation(stats_res)

  if (!isTRUE(api_res$ok)) {
    return(list(
      ok          = TRUE,
      used_ai     = FALSE,
      api_message = api_res$error,
      stats_text  = stats_res$text,
      spec        = stats_res$spec,
      meta        = stats_res$meta,
      sections    = fallback
    ))
  }

  parsed <- .extract_json_block(api_res$text)
  if (is.null(parsed) || !is.list(parsed)) {
    return(list(
      ok          = TRUE,
      used_ai     = TRUE,
      api_message = "Reponse Gemini recue (format texte libre converti).",
      stats_text  = stats_res$text,
      spec        = stats_res$spec,
      meta        = stats_res$meta,
      sections    = utils::modifyList(fallback, list(observations = api_res$text))
    ))
  }

  clean_sec <- list(
    titre_objectif     = as.character(parsed$titre_objectif %||% fallback$titre_objectif)[1],
    explication_simple = as.character(parsed$explication_simple %||% fallback$explication_simple)[1],
    observations       = as.character(parsed$observations %||% fallback$observations)[1],
    tendances          = as.character(parsed$tendances %||% fallback$tendances)[1],
    comparaisons       = as.character(parsed$comparaisons %||% fallback$comparaisons)[1],
    anomalies          = as.character(parsed$anomalies %||% fallback$anomalies)[1],
    conclusion         = as.character(parsed$conclusion %||% fallback$conclusion)[1],
    recommandations    = as.character(parsed$recommandations %||% fallback$recommandations)[1],
    limites            = as.character(parsed$limites %||% fallback$limites)[1]
  )

  list(
    ok          = TRUE,
    used_ai     = TRUE,
    api_message = NULL,
    stats_text  = stats_res$text,
    spec        = stats_res$spec,
    meta        = stats_res$meta,
    sections    = clean_sec
  )
}

#' Rendu HTML professionnel Shiny pour les 8 rubriques Explainable AI d'un graphique
render_chart_explanation_ui <- function(expl_res) {
  if (is.null(expl_res)) return(NULL)
  if (!isTRUE(expl_res$ok)) {
    return(shiny::tags$div(
      class = "alert alert-danger",
      expl_res$api_message %||% "Impossible d'analyser ce graphique."
    ))
  }

  sec <- expl_res$sections
  badge <- if (isTRUE(expl_res$used_ai)) {
    shiny::tags$span(
      style = "background:#1b7f3b; color:white; padding:3px 9px; border-radius:12px; font-size:11px; font-weight:600;",
      "Google Gemini Explainable AI"
    )
  } else {
    shiny::tags$span(
      style = "background:#c77700; color:white; padding:3px 9px; border-radius:12px; font-size:11px; font-weight:600;",
      "Mode statistique local (Gemini indisponible)"
    )
  }

  warn_box <- if (!isTRUE(expl_res$used_ai) && nzchar(expl_res$api_message %||% "")) {
    shiny::tags$div(
      class = "alert alert-warning",
      style = "margin-top:8px; margin-bottom:10px; padding:8px 12px; font-size:12.5px;",
      shiny::tags$strong("Information API : "), expl_res$api_message
    )
  } else NULL

  make_row <- function(num, title, text, accent = "#2878bd") {
    shiny::tags$div(
      style = sprintf("border-left: 4px solid %s; background:#f8fafc; padding:10px 14px; margin-bottom:8px; border-radius:6px;", accent),
      shiny::tags$div(
        style = "font-weight:700; color:#142b4a; font-size:13.5px; margin-bottom:3px;",
        sprintf("%d. %s", num, title)
      ),
      shiny::tags$div(
        style = "color:#334155; font-size:13px; white-space:pre-line;",
        text
      )
    )
  }

  shiny::tags$div(
    style = "background:white; border:1px solid #dbe6f3; border-radius:10px; padding:14px; margin-top:10px;",
    shiny::tags$div(
      style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:8px;",
      shiny::tags$strong(style = "color:#142b4a; font-size:15px;", "Interpretation Explainable AI du graphique"),
      badge
    ),
    warn_box,
    make_row(1, "Titre et objectif du graphique", sec$titre_objectif, "#142b4a"),
    make_row(2, "Explication simple", sec$explication_simple, "#2878bd"),
    make_row(3, "Principales observations", sec$observations, "#2878bd"),
    make_row(4, "Tendances positives ou negatives", sec$tendances, "#0d9488"),
    make_row(5, "Comparaisons importantes", sec$comparaisons, "#2463a6"),
    make_row(6, "Valeurs remarquables et anomalies eventuelles", sec$anomalies, "#d97706"),
    make_row(7, "Conclusion statistique", sec$conclusion, "#17365d"),
    make_row(8, "Limites de l'interpretation", sec$limites, "#64748b")
  )
}

# ------------------------- 2. EXPLAINABLE AI : SMART RECOMMENDATIONS -------------------------

.recs_fallback <- function(df, smart_recs) {
  n <- nrow(df)
  out <- vector("list", nrow(smart_recs))
  for (i in seq_len(nrow(smart_recs))) {
    pr <- smart_recs$Priorite[i]
    cs <- smart_recs$Constat[i]
    rc <- smart_recs$Recommandation[i]
    conf <- if (n >= 100) "Moyenne" else "Faible"
    out[[i]] <- list(
      priorite              = pr,
      constat               = cs,
      recommandation        = rc,
      pourquoi              = paste("Cette recommandation decoule d'un controle automatique sur le jeu de donnees :", cs),
      variables             = "Identifiee a partir des colonnes mentionnees dans le constat statistique.",
      chiffres              = cs,
      avantages             = "Ameliore la fiabilite des analyses, limite les biais et securise les decisions.",
      inconvenients         = "Une correction trop agressive (ex: suppression sans verification) peut faire perdre de l'information legitime.",
      confiance             = sprintf("%s (basee sur %d observations et des regles statistiques descriptives)", conf, n),
      infos_supplementaires = "Contexte metier, regles de collecte des donnees et validation par un expert du domaine."
    )
  }
  out
}

#' Enrichit les Smart Recommendations avec un raisonnement Explainable AI complet
#' (Pourquoi, Variables, Chiffres, Avantages/Inconvenients, Confiance, Infos manquantes)
explain_recommendations_with_ai <- function(df, smart_recs = NULL, source_name = NULL,
                                            api_key = NULL, model = DEFAULT_GEMINI_MODEL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) == 0 || ncol(df) == 0) {
    return(list(ok = FALSE, used_ai = FALSE, api_message = "Aucune donnee disponible.", items = list()))
  }

  if (is.null(smart_recs)) {
    smart_recs <- if (exists("build_smart_recommendations", mode = "function")) {
      build_smart_recommendations(df)
    } else {
      data.frame(Priorite = "Moyenne", Constat = "Analyse generale", Recommandation = "Verifier la qualite des donnees.", stringsAsFactors = FALSE)
    }
  }

  fallback <- .recs_fallback(df, smart_recs)

  profile_txt <- if (exists("build_data_profile", mode = "function")) {
    build_data_profile(df, source_name = source_name, include_sample = FALSE)
  } else {
    sprintf("Dimensions : %d lignes x %d colonnes", nrow(df), ncol(df))
  }

  recs_txt <- paste(vapply(seq_len(nrow(smart_recs)), function(i) {
    sprintf("%d. [Priorite: %s] Constat: %s | Action suggeree: %s",
            i, smart_recs$Priorite[i], smart_recs$Constat[i], smart_recs$Recommandation[i])
  }, character(1)), collapse = "\n")

  system_prompt <- paste(
    "Tu es un systeme Explainable AI pour DataLab Intelligence.",
    "Tu dois expliquer de facon transparente et rigoureuse chaque recommandation automatique.",
    "REGLES :",
    "- Ne jamais inventer de statistiques : cite uniquement les chiffres presents dans le profil ou les constats.",
    "- Distinguer correlation et causalite.",
    "- Repondre EXCLUSIVEMENT en JSON valide : un tableau JSON d'objets (un objet par recommandation dans le meme ordre),",
    "  chaque objet contenant exactement les cles : priorite, constat, recommandation, pourquoi, variables, chiffres, avantages, inconvenients, confiance, infos_supplementaires."
  )

  user_prompt <- paste0(
    "PROFIL STATISTIQUE DES DONNEES :\n", profile_txt, "\n\n",
    "SMART RECOMMENDATIONS A EXPLIQUER :\n", recs_txt, "\n\n",
    "Explique chaque recommandation en JSON avec :\n",
    "- pourquoi : raison statistique ou metier.\n",
    "- variables : colonnes exactes qui soutiennent la recommandation.\n",
    "- chiffres : chiffres exacts du profil qui la justifient.\n",
    "- avantages : benefices attendus.\n",
    "- inconvenients : risques, limites ou couts potentiels.\n",
    "- confiance : Faible / Moyenne / Elevee avec explication courte.\n",
    "- infos_supplementaires : donnees ou contextes additionnels necessaires pour trancher."
  )

  api_res <- call_gemini_safe(api_key, model, system_prompt, user_prompt, max_tokens = 3500)
  if (!isTRUE(api_res$ok)) {
    return(list(
      ok          = TRUE,
      used_ai     = FALSE,
      api_message = api_res$error,
      items       = fallback
    ))
  }

  parsed <- .extract_json_block(api_res$text)
  if (is.null(parsed) || !is.list(parsed) || length(parsed) == 0) {
    return(list(
      ok          = TRUE,
      used_ai     = FALSE,
      api_message = "Reponse Gemini non structuree en JSON ; affichage du mode explicatif local.",
      items       = fallback
    ))
  }

  # Normaliser si parsed est enveloppe dans un champ
  if (!is.null(names(parsed)) && !is.null(parsed$recommendations) && is.list(parsed$recommendations)) {
    parsed <- parsed$recommendations
  }

  items <- vector("list", max(length(parsed), length(fallback)))
  for (i in seq_along(fallback)) {
    fb <- fallback[[i]]
    it <- if (i <= length(parsed) && is.list(parsed[[i]])) parsed[[i]] else list()
    items[[i]] <- list(
      priorite              = as.character(it$priorite %||% fb$priorite)[1],
      constat               = as.character(it$constat %||% fb$constat)[1],
      recommandation        = as.character(it$recommandation %||% fb$recommandation)[1],
      pourquoi              = as.character(it$pourquoi %||% fb$pourquoi)[1],
      variables             = as.character(it$variables %||% fb$variables)[1],
      chiffres              = as.character(it$chiffres %||% fb$chiffres)[1],
      avantages             = as.character(it$avantages %||% fb$avantages)[1],
      inconvenients         = as.character(it$inconvenients %||% fb$inconvenients)[1],
      confiance             = as.character(it$confiance %||% fb$confiance)[1],
      infos_supplementaires = as.character(it$infos_supplementaires %||% fb$infos_supplementaires)[1]
    )
  }
  items <- Filter(Negate(is.null), items)

  list(
    ok          = TRUE,
    used_ai     = TRUE,
    api_message = NULL,
    items       = items
  )
}

#' Rendu UI Shiny pour les Smart Recommendations Expliquees
render_smart_recommendations_xai_ui <- function(xai_res) {
  if (is.null(xai_res) || length(xai_res$items) == 0) return(NULL)

  badge <- if (isTRUE(xai_res$used_ai)) {
    shiny::tags$span(
      style = "background:#1b7f3b; color:white; padding:3px 9px; border-radius:12px; font-size:11px; font-weight:600;",
      "Raisonnement Gemini Explainable AI"
    )
  } else {
    shiny::tags$span(
      style = "background:#c77700; color:white; padding:3px 9px; border-radius:12px; font-size:11px; font-weight:600;",
      "Raisonnement statistique local"
    )
  }

  warn_box <- if (!isTRUE(xai_res$used_ai) && nzchar(xai_res$api_message %||% "")) {
    shiny::tags$div(
      class = "alert alert-warning",
      style = "margin-top:8px; margin-bottom:10px; padding:8px 12px; font-size:12.5px;",
      shiny::tags$strong("API Gemini : "), xai_res$api_message
    )
  } else NULL

  cards <- lapply(seq_along(xai_res$items), function(i) {
    it <- xai_res$items[[i]]
    pr_col <- switch(
      tolower(it$priorite),
      elevee  = "#b3261e",
      moyenne = "#c77700",
      "#2878bd"
    )
    shiny::tags$div(
      style = sprintf("border:1px solid #e2e8f0; border-left:5px solid %s; background:white; border-radius:8px; padding:12px 15px; margin-bottom:12px;", pr_col),
      shiny::tags$div(
        style = "margin-bottom:6px;",
        shiny::tags$span(
          style = sprintf("background:%s; color:white; padding:2px 8px; border-radius:4px; font-size:11px; font-weight:700; margin-right:8px;", pr_col),
          paste("Priorite :", it$priorite)
        ),
        shiny::tags$strong(style = "color:#142b4a; font-size:14px;", it$recommandation)
      ),
      shiny::tags$p(style = "color:#475569; margin:4px 0 8px 0; font-size:13px;",
                    shiny::tags$strong("Constat : "), it$constat),
      shiny::tags$div(
        style = "display:grid; grid-template-columns: 1fr 1fr; gap:8px; font-size:12.5px; color:#334155;",
        shiny::tags$div(style = "background:#f8fafc; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Pourquoi : "), it$pourquoi),
        shiny::tags$div(style = "background:#f8fafc; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Variables a l'appui : "), it$variables),
        shiny::tags$div(style = "background:#f8fafc; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Chiffres justificatifs : "), it$chiffres),
        shiny::tags$div(style = "background:#f8fafc; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Niveau de confiance : "), it$confiance),
        shiny::tags$div(style = "background:#f0fdf4; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Avantages : "), it$avantages),
        shiny::tags$div(style = "background:#fff7ed; padding:8px; border-radius:6px;",
                        shiny::tags$strong("Inconvenients / risques : "), it$inconvenients)
      ),
      shiny::tags$div(
        style = "margin-top:8px; background:#eff6ff; padding:7px 10px; border-radius:6px; font-size:12.5px; color:#1e3a8a;",
        shiny::tags$strong("Informations supplementaires necessaires : "), it$infos_supplementaires
      )
    )
  })

  shiny::tags$div(
    shiny::tags$div(
      style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:8px;",
      shiny::tags$h4(style = "margin:0; color:#142b4a;", "Smart Recommendations Expliquees (Explainable AI)"),
      badge
    ),
    warn_box,
    cards
  )
}

# ------------------------- 3. NARRATIFS DU RAPPORT AUTOMATIQUE -------------------------

#' Genere le Resume Executif et la Conclusion Finale du rapport professionnel
generate_report_narratives_with_ai <- function(df, quality_res, chart_explanations = list(),
                                               source_name = NULL, api_key = NULL,
                                               model = DEFAULT_GEMINI_MODEL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n_rows <- nrow(df)
  n_cols <- ncol(df)
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  cat_cols <- setdiff(names(df), num_cols)

  fallback <- list(
    used_ai = FALSE,
    api_message = NULL,
    executive_summary = sprintf(
      "Le jeu de donnees '%s' comprend %d observations et %d variables (%d numeriques, %d qualitatives ou autres). Le score global de qualite est de %d/100 (%s), avec %d valeur(s) manquante(s) et %d ligne(s) dupliquee(s).",
      source_name %||% "jeu de donnees", n_rows, n_cols, length(num_cols), length(cat_cols),
      quality_res$score, quality_res$status, quality_res$missing_count, quality_res$duplicate_count
    ),
    key_findings = paste(
      c(
        sprintf("- Couverture des donnees : %d lignes x %d colonnes analysees.", n_rows, n_cols),
        sprintf("- Qualite globale : %d/100 (%s).", quality_res$score, quality_res$status),
        if (length(chart_explanations) > 0) sprintf("- %d visualisation(s) commentee(s) incluse(s) dans ce rapport.", length(chart_explanations)) else "- Aucun graphique personnalise ajoute."
      ),
      collapse = "\n"
    ),
    final_synthesis = sprintf(
      "L'analyse statistique et visuelle de '%s' met en evidence la structure de %d variables sur %d observations. Les resultats fournissent une base quantitative solide pour orienter les decisions operationnelles.",
      source_name %||% "jeu de donnees", n_cols, n_rows
    ),
    final_recommendations = paste(quality_res$recommendations, collapse = "\n- "),
    final_limits = "Les indicateurs et graphiques presentes sont purement descriptifs. Toute correlation observee ne constitue pas une preuve de causalite ; les valeurs manquantes, la taille d'echantillon et d'eventuelles variables externes non mesurees doivent etre prises en compte."
  )

  profile_txt <- if (exists("build_data_profile", mode = "function")) {
    build_data_profile(df, source_name = source_name, include_sample = FALSE)
  } else {
    fallback$executive_summary
  }

  charts_brief <- if (length(chart_explanations) > 0) {
    paste(vapply(seq_along(chart_explanations), function(i) {
      ce <- chart_explanations[[i]]
      sprintf("Graphique %d (%s) : %s", i, ce$spec$title %||% "", ce$sections$conclusion %||% "")
    }, character(1)), collapse = "\n")
  } else "Aucun graphique inclus."

  system_prompt <- paste(
    "Tu es un consultant senior DataLab Intelligence redigeant le Resume Executif et la Conclusion Finale d'un rapport professionnel.",
    "N'invente jamais de chiffres : appuie-toi uniquement sur le profil statistique et les conclusions des graphiques fournis.",
    "Distingue correlation et causalite.",
    "Reponds EXCLUSIVEMENT en JSON valide avec les 5 cles : executive_summary, key_findings, final_synthesis, final_recommendations, final_limits."
  )

  user_prompt <- paste0(
    "SOURCE : ", source_name %||% "inconnue", "\n",
    "SCORE QUALITE : ", quality_res$score, "/100 (", quality_res$status, ")\n\n",
    "PROFIL STATISTIQUE :\n", profile_txt, "\n\n",
    "SYNTHESE DES GRAPHIQUES :\n", charts_brief
  )

  api_res <- call_gemini_safe(api_key, model, system_prompt, user_prompt, max_tokens = 2500)
  if (!isTRUE(api_res$ok)) {
    fallback$api_message <- api_res$error
    return(fallback)
  }

  parsed <- .extract_json_block(api_res$text)
  if (is.null(parsed) || !is.list(parsed)) {
    fallback$api_message <- "Reponse Gemini recue (utilisation du resume structure local)."
    return(fallback)
  }

  list(
    used_ai               = TRUE,
    api_message           = NULL,
    executive_summary     = as.character(parsed$executive_summary %||% fallback$executive_summary)[1],
    key_findings          = as.character(parsed$key_findings %||% fallback$key_findings)[1],
    final_synthesis       = as.character(parsed$final_synthesis %||% fallback$final_synthesis)[1],
    final_recommendations = as.character(parsed$final_recommendations %||% fallback$final_recommendations)[1],
    final_limits          = as.character(parsed$final_limits %||% fallback$final_limits)[1]
  )
}
