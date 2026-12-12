# =====================================================================
# MODULE SHINY : CONSULTANT IA (Go / No-Go + plan d'execution .md)
# Version Google Gemini - analyse AUTOMATIQUE des donnees chargees
# Packages : shiny, httr2, commonmark (commonmark est deja installe avec shiny)
# Cle API : variable d'environnement GEMINI_API_KEY (.Renviron)
#           ou saisie dans l'interface (section Options).
# =====================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a[1]) || !nzchar(a[1])) b else a

.fmt <- function(z) format(signif(z, 4), trim = TRUE)
.fp  <- function(p) sprintf("%.3g", p)

# ---------------------- OUTILS D'ANALYSE AUTOMATIQUE -----------------
# Regression lineaire simple y ~ x (NULL si impossible)
lm_stats <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 10 || length(unique(x[ok])) < 2 || length(unique(y[ok])) < 2) return(NULL)
  fit <- tryCatch(stats::lm(y[ok] ~ x[ok]), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  cf <- stats::coef(summary(fit))
  if (nrow(cf) < 2) return(NULL)
  list(slope = cf[2, 1], p = cf[2, 4], r2 = summary(fit)$r.squared, n = sum(ok))
}

# Cherche une colonne temporelle (Date, ou annee numerique)
find_time_col <- function(df) {
  for (nm in names(df)) {
    if (inherits(df[[nm]], c("Date", "POSIXct"))) return(nm)
  }
  for (nm in names(df)) {
    x <- df[[nm]]
    if (is.numeric(x) && grepl("(^|[^a-z])(year|annee|an|date)([^a-z]|$)", tolower(nm))) {
      v <- x[is.finite(x)]
      if (length(v) > 0 && min(v) >= 1900 && max(v) <= 2100) return(nm)
    }
  }
  NULL
}

to_years <- function(x) {
  if (inherits(x, "POSIXct")) as.numeric(x) / (365.25 * 86400)
  else if (inherits(x, "Date")) as.numeric(x) / 365.25
  else as.numeric(x)
}

# ------------------------- PROFIL DES DONNEES ------------------------
# Resume statistique envoye au consultant (PAS les donnees brutes).
build_data_profile <- function(df, source_name = NULL, max_cols = 40, include_sample = FALSE) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  p <- ncol(df)
  shown <- names(df)[seq_len(min(p, max_cols))]
  df_s <- df[shown]

  lines <- c(
    paste0("Fichier source : ", source_name %||% "inconnu"),
    sprintf("Dimensions : %d lignes x %d colonnes", n, p),
    sprintf("Lignes dupliquees : %d", sum(duplicated(df))),
    sprintf("Valeurs manquantes (total) : %.1f%%", 100 * mean(is.na(df)))
  )
  if (p > max_cols) {
    lines <- c(lines, sprintf("(Seules les %d premieres colonnes sont decrites)", max_cols))
  }
  lines <- c(lines, "", "COLONNES :")

  num_cols <- character(0)
  cat_cols <- character(0)
  for (nm in shown) {
    x <- df[[nm]]
    na_pct <- round(100 * mean(is.na(x)), 1)

    if (is.numeric(x)) {
      num_cols <- c(num_cols, nm)
      v <- x[is.finite(x)]
      if (length(v) == 0) {
        lines <- c(lines, sprintf("- %s [numerique] : aucune valeur valide", nm))
      } else {
        q <- stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
        iqr <- q[3] - q[1]
        n_out <- sum(v < q[1] - 1.5 * iqr | v > q[3] + 1.5 * iqr)
        lines <- c(lines, sprintf(
          "- %s [numerique] : NA=%s%%, min=%s, Q1=%s, mediane=%s, moyenne=%s, Q3=%s, max=%s, ecart-type=%s, valeurs extremes=%d",
          nm, na_pct, .fmt(min(v)), .fmt(q[1]), .fmt(q[2]), .fmt(mean(v)),
          .fmt(q[3]), .fmt(max(v)), .fmt(stats::sd(v)), n_out
        ))
      }
    } else if (inherits(x, c("Date", "POSIXct"))) {
      rg <- range(x, na.rm = TRUE)
      lines <- c(lines, sprintf("- %s [date] : NA=%s%%, de %s a %s", nm, na_pct,
                                format(rg[1]), format(rg[2])))
    } else {
      tab <- sort(table(as.character(x)), decreasing = TRUE)
      n_valid <- sum(!is.na(x))
      if (length(tab) == 0) {
        lines <- c(lines, sprintf("- %s [texte] : aucune valeur", nm))
      } else if (length(tab) == n_valid && n_valid > 20) {
        lines <- c(lines, sprintf("- %s [texte] : NA=%s%%, toutes les valeurs sont distinctes (identifiant / titre probable)", nm, na_pct))
      } else {
        if (length(tab) >= 2 && length(tab) <= 15) cat_cols <- c(cat_cols, nm)
        top <- utils::head(tab, 5)
        top_txt <- paste(sprintf("%s (%d, %.0f%%)", names(top), as.integer(top),
                                 100 * as.integer(top) / n_valid), collapse = "; ")
        lines <- c(lines, sprintf("- %s [texte] : NA=%s%%, %d valeurs distinctes, top : %s",
                                  nm, na_pct, length(tab), top_txt))
      }
    }
  }

  # --- Correlations et regressions automatiques ---
  nc <- utils::head(num_cols, 15)
  if (length(nc) >= 2) {
    cm <- suppressWarnings(stats::cor(df[nc], use = "pairwise.complete.obs"))
    cm[lower.tri(cm, diag = TRUE)] <- NA
    idx <- which(!is.na(cm) & abs(cm) >= 0.3, arr.ind = TRUE)
    lines <- c(lines, "", "CORRELATIONS NOTABLES (|r| >= 0.3) :")
    if (nrow(idx) > 0) {
      vals <- cm[idx]
      idx <- idx[utils::head(order(abs(vals), decreasing = TRUE), 15), , drop = FALSE]
      pa <- rownames(cm)[idx[, 1]]
      pb <- colnames(cm)[idx[, 2]]
      pr <- cm[idx]
      lines <- c(lines, sprintf("- %s ~ %s : r = %.2f", pa, pb, pr))

      lines <- c(lines, "", "REGRESSIONS LINEAIRES SIMPLES (3 plus fortes correlations) :")
      for (i in seq_len(min(3, length(pa)))) {
        st <- lm_stats(df[[pa[i]]], df[[pb[i]]])
        if (!is.null(st)) {
          lines <- c(lines, sprintf("- %s expliquee par %s : pente=%s, R2=%.3f, p-value=%s, n=%d",
                                    pb[i], pa[i], .fmt(st$slope), st$r2, .fp(st$p), st$n))
        }
      }
    } else {
      lines <- c(lines, "- Aucune correlation notable entre les variables numeriques.")
    }
  }

  # --- Comparaisons par groupe (variable qualitative x variable numerique) ---
  if (length(cat_cols) > 0 && length(num_cols) > 0) {
    lines <- c(lines, "", "MOYENNES PAR GROUPE (6 premiers groupes, tri decroissant) :")
    for (cn in utils::head(cat_cols, 3)) {
      for (vn in utils::head(num_cols, 3)) {
        g <- as.character(df[[cn]])
        ok <- !is.na(g) & is.finite(df[[vn]])
        if (sum(ok) < 10) next
        m <- sort(tapply(df[[vn]][ok], g[ok], mean), decreasing = TRUE)
        m <- utils::head(m, 6)
        cnt <- table(g[ok])
        lines <- c(lines, sprintf("- %s par %s : %s", vn, cn,
                                  paste(sprintf("%s=%s (n=%d)", names(m), .fmt(m),
                                                as.integer(cnt[names(m)])), collapse="; ")))
      }
    }
  }

  # --- Tendances dans le temps ---
  tc <- find_time_col(df_s)
  if (!is.null(tc)) {
    tt <- to_years(df[[tc]])
    tr_lines <- character(0)
    for (vn in utils::head(setdiff(num_cols, tc), 4)) {
      st <- lm_stats(tt, df[[vn]])
      if (!is.null(st)) {
        tr_lines <- c(tr_lines, sprintf("- %s : variation de %s par an (p-value=%s, n=%d)",
                                        vn, .fmt(st$slope), .fp(st$p), st$n))
      }
    }
    if (length(tr_lines) > 0) {
      lines <- c(lines, "", sprintf("TENDANCES DANS LE TEMPS (colonne temporelle : %s) :", tc), tr_lines)
    }
  }

  if (isTRUE(include_sample)) {
    smp <- paste(utils::capture.output(print(utils::head(df_s, 5))), collapse = "\n")
    lines <- c(lines, "", "ECHANTILLON (5 premieres lignes) :", smp)
  }

  paste(lines, collapse = "\n")
}

# ============================================================
# SMART RECOMMENDATIONS
# ============================================================

build_smart_recommendations <- function(df) {
  
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  recommendations <- data.frame(
    Priorite = character(0),
    Constat = character(0),
    Recommandation = character(0),
    stringsAsFactors = FALSE
  )
  
  add_rec <- function(priority, finding, action) {
    recommendations <<- rbind(
      recommendations,
      data.frame(
        Priorite = priority,
        Constat = finding,
        Recommandation = action,
        stringsAsFactors = FALSE
      )
    )
  }
  
  if (nrow(df) == 0 || ncol(df) == 0) {
    add_rec(
      "Elevee",
      "Aucune donnee disponible.",
      "Chargez un fichier contenant des observations et des colonnes exploitables."
    )
    return(recommendations)
  }
  
  # 1. Valeurs manquantes
  missing_by_col <- colSums(is.na(df))
  
  for (nm in names(missing_by_col)) {
    nb <- missing_by_col[[nm]]
    
    if (nb > 0) {
      pct <- round(100 * nb / nrow(df), 1)
      
      add_rec(
        if (pct >= 20) "Elevee" else "Moyenne",
        paste0(nm, " contient ", nb, " valeurs manquantes (", pct, "%)."),
        paste0(
          "Etudiez la cause des valeurs manquantes dans ", nm,
          " avant de choisir une methode de traitement."
        )
      )
    }
  }
  
  # 2. Lignes dupliquees
  duplicate_count <- sum(duplicated(df))
  
  if (duplicate_count > 0) {
    add_rec(
      "Moyenne",
      paste(duplicate_count, "lignes dupliquees detectees."),
      "Verifiez si ces doublons sont legitimes avant toute suppression."
    )
  }
  
  # 3. Colonnes numeriques
  numeric_cols <- names(df)[
    vapply(df, is.numeric, logical(1))
  ]
  
  for (nm in numeric_cols) {
    
    x <- df[[nm]]
    x <- x[is.finite(x)]
    
    if (length(x) >= 4) {
      
      q <- stats::quantile(
        x,
        probs = c(0.25, 0.75),
        na.rm = TRUE,
        names = FALSE
      )
      
      iqr <- q[2] - q[1]
      
      if (iqr > 0) {
        outliers <- sum(
          x < q[1] - 1.5 * iqr |
            x > q[2] + 1.5 * iqr
        )
        
        if (outliers > 0) {
          add_rec(
            "Moyenne",
            paste(outliers, "valeurs extremes detectees dans", nm),
            paste(
              "Verifiez ces observations dans", nm,
              "pour distinguer les erreurs des valeurs atypiques legitimes."
            )
          )
        }
      }
    }
    
    if (length(x) > 0 && length(unique(x)) <= 1) {
      add_rec(
        "Faible",
        paste("La colonne", nm, "est constante ou presque constante."),
        paste(
          "Verifiez l'utilite de", nm,
          "dans les analyses statistiques et les modeles."
        )
      )
    }
  }
  
  # 4. Correlations fortes
  if (length(numeric_cols) >= 2) {
    
    selected_cols <- utils::head(numeric_cols, 15)
    
    cm <- suppressWarnings(
      stats::cor(
        df[selected_cols],
        use = "pairwise.complete.obs"
      )
    )
    
    cm[lower.tri(cm, diag = TRUE)] <- NA
    
    idx <- which(
      !is.na(cm) & abs(cm) >= 0.70,
      arr.ind = TRUE
    )
    
    if (nrow(idx) > 0) {
      
      idx <- idx[
        order(
          abs(cm[idx]),
          decreasing = TRUE
        ),
        ,
        drop = FALSE
      ]
      
      for (i in seq_len(min(3, nrow(idx)))) {
        
        col_a <- rownames(cm)[idx[i, 1]]
        col_b <- colnames(cm)[idx[i, 2]]
        corr <- cm[idx[i, 1], idx[i, 2]]
        
        add_rec(
          "Moyenne",
          paste0(
            "Correlation forte entre ",
            col_a, " et ", col_b,
            " (r = ", round(corr, 2), ")."
          ),
          "Etudiez cette relation plus en detail. Une correlation ne prouve pas une causalite."
        )
      }
    }
  }
  
  # 5. Tendances temporelles
  time_col <- find_time_col(df)
  
  if (!is.null(time_col)) {
    
    time_values <- to_years(df[[time_col]])
    
    for (nm in utils::head(numeric_cols, 5)) {
      
      if (nm == time_col) next
      
      st <- lm_stats(time_values, df[[nm]])
      
      if (!is.null(st) && st$p < 0.05) {
        
        direction <- if (st$slope > 0) {
          "une tendance a la hausse"
        } else {
          "une tendance a la baisse"
        }
        
        add_rec(
          "Moyenne",
          paste0(
            nm, " presente ", direction,
            " (p-value = ", .fp(st$p), ")."
          ),
          paste(
            "Analysez cette evolution dans le temps et verifiez si elle se maintient sur les periodes recentes."
          )
        )
      }
    }
  }
  
  # 6. Recommandation par defaut
  if (nrow(recommendations) == 0) {
    add_rec(
      "Faible",
      "Aucun probleme ou signal majeur detecte par les controles automatiques.",
      "Explorez les segments, les variables et les relations metier pour identifier de nouvelles opportunites."
    )
  }
  
  recommendations
}


# ============================================================
# EXPLAINABLE AI
# ============================================================

build_explainability_report <- function(df) {
  
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  if (nrow(df) == 0 || ncol(df) == 0) {
    return(
      data.frame(
        Indicateur = "Donnees",
        Valeur = "Indisponibles",
        Explication = "Chargez un jeu de donnees pour lancer l'analyse.",
        stringsAsFactors = FALSE
      )
    )
  }
  
  n <- nrow(df)
  p <- ncol(df)
  
  numeric_cols <- names(df)[
    vapply(df, is.numeric, logical(1))
  ]
  
  categorical_cols <- names(df)[
    vapply(
      df,
      function(x) is.character(x) || is.factor(x) || is.logical(x),
      logical(1)
    )
  ]
  
  missing_count <- sum(is.na(df))
  missing_pct <- round(
    100 * missing_count / max(1, n * p),
    2
  )
  
  duplicate_count <- sum(duplicated(df))
  
  report <- data.frame(
    Indicateur = c(
      "Nombre de lignes",
      "Nombre de colonnes",
      "Variables numeriques",
      "Variables qualitatives",
      "Valeurs manquantes",
      "Lignes dupliquees"
    ),
    
    Valeur = c(
      n,
      p,
      length(numeric_cols),
      length(categorical_cols),
      paste0(missing_count, " (", missing_pct, "%)"),
      duplicate_count
    ),
    
    Explication = c(
      "Nombre d'observations presentes dans le jeu de donnees.",
      "Nombre de variables disponibles pour l'analyse.",
      "Variables pouvant etre utilisees pour les calculs numeriques.",
      "Variables pouvant servir a segmenter les observations.",
      "Cellules sans valeur. Elles peuvent influencer les resultats.",
      "Lignes identiques a d'autres lignes du jeu de donnees."
    ),
    
    stringsAsFactors = FALSE
  )
  
  # Ajouter une explication des correlations fortes
  if (length(numeric_cols) >= 2) {
    
    selected_cols <- utils::head(numeric_cols, 15)
    
    cm <- suppressWarnings(
      stats::cor(
        df[selected_cols],
        use = "pairwise.complete.obs"
      )
    )
    
    cm[lower.tri(cm, diag = TRUE)] <- NA
    
    idx <- which(
      !is.na(cm) & abs(cm) >= 0.70,
      arr.ind = TRUE
    )
    
    if (nrow(idx) > 0) {
      
      idx <- idx[
        order(abs(cm[idx]), decreasing = TRUE),
        ,
        drop = FALSE
      ]
      
      for (i in seq_len(min(3, nrow(idx)))) {
        
        a <- rownames(cm)[idx[i, 1]]
        b <- colnames(cm)[idx[i, 2]]
        value <- round(cm[idx[i, 1], idx[i, 2]], 2)
        
        report <- rbind(
          report,
          data.frame(
            Indicateur = "Correlation",
            Valeur = paste0(a, " / ", b, " : ", value),
            Explication = paste(
              "Le coefficient varie entre -1 et +1.",
              "Une valeur proche de +1 indique une relation lineaire positive ;",
              "une valeur proche de -1 indique une relation negative.",
              "Cela ne prouve pas une relation de causalite."
            ),
            stringsAsFactors = FALSE
          )
        )
      }
    }
  }
  
  report
}



# ---------------------------- PROMPTS --------------------------------
consultant_system_prompt <- function() {
  paste(
    "Tu es un consultant senior en creation d'entreprise et en strategie (10+ ans d'experience, startups et PME).",
    "L'utilisateur t'a charge d'analyser SES DONNEES (resume statistique automatique fourni) pour decider s'il doit",
    "lancer un business. Il ne t'indique pas d'idee : c'est a TOI de deduire, a partir des donnees, ce que le jeu de",
    "donnees represente (son domaine), quelles opportunites business il revele, et si lancer un business dans ce domaine",
    "est une bonne decision.",
    "",
    "METHODE :",
    "1. Identifie le domaine et la nature des donnees (marche, clients, ventes, produits, etudiants, films...).",
    "2. Extrais les signaux factuels : demande, segments, prix, tendances, concentration, correlations, qualite des donnees.",
    "3. Propose 3 opportunites business realistes deduites des donnees, classees avec un score, puis choisis la meilleure.",
    "4. Donne un verdict honnete sur le lancement de CE business recommande, puis le plan d'execution.",
    "",
    "REGLES : tu es direct et PAS complaisant. Si les donnees ne sont pas des donnees de marche exploitables (ex : liste",
    "d'etudiants, donnees tres petites ou de mauvaise qualite), tu le dis, tu baisses la CONFIANCE, et tu indiques quelles",
    "donnees manqueraient. Tu cites des chiffres issus du resume (moyennes, correlations, tendances, effectifs). Tu",
    "n'inventes jamais de chiffre : toute hypothese est marquee 'Hypothese'. Correlation n'est pas causalite : respecte les",
    "p-values et la taille d'echantillon. Tu ecris en francais, concret et actionnable.",
    "",
    "FORMAT DE REPONSE OBLIGATOIRE (les 4 premieres lignes en texte brut, sans gras, sans bloc de code) :",
    "Ligne 1 : VERDICT: GO ou GO_CONDITIONNEL ou NO_GO",
    "Ligne 2 : SCORE: un entier de 0 a 100 (potentiel de reussite)",
    "Ligne 3 : CONFIANCE: FAIBLE ou MOYENNE ou ELEVEE (fiabilite de l'analyse selon la qualite et la pertinence des donnees)",
    "Ligne 4 : RESUME: une seule phrase de synthese",
    "Puis une ligne vide, puis le plan complet en Markdown avec exactement ces sections (titres de niveau 2) :",
    "## 1. Verdict et justification",
    "## 2. Ce que representent les donnees et ce qu'elles revelent (insights chiffres)",
    "## 3. Opportunites business identifiees (tableau classe : idee, appui dans les donnees, potentiel, difficulte)",
    "## 4. Business recommande : marche, clientele cible et proposition de valeur",
    "## 5. Modele economique et hypotheses financieres (tableau : couts, prix, marge, point mort, tresorerie)",
    "## 6. Plan d'execution des 90 premiers jours (semaine par semaine)",
    "## 7. Feuille de route a 12 mois (jalons trimestriels)",
    "## 8. Marketing et acquisition de clients",
    "## 9. Operations, ressources et equipe",
    "## 10. Risques et plans de mitigation (tableau : risque, probabilite, impact, mitigation)",
    "## 11. Indicateurs cles (KPIs) et seuils d'alerte",
    "## 12. Test rapide avant d'investir (validation en 7 a 14 jours) et prochaines etapes",
    "## Annexe : hypotheses et limites des donnees",
    "Si le budget n'est pas precise, propose 3 scenarios (minimal, modere, ambitieux) dans la section 5.",
    "Si le verdict est NO_GO, la section 6 devient un plan de pivot ou d'alternatives, et la section 12 liste les",
    "conditions precises qui feraient passer le verdict a GO.",
    sep = "\n"
  )
}

build_user_prompt <- function(profile, location, budget_txt, notes) {
  
  paste0(
    
    "CONTEXTE (facultatif, fourni par l'utilisateur)\n",
    
    "- Localisation / marche vise : ",
    location %||% "non precise", "\n",
    
    "- Budget de depart : ",
    budget_txt, "\n",
    
    "- Remarques de l'utilisateur : ",
    notes %||% "aucune", "\n\n",
    
    "ANALYSE AUTOMATIQUE DES DONNEES CHARGEES DANS L'APPLICATION\n",
    
    profile, "\n\n",
    
    "EXIGENCES SMART RECOMMENDATIONS :\n",
    
    "1. Utilise les recommandations automatiques comme point de depart.\n",
    
    "2. Propose des actions concretes, classees par priorite.\n",
    
    "3. Pour chaque action, indique la variable concernee et le constat chiffre qui la justifie.\n",
    
    "4. Explique comment l'action peut ameliorer la qualite des donnees ou la decision business.\n",
    
    "5. Ne recommande pas automatiquement la suppression des valeurs extremes ou des doublons.\n\n",
    
    "EXIGENCES EXPLAINABLE AI :\n",
    
    "1. Explique les indicateurs statistiques importants en langage simple.\n",
    
    "2. Explique les correlations, tendances, moyennes et valeurs extremes utilisees.\n",
    
    "3. Distingue clairement les faits observes, les interpretations et les hypotheses.\n",
    
    "4. Pour chaque conclusion importante, precise les chiffres qui la justifient.\n",
    
    "5. Ne presente jamais une correlation comme une preuve de causalite.\n",
    
    "6. Si les donnees sont insuffisantes, indique clairement les limites de l'analyse.\n\n",
    
    "Donne ton verdict et le plan complet selon le format obligatoire."
    
  )
}

# --------------------------- APPEL API GEMINI ------------------------
call_gemini <- function(api_key, model, system, user, max_tokens = 16000) {
  model <- trimws(model)
  url <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", model, ":generateContent")

  req <- httr2::request(url)
  req <- httr2::req_headers(req, `x-goog-api-key` = api_key)
  req <- httr2::req_body_json(req, list(
    system_instruction = list(parts = list(list(text = system))),
    contents = list(list(role = "user", parts = list(list(text = user)))),
    generationConfig = list(maxOutputTokens = max_tokens, temperature = 0.6)
  ))
  req <- httr2::req_timeout(req, 300)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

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
    stop(paste0("Reponse vide ou bloquee par Gemini (raison : ", reason, ")."), call. = FALSE)
  }

  parts <- cand[[1]]$content$parts
  texts <- vapply(parts, function(p) if (is.null(p$text)) "" else p$text, character(1))
  txt <- paste(texts, collapse = "\n")

  if (!nzchar(trimws(txt))) {
    fr <- cand[[1]]$finishReason %||% "inconnue"
    stop(paste0("Gemini n'a renvoye aucun texte (finishReason : ", fr, ")."), call. = FALSE)
  }
  txt
}

parse_consultant_response <- function(txt) {
  verdict <- "INCONNU"
  m <- regmatches(txt, regexec("VERDICT[^A-Z_]*([A-Z_]+)", txt))[[1]]
  if (length(m) == 2 && m[2] %in% c("GO", "GO_CONDITIONNEL", "NO_GO")) verdict <- m[2]

  score <- NA_integer_
  m <- regmatches(txt, regexec("SCORE[^0-9]*([0-9]{1,3})", txt))[[1]]
  if (length(m) == 2) score <- min(100L, as.integer(m[2]))

  confiance <- ""
  m <- regmatches(txt, regexec("CONFIANCE[^A-Z]*([A-Z]+)", txt))[[1]]
  if (length(m) == 2 && m[2] %in% c("FAIBLE", "MOYENNE", "ELEVEE")) confiance <- m[2]

  resume <- ""
  m <- regmatches(txt, regexec("RESUME\\W*([^\n]+)", txt))[[1]]
  if (length(m) == 2) resume <- trimws(m[2])

  body <- txt
  if (grepl("RESUME", txt)) {
    body <- sub("(?s)^.*?RESUME[^\n]*\n", "", txt, perl = TRUE)
  }
  list(verdict = verdict, score = score, confiance = confiance,
       resume = resume, body = trimws(body))
}

verdict_style <- function(v) {
  switch(v,
    GO              = list(label = "\u2705 GO \u2013 Lancez-vous",           color = "#1b7f3b"),
    GO_CONDITIONNEL = list(label = "\u26A0\uFE0F GO CONDITIONNEL",           color = "#c77700"),
    NO_GO           = list(label = "\u26D4 NO-GO \u2013 Ne pas se lancer tel quel", color = "#b3261e"),
    list(label = "\u2753 Verdict non determine", color = "#5f6368")
  )
}

confiance_label <- function(c) {
  switch(c, FAIBLE = "faible", MOYENNE = "moyenne", ELEVEE = "elevee", "")
}

# ------------------------------ UI -----------------------------------
ai_consultant_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    tags$style(HTML("
      .ai-plan table { border-collapse: collapse; margin: 10px 0; width: 100%; }
      .ai-plan th, .ai-plan td { border: 1px solid #ccc; padding: 6px 10px; text-align: left; }
      .ai-plan th { background: #f3f4f6; }
      .ai-plan h2 { margin-top: 28px; border-bottom: 2px solid #eee; padding-bottom: 4px; }
      .ai-opts summary { cursor: pointer; color: #2463a6; font-weight: 600; margin: 8px 0; }
    ")),
    h2("Consultant IA : devez-vous lancer un business ?", class = "page-title"),
    p("Le consultant utilise automatiquement les donnees chargees dans l'application ",
      "(statistiques, correlations, regressions, tendances) pour deduire les opportunites ",
      "business, donner un verdict et generer votre plan d'execution."),
    wellPanel(
      uiOutput(ns("data_card")),
      uiOutput(ns("smart_recommendations")),
      div(
        style = "margin: 8px 0 12px 0;",
        actionButton(ns("explain_recs_btn"),
                     "Analyser les Smart Recommendations avec Explainable AI (Gemini)",
                     class = "btn-info",
                     icon = icon("brain"))
      ),
      uiOutput(ns("smart_recommendations_xai")),
      
      tags$hr(),
      
      uiOutput(ns("explainability_panel")),
      tags$details(
        class = "ai-opts",
        tags$summary("Options (facultatif)"),
        textInput(ns("location"), "Ville / pays vise", placeholder = "Ex : Casablanca, Maroc"),
        fluidRow(
          column(7, numericInput(ns("budget"), "Budget de depart (laisser vide si inconnu)", value = NA, min = 0, step = 1000)),
          column(5, selectInput(ns("currency"), "Devise", c("MAD", "EUR", "USD")))
        ),
        textAreaInput(ns("notes"), "Remarques pour le consultant", rows = 2,
                      placeholder = "Ex : je prefere un projet a faible investissement..."),
        textInput(ns("model"), "Modele Gemini", value = "gemini-3.5-flash-lite"),
        if (!nzchar(Sys.getenv("GEMINI_API_KEY"))) {
          passwordInput(ns("api_key"), "Cle API Gemini")
        } else {
          helpText("Cle API detectee (GEMINI_API_KEY).")
        },
        checkboxInput(ns("sample"), "Inclure 5 lignes d'exemple (sinon seul un resume statistique est envoye)", FALSE)
      ),
      actionButton(ns("run"), "Lancer la consultation", class = "btn-primary", width = "100%")
    ),
    tags$details(
      class = "ai-opts",
      tags$summary("Voir l'analyse automatique envoyee au consultant"),
      verbatimTextOutput(ns("profile_text"))
    ),
    br(),
    uiOutput(ns("verdict_card")),
    uiOutput(ns("download_ui")),
    uiOutput(ns("plan_html"))
  )
}

# ---------------------------- SERVEUR --------------------------------
# data        : reactive retournant le data.frame courant de l'application
# source_name : reactive (optionnel) retournant le nom du fichier source
ai_consultant_server <- function(id, data, source_name = NULL, shared_api_key = NULL) {
  moduleServer(id, function(input, output, session) {

    result <- reactiveVal(NULL)
    xai_recs_result <- reactiveVal(NULL)

    get_effective_key <- reactive({
      k_local <- if (!is.null(input$api_key)) trimws(input$api_key) else ""
      if (nzchar(k_local)) return(k_local)
      k_shared <- if (!is.null(shared_api_key)) {
        tryCatch(trimws(shared_api_key()), error = function(e) "")
      } else ""
      if (nzchar(k_shared)) return(k_shared)
      trimws(Sys.getenv("GEMINI_API_KEY", unset = ""))
    })

    # Reinitialiser l'etat XAI quand les donnees changent
    observeEvent(data(), {
      xai_recs_result(NULL)
    }, ignoreInit = TRUE)

    current_source <- reactive({
      if (is.null(source_name)) return(NULL)
      tryCatch(source_name(), error = function(e) NULL)
    })

    profile_r <- reactive({
      
      d <- data()
      
      validate(
        need(
          is.data.frame(d) && nrow(d) > 0,
          "Aucune donnee : chargez un fichier dans l'onglet Exploration."
        )
      )
      
      # Profil statistique existant
      base_profile <- build_data_profile(
        d,
        source_name = current_source(),
        include_sample = isTRUE(input$sample)
      )
      
      # Smart Recommendations
      smart <- build_smart_recommendations(d)
      
      smart_lines <- vapply(
        seq_len(nrow(smart)),
        function(i) {
          paste0(
            "- Priorite : ", smart$Priorite[i],
            " | Constat : ", smart$Constat[i],
            " | Action : ", smart$Recommandation[i]
          )
        },
        character(1)
      )
      
      # Explainable AI
      explain <- build_explainability_report(d)
      
      explain_lines <- vapply(
        seq_len(nrow(explain)),
        function(i) {
          paste0(
            "- ", explain$Indicateur[i],
            " : ", explain$Valeur[i],
            " | Explication : ", explain$Explication[i]
          )
        },
        character(1)
      )
      
      paste(
        base_profile,
        
        "SMART RECOMMENDATIONS :",
        paste(smart_lines, collapse = "\n"),
        
        "EXPLAINABLE AI - EXPLICATION DES INDICATEURS :",
        paste(explain_lines, collapse = "\n"),
        
        sep = "\n\n"
      )
    })

    output$data_card <- renderUI({
      d <- tryCatch(data(), error = function(e) NULL)
      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) {
        return(tags$div(class = "alert alert-warning",
                        "Aucune donnee disponible. Chargez un fichier dans l'onglet Exploration."))
      }
      n_num <- sum(vapply(d, is.numeric, logical(1)))
      tags$div(
        style = "margin-bottom: 10px;",
        tags$strong("Donnees utilisees : "), current_source() %||% "jeu de donnees courant",
        tags$br(),
        sprintf("%s lignes | %d colonnes (%d numeriques, %d autres) | %.1f%% de valeurs manquantes",
                format(nrow(d), big.mark = " "), ncol(d), n_num, ncol(d) - n_num,
                100 * mean(is.na(d)))
      )
    })

    # ============================================================
    # SMART RECOMMENDATIONS - INTERFACE
    # ============================================================
    
    output$smart_recommendations <- renderUI({
      
      d <- tryCatch(data(), error = function(e) NULL)
      
      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) {
        return(NULL)
      }
      
      rec <- build_smart_recommendations(d)
      
      tags$div(
        
        h4("Smart Recommendations"),
        
        p(
          "Recommandations generees automatiquement a partir des donnees."
        ),
        
        tags$ul(
          lapply(
            seq_len(nrow(rec)),
            function(i) {
              
              tags$li(
                
                tags$strong(
                  paste0("[", rec$Priorite[i], "] ")
                ),
                
                tags$strong(rec$Constat[i]),
                
                tags$p(
                  style = "margin: 3px 0 12px 0;",
                  rec$Recommandation[i]
                )
              )
            }
          )
        )
      )
    })
    
    
    # ============================================================
    # EXPLAINABLE AI - INTERFACE
    # ============================================================
    
    output$explainability_panel <- renderUI({
      
      d <- tryCatch(data(), error = function(e) NULL)
      
      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) {
        return(NULL)
      }
      
      report <- build_explainability_report(d)
      
      tags$div(
        
        h4("Explainable AI"),
        
        p(
          "Comprendre les indicateurs et les informations utilises dans l'analyse."
        ),
        
        tags$table(
          class = "table table-bordered table-striped",
          
          tags$thead(
            tags$tr(
              tags$th("Indicateur"),
              tags$th("Valeur"),
              tags$th("Explication")
            )
          ),
          
          tags$tbody(
            lapply(
              seq_len(nrow(report)),
              function(i) {
                
                tags$tr(
                  tags$td(report$Indicateur[i]),
                  tags$td(report$Valeur[i]),
                  tags$td(report$Explication[i])
                )
              }
            )
          )
        )
      )
    })
    
    output$smart_recommendations_xai <- renderUI({
      d <- tryCatch(data(), error = function(e) NULL)
      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) return(NULL)
      res <- xai_recs_result()
      if (is.null(res)) {
        # Affichage immediat du raisonnement structure local avant meme l'appel Gemini
        smart <- build_smart_recommendations(d)
        local_items <- if (exists(".recs_fallback", mode = "function")) {
          list(ok = TRUE, used_ai = FALSE, api_message = NULL, items = .recs_fallback(d, smart))
        } else NULL
        if (is.null(local_items)) return(NULL)
        return(tags$div(
          style = "margin-top:8px;",
          if (exists("render_smart_recommendations_xai_ui", mode = "function")) {
            render_smart_recommendations_xai_ui(local_items)
          }
        ))
      }
      if (exists("render_smart_recommendations_xai_ui", mode = "function")) {
        render_smart_recommendations_xai_ui(res)
      }
    })

    observeEvent(input$explain_recs_btn, {
      d <- tryCatch(data(), error = function(e) NULL)
      req(is.data.frame(d) && nrow(d) > 0)
      if (!exists("explain_recommendations_with_ai", mode = "function")) {
        showNotification("Module explainable_ai.R non charge.", type = "error")
        return()
      }
      key <- get_effective_key()
      if (!nzchar(key)) {
        showNotification(
          "Cle API Gemini manquante : renseignez GEMINI_API_KEY ou saisissez la cle dans Options (mode statistique local affiche).",
          type = "warning", duration = 8
        )
      }
      model <- trimws(input$model %||% "gemini-3.5-flash-lite")
      res <- withProgress(message = "Explainable AI analyse les recommandations...", value = 0.4, {
        smart <- build_smart_recommendations(d)
        explain_recommendations_with_ai(
          df = d,
          smart_recs = smart,
          source_name = current_source(),
          api_key = key,
          model = model
        )
      })
      xai_recs_result(res)
    })

    output$profile_text <- renderText({
      profile_r()
    })

    observeEvent(input$run, {
      key <- get_effective_key()
      if (!nzchar(key)) {
        showNotification("Cle API manquante (GEMINI_API_KEY ou section Options).", type = "error", duration = 8)
        return()
      }

      b <- input$budget
      budget_txt <- if (is.null(b) || is.na(b) || b <= 0) {
        "non precise (propose 3 scenarios : minimal, modere, ambitieux)"
      } else {
        paste(format(b, big.mark = " ", scientific = FALSE), input$currency)
      }
      model <- trimws(input$model %||% "gemini-3.5-flash-lite")

      res <- withProgress(message = "Le consultant analyse vos donnees...", value = 0.3, {
        tryCatch({
          profile <- profile_r()
          user_prompt <- build_user_prompt(profile, input$location, budget_txt, input$notes)
          setProgress(0.5, detail = "Redaction du plan (30 a 90 secondes)")
          txt <- call_gemini(key, model, consultant_system_prompt(), user_prompt)
          parsed <- parse_consultant_response(txt)
          if (!nzchar(parsed$body)) stop("Reponse vide du modele.", call. = FALSE)
          parsed
        }, error = function(e) {
          showNotification(paste("Erreur :", conditionMessage(e)), type = "error", duration = 15)
          NULL
        })
      })
      result(res)
    })

    output$verdict_card <- renderUI({
      r <- result()
      req(r)
      st <- verdict_style(r$verdict)
      cl <- confiance_label(r$confiance)
      tags$div(
        style = sprintf("border-left: 8px solid %s; background: #fafafa; padding: 14px 18px; margin-bottom: 14px; border-radius: 6px;", st$color),
        tags$h3(style = sprintf("margin: 0 0 6px 0; color: %s;", st$color), st$label),
        if (!is.na(r$score)) tags$div(
          style = "margin: 6px 0;",
          tags$strong(sprintf("Score de potentiel : %d / 100", r$score)),
          if (nzchar(cl)) tags$span(style = "color:#65758b; margin-left: 12px;",
                                    paste("| Confiance de l'analyse :", cl)),
          tags$div(style = "background:#e5e7eb; height:10px; border-radius:5px; margin-top:4px;",
                   tags$div(style = sprintf("background:%s; width:%d%%; height:10px; border-radius:5px;", st$color, r$score)))
        ),
        if (nzchar(r$resume)) tags$p(style = "margin: 8px 0 0 0;", r$resume)
      )
    })

    full_markdown <- reactive({
      r <- result()
      req(r)
      st <- verdict_style(r$verdict)
      cl <- confiance_label(r$confiance)
      paste0(
        "# Plan d'execution business\n\n",
        "*Genere le ", format(Sys.Date(), "%d/%m/%Y"), " par le Consultant IA",
        if (!is.null(current_source())) paste0(" a partir de : ", current_source()) else "", "*\n\n",
        "**Verdict : ", st$label, "**",
        if (!is.na(r$score)) paste0(" | **Score : ", r$score, "/100**") else "",
        if (nzchar(cl)) paste0(" | **Confiance : ", cl, "**") else "", "\n\n",
        if (nzchar(r$resume)) paste0("> ", r$resume, "\n\n") else "",
        "---\n\n",
        r$body, "\n\n",
        "---\n*Avis genere par IA a partir d'un resume statistique de vos donnees. ",
        "Il ne remplace pas une etude de marche reelle ni un conseil juridique ou financier professionnel.*\n"
      )
    })

    output$plan_html <- renderUI({
      req(result())
      tags$div(class = "ai-plan", HTML(commonmark::markdown_html(full_markdown(), extensions = TRUE)))
    })

    output$download_ui <- renderUI({
      req(result())
      downloadButton(session$ns("download_md"), "Telecharger le plan (.md)", class = "btn-success")
    })

    output$download_md <- downloadHandler(
      filename = function() paste0("plan_execution_business_", format(Sys.Date(), "%Y%m%d"), ".md"),
      content = function(file) {
        writeLines(enc2utf8(full_markdown()), file, useBytes = TRUE)
      }
    )
  })
}
