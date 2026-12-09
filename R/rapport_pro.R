
importer_donnees <- function(chemin, nom_feuille = 1) {
  ext <- tolower(tools::file_ext(chemin))
  if (ext == "csv") {
    d <- utils::read.csv(chemin, stringsAsFactors = FALSE, check.names = FALSE)
    if (ncol(d) == 1) d <- utils::read.csv2(chemin, stringsAsFactors = FALSE, check.names = FALSE)
    d
  } else if (ext %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(chemin, sheet = nom_feuille))
  } else stop("Format non pris en charge : ", ext)
}

ajouter_titre <- function(doc, texte) ajouter_texte(doc, texte, gras = TRUE, taille = 12)

#' Page de garde institutionnelle
#'
#' @param gabarit Chemin d'un .docx modele (NULL = document vierge).
#' @param institution Nom de l'institution.
#' @param logo Chemin d'un logo PNG/JPEG.
#' @param titre Titre principal.
#' @param soustitre Sous-titre.
#' @return Objet docx.
#' @export
rapport_institutionnel <- function(gabarit = NULL, institution = NULL, logo = NULL,
                                   titre = "Rapport d'analyses", soustitre = NULL) {
  doc <- if (!is.null(gabarit)) officer::read_docx(gabarit) else officer::read_docx()
  if (!is.null(logo) && file.exists(logo))
    doc <- officer::body_add_img(doc, logo, width = 1.6, height = 0.8)
  if (!is.null(institution))
    doc <- officer::body_add_fpar(doc, officer::fpar(
      officer::ftext(institution, prop = officer::fp_text(bold = TRUE, font.size = 14)),
      fp_p = officer::fp_par(text.align = "center")))
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(titre, prop = officer::fp_text(bold = TRUE, font.size = 16)),
    fp_p = officer::fp_par(text.align = "center")))
  if (!is.null(soustitre))
    doc <- officer::body_add_fpar(doc, officer::fpar(
      officer::ftext(soustitre, prop = officer::fp_text(italic = TRUE, font.size = 12)),
      fp_p = officer::fp_par(text.align = "center")))
  doc
}

tableau_resultats <- function(res) {
  do.call(rbind, lapply(res, function(r) {
    e <- r$eff
    data.frame(
      "Variable" = r$variable,
      "Test" = r$test,
      "p" = vapply(r$p, fmt_p, character(1)),
      "q" = vapply(r$q, fmt_p, character(1)),
      "Effet" = if (is.null(e)) "-" else e$mesure[1],
      "Valeur" = if (is.null(e)) "-" else fmt_ic(e$valeur[1], e$ic_bas[1], e$ic_haut[1]),
      "Interpr\u00e9tation" = if (is.null(e)) "-" else e$interpretation[1],
      stringsAsFactors = FALSE, check.names = FALSE)
  }))
}

#' Rapport Word professionnel de l'etude
#'
#' Page de garde, resume, qualite des donnees, plan d'analyses, descriptif,
#' resultats avec tailles d'effet et correction BH, figures avec lettres,
#' comparaisons deux a deux, limites et journal de reproductibilite.
#'
#' @param donnees data.frame (ou NULL si chemin_donnees).
#' @param chemin_donnees Chemin csv ou xlsx.
#' @param nom_feuille Feuille Excel.
#' @param variable_groupe Colonne de groupe.
#' @param variables_cat Variables categorielles.
#' @param variables_quanti Variables quantitatives.
#' @param plan Chemin d'un YAML, liste lue par lire_plan(), ou NULL.
#' @param titre Titre du rapport.
#' @param soustitre Sous-titre (NULL = automatique).
#' @param auteur Auteur (optionnel).
#' @param institution Institution (optionnel).
#' @param logo Logo (optionnel).
#' @param gabarit Gabarit .docx (optionnel).
#' @param fichier Nom du fichier Word.
#' @param dossier Dossier de sortie.
#' @param graine Graine des bootstraps.
#' @param seuil_alpha Seuil de signification.
#' @param posthoc Calculer les comparaisons deux a deux.
#' @param tailles_effet Calculer les tailles d'effet.
#' @param audit Inclure l'audit de qualite.
#' @param journal Ecrire le journal JSON et l'annexe.
#' @return Chemin du rapport (invisible).
#' @export
generer_rapport_pro <- function(donnees = NULL, chemin_donnees = NULL, nom_feuille = 1,
                                variable_groupe, variables_cat = character(0),
                                variables_quanti = character(0), plan = NULL,
                                titre = "Rapport d'analyses statistiques", soustitre = NULL,
                                auteur = NULL, institution = NULL, logo = NULL, gabarit = NULL,
                                fichier = "Rapport_Professionnel.docx", dossier = ".",
                                graine = 2026, seuil_alpha = 0.05,
                                posthoc = TRUE, tailles_effet = TRUE,
                                audit = TRUE, journal = TRUE) {
  checkmate::assert_string(variable_groupe)
  checkmate::assert_number(seuil_alpha, lower = 0, upper = 1)

  if (is.null(donnees)) {
    if (is.null(chemin_donnees)) stop("Fournir 'donnees' ou 'chemin_donnees'.")
    donnees <- importer_donnees(chemin_donnees, nom_feuille)
  }
  donnees <- as.data.frame(donnees)
  names(donnees) <- trimws(names(donnees))
  checkmate::assert_choice(variable_groupe, names(donnees))
  manq <- setdiff(c(variables_cat, variables_quanti), names(donnees))
  if (length(manq)) warning("Variables ignorees (introuvables) : ", paste(manq, collapse = ", "))
  variables_cat <- intersect(variables_cat, names(donnees))
  variables_quanti <- intersect(variables_quanti, names(donnees))

  donnees <- donnees[!is.na(donnees[[variable_groupe]]), , drop = FALSE]
  donnees$groupe <- factor(donnees[[variable_groupe]])
  g <- donnees$groupe
  noms_g <- levels(g)
  if (length(noms_g) < 2) stop("La variable de groupe doit comporter au moins 2 modalit\u00e9s.")
  entetes_g <- sprintf("%s (n = %d)", noms_g, as.integer(table(g)[noms_g]))

  if (is.character(plan)) plan <- lire_plan(plan)
  tab_plan <- if (!is.null(plan)) plan_analyses(plan, donnees) else NULL

  dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  dossier_fig <- file.path(tempdir(), "statreport_pro")
  dir.create(dossier_fig, recursive = TRUE, showWarnings = FALSE)

  donnees_std <- donnees[, names(donnees) != "groupe", drop = FALSE]
  audit_res <- if (audit) audit_donnees(donnees_std, variable_groupe) else NULL

  res <- list()
  for (v in variables_quanti) {
    x <- suppressWarnings(as.numeric(donnees[[v]]))
    cond <- verifier_conditions(x, g)
    bloc <- bloc_quantitative(x, g, v)
    eff <- if (tailles_effet) tryCatch(taille_effet(x, g, "quanti", test = cond$test_recommande),
                                       error = function(e) NULL) else NULL
    ph <- if (posthoc) tryCatch(posthoc_quanti(x, g, test = cond$test_recommande, alpha = seuil_alpha),
                                error = function(e) NULL) else NULL
    res[[v]] <- list(type = "quanti", variable = v, bloc = bloc, p = bloc$p,
                     test = bloc$test, eff = eff, ph = ph)
  }
  for (v in variables_cat) {
    x <- donnees[[v]]
    bloc <- bloc_categorielle(x, g, v)
    eff <- if (tailles_effet) tryCatch(taille_effet(x, g, "cat"), error = function(e) NULL) else NULL
    res[[v]] <- list(type = "cat", variable = v, bloc = bloc, p = bloc$p,
                     test = bloc$test, eff = eff, ph = NULL)
  }

  p_brut <- vapply(res, function(r) as.numeric(r$p)[1], numeric(1))
  q_val <- stats::p.adjust(p_brut, method = "BH")
  for (i in seq_along(res)) res[[i]]$q <- q_val[i]
  n_sig <- sum(q_val < seuil_alpha, na.rm = TRUE)

  if (is.null(soustitre)) soustitre <- sprintf("Comparaison selon : %s (N = %d)",
                                               variable_groupe, nrow(donnees))
  doc <- rapport_institutionnel(gabarit = gabarit, institution = institution, logo = logo,
                                titre = titre, soustitre = soustitre)
  if (!is.null(auteur)) doc <- ajouter_texte(doc, auteur, align = "center")
  doc <- ajouter_texte(doc, paste("Date :", format(Sys.Date(), "%d/%m/%Y")), align = "center")
  doc <- officer::body_add_break(doc)

  doc <- ajouter_titre(doc, "R\u00e9sum\u00e9")
  doc <- ajouter_texte(doc, sprintf(
    "%d variable(s) analys\u00e9e(s) selon %s (N = %d). %d r\u00e9sultat(s) restent significatifs apr\u00e8s correction de Benjamini-Hochberg (q < %s).",
    length(res), variable_groupe, nrow(donnees), n_sig, fmt_num(seuil_alpha, 2)))

  doc <- ajouter_titre(doc, "M\u00e9thodes statistiques")
  doc <- ajouter_texte(doc, paste(
    "Pour chaque variable quantitative, la normalit\u00e9 (Shapiro-Wilk) et l'homog\u00e9n\u00e9it\u00e9",
    "des variances (Levene) sont v\u00e9rifi\u00e9es dans chaque groupe, puis le test adapt\u00e9 est",
    "appliqu\u00e9 (t de Welch, Wilcoxon-Mann-Whitney, ANOVA, ANOVA de Welch ou Kruskal-Wallis).",
    "Les variables cat\u00e9gorielles sont compar\u00e9es par le khi-deux ou le test exact de Fisher.",
    "Les tailles d'effet sont accompagn\u00e9es d'un intervalle de confiance bootstrap \u00e0 95 %.",
    "Les comparaisons deux \u00e0 deux utilisent Dunn (correction de Holm), Tukey HSD ou Games-Howell",
    "selon le test retenu. La correction de Benjamini-Hochberg s'applique \u00e0 l'ensemble des tests.",
    "Seuil de signification : 5 %."))

  if (!is.null(audit_res)) {
    doc <- ajouter_titre(doc, "1. Qualit\u00e9 des donn\u00e9es")
    doc <- ajouter_texte(doc, sprintf("Score de qualit\u00e9 : %s / 100.",
                                      fmt_num(audit_res$score_qualite, 1)))
    for (pb in audit_res$problemes) doc <- ajouter_texte(doc, paste0("Point d'attention : ", pb))
    syn <- audit_res$synthese[, c("variable", "type", "n_manquants",
                                  "taux_renseignement", "valeurs_aberrantes")]
    names(syn) <- c("Variable", "Type", "Manquants", "Taux de renseignement", "Valeurs aberrantes")
    doc <- flextable::body_add_flextable(doc, style_ft(flextable::flextable(syn)))
  }

  if (!is.null(tab_plan)) {
    doc <- ajouter_titre(doc, "2. Plan d'analyses")
    doc <- flextable::body_add_flextable(doc, style_ft(flextable::flextable(tab_plan)))
  }

  doc <- ajouter_titre(doc, "3. Caract\u00e9ristiques et r\u00e9sultats")
  doc <- ajouter_texte(doc, "Tableau 1 : statistiques descriptives par groupe.", italique = TRUE)
  blocs <- lapply(res, function(r) r$bloc)
  doc <- flextable::body_add_flextable(doc, construire_ft(blocs, noms_g, entetes_g))
  doc <- ajouter_texte(doc, "* p < 0,05 ; ** p < 0,01 ; *** p < 0,001 ; ns : non significatif.",
                       italique = TRUE, taille = 9)
  doc <- ajouter_texte(doc, "Tableau 2 : tests, p-values, q-values (BH), tailles d'effet et interpr\u00e9tation.",
                       italique = TRUE)
  doc <- flextable::body_add_flextable(doc, style_ft(flextable::flextable(tableau_resultats(res))))

  doc <- ajouter_titre(doc, "4. Figures")
  i_fig <- 0
  for (r in res[vapply(res, function(r) r$type == "quanti", logical(1))]) {
    i_fig <- i_fig + 1
    lettres <- if (!is.null(r$ph)) r$ph$lettres else NULL
    p <- graphique_boxplot_lettres(donnees, r$variable, "groupe", lettres = lettres,
                                   titre = paste(r$variable, "selon", variable_groupe),
                                   ylab = r$variable)
    f <- file.path(dossier_fig, paste0("box_", i_fig, ".png"))
    enregistrer_graphique(p, f, 6.5, 4.4)
    doc <- officer::body_add_img(doc, f, width = 6, height = 4.06)
    doc <- ajouter_texte(doc, sprintf(
      "Figure %d : %s selon %s. Les groupes partageant une lettre ne diff\u00e8rent pas significativement.",
      i_fig, r$variable, variable_groupe), italique = TRUE, align = "center")
  }

  forest <- do.call(rbind, lapply(res, function(r) {
    if (is.null(r$eff)) return(NULL)
    data.frame(label = r$variable, valeur = r$eff$valeur[1],
               ic_bas = r$eff$ic_bas[1], ic_haut = r$eff$ic_haut[1],
               stringsAsFactors = FALSE)
  }))
  if (!is.null(forest)) forest <- forest[is.finite(forest$valeur), , drop = FALSE]
  if (!is.null(forest) && nrow(forest) > 0) {
    i_fig <- i_fig + 1
    f <- file.path(dossier_fig, "forest.png")
    enregistrer_graphique(graphique_forest(forest), f, 6.5, max(3, 0.5 * nrow(forest) + 1.5))
    doc <- officer::body_add_img(doc, f, width = 6, height = max(2.5, 0.5 * nrow(forest) + 1.2))
    doc <- ajouter_texte(doc, sprintf("Figure %d : tailles d'effet et intervalles de confiance \u00e0 95 %%.", i_fig),
                         italique = TRUE, align = "center")
  }

  for (r in res[vapply(res, function(r) r$type == "cat", logical(1))]) {
    i_fig <- i_fig + 1
    p <- graphique_barres_empilees(donnees, r$variable, "groupe",
                                   titre = paste(r$variable, "selon", variable_groupe))
    f <- file.path(dossier_fig, paste0("barres_", i_fig, ".png"))
    enregistrer_graphique(p, f, 7, 4.2)
    doc <- officer::body_add_img(doc, f, width = 6, height = 3.6)
    doc <- ajouter_texte(doc, sprintf("Figure %d : %s selon %s.", i_fig, r$variable, variable_groupe),
                         italique = TRUE, align = "center")
  }

  ph_list <- Filter(function(r) !is.null(r$ph), res)
  if (length(ph_list)) {
    doc <- ajouter_titre(doc, "5. Comparaisons deux \u00e0 deux")
    for (r in ph_list) {
      tab <- r$ph$table
      doc <- ajouter_texte(doc, sprintf("%s : m\u00e9thode %s.", r$variable, r$ph$methode), italique = TRUE)
      tab_ph <- data.frame(
        "Comparaison" = tab$comparaison,
        "p ajust\u00e9e" = vapply(tab$p_ajustee, fmt_p, character(1)),
        stringsAsFactors = FALSE, check.names = FALSE)
      doc <- flextable::body_add_flextable(doc, style_ft(flextable::flextable(tab_ph)))
      lettres_txt <- paste(names(r$ph$lettres), r$ph$lettres, sep = " : ", collapse = " ; ")
      doc <- ajouter_texte(doc, paste("Lettres :", lettres_txt))
    }
  }

  doc <- ajouter_titre(doc, "6. Limites")
  doc <- ajouter_texte(doc, paste(
    "Ce rapport d\u00e9crit des associations observ\u00e9es ; il ne permet pas de conclure \u00e0 une causalit\u00e9.",
    "Les r\u00e9sultats d\u00e9pendent de la qualit\u00e9 des donn\u00e9es signal\u00e9e dans la section 1.",
    "Les comparaisons non ajust\u00e9es pour des covariables doivent \u00eatre interpr\u00e9t\u00e9es avec prudence."))

  if (journal) {
    jr <- creer_journal(donnees_std, graine = graine,
      parametres = list(variable_groupe = variable_groupe, variables_cat = variables_cat,
                        variables_quanti = variables_quanti, seuil_alpha = seuil_alpha,
                        correction = "Benjamini-Hochberg", posthoc = posthoc,
                        tailles_effet = tailles_effet),
      dossier_sortie = dossier)
    doc <- ajouter_titre(doc, "Annexe : reproductibilit\u00e9")
    doc <- ajouter_texte(doc, sprintf(
      "Journal enregistr\u00e9 : journal_reproductibilite.json. Empreinte SHA-256 des donn\u00e9es : %s.",
      substr(jr$empreinte_donnees_sha256, 1, 16)))
  }

  chemin <- file.path(dossier, fichier)
  print(doc, target = chemin)
  message("Rapport professionnel g\u00e9n\u00e9r\u00e9 : ", normalizePath(chemin))
  invisible(chemin)
}

