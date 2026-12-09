
# Ajoute un paragraphe formate
ajouter_texte <- function(doc, texte, gras = FALSE, italique = FALSE,
                          taille = 11, align = "left") {
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(texte, prop = officer::fp_text(
      bold = gras, italic = italique,
      font.family = "Times New Roman", font.size = taille)),
    fp_p = officer::fp_par(text.align = align)))
}

#' Generer un rapport Word complet pour une etude
#'
#' Importe les donnees, choisit et verifie automatiquement les tests,
#' produit tableaux et figures, puis assemble un document Word.
#'
#' @param chemin_donnees Chemin d'un fichier .xlsx, .xls ou .csv
#'   (\code{NULL} si \code{donnees} est fourni).
#' @param donnees data.frame deja charge (alternative a \code{chemin_donnees}).
#' @param nom_feuille Feuille Excel a lire (nom ou numero).
#' @param variable_groupe Nom de la colonne definissant les groupes.
#' @param variables_cat Noms des variables categorielles.
#' @param variables_quanti Noms des variables quantitatives.
#' @param fichier_sortie Nom du fichier .docx.
#' @param dossier_sortie Dossier de sortie.
#' @param titre_rapport Titre du rapport.
#' @param garder_figures Conserver les PNG dans \code{dossier_sortie/figures}.
#' @return Le chemin du rapport (invisible).
#' @examples
#' \dontrun{
#' generer_rapport(donnees = donnees_exemple(),
#'                 variable_groupe = "region",
#'                 variables_cat = c("sexe", "niveau", "satisfaction"),
#'                 variables_quanti = c("age", "revenu", "score"))
#' }
#' @export
generer_rapport <- function(chemin_donnees = NULL, donnees = NULL,
                            nom_feuille = 1,
                            variable_groupe,
                            variables_cat = character(0),
                            variables_quanti = character(0),
                            fichier_sortie = "Rapport_Analyses.docx",
                            dossier_sortie = ".",
                            titre_rapport = "Rapport d'analyses statistiques",
                            garder_figures = FALSE) {
  # --- 1. Import ---
  if (is.null(donnees)) {
    if (is.null(chemin_donnees)) stop("Fournir 'chemin_donnees' ou 'donnees'.")
    ext <- tolower(tools::file_ext(chemin_donnees))
    donnees <- if (ext == "csv") {
      d <- utils::read.csv(chemin_donnees, stringsAsFactors = FALSE, check.names = FALSE)
      if (ncol(d) == 1) d <- utils::read.csv2(chemin_donnees, stringsAsFactors = FALSE,
                                              check.names = FALSE)
      d
    } else if (ext %in% c("xlsx", "xls")) {
      as.data.frame(readxl::read_excel(chemin_donnees, sheet = nom_feuille))
    } else stop("Format non pris en charge : ", ext)
  }
  donnees <- as.data.frame(donnees)
  names(donnees) <- trimws(names(donnees))

  if (!variable_groupe %in% names(donnees))
    stop("Variable de groupe introuvable : ", variable_groupe)
  manq <- setdiff(c(variables_cat, variables_quanti), names(donnees))
  if (length(manq)) warning("Variables ignorees (introuvables) : ", paste(manq, collapse = ", "))
  variables_cat    <- intersect(variables_cat, names(donnees))
  variables_quanti <- intersect(variables_quanti, names(donnees))

  donnees <- donnees[!is.na(donnees[[variable_groupe]]), , drop = FALSE]
  donnees$groupe <- factor(donnees[[variable_groupe]])
  noms_g   <- levels(donnees$groupe)
  entetes_g <- sprintf("%s (n = %d)", noms_g, as.integer(table(donnees$groupe)[noms_g]))

  dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)
  dossier_fig <- if (garder_figures) file.path(dossier_sortie, "figures") else
    file.path(tempdir(), "statreport_figures")
  dir.create(dossier_fig, recursive = TRUE, showWarnings = FALSE)

  # --- 2. Blocs, tableaux ---
  blocs_quanti <- lapply(variables_quanti, function(v)
    bloc_quantitative(donnees[[v]], donnees$groupe, v))
  blocs_cat <- lapply(variables_cat, function(v)
    bloc_categorielle(donnees[[v]], donnees$groupe, v))

  # --- 3. Document Word ---
  doc <- officer::read_docx()
  doc <- ajouter_texte(doc, titre_rapport, gras = TRUE, taille = 14, align = "center")
  doc <- ajouter_texte(doc, sprintf("Comparaison selon la variable : %s (%d groupes, N = %d)",
                                    variable_groupe, length(noms_g), nrow(donnees)),
                       italique = TRUE, align = "center")
  doc <- ajouter_texte(doc, "")
  doc <- ajouter_texte(doc, "M\u00e9thodes statistiques", gras = TRUE, taille = 12)
  doc <- ajouter_texte(doc, paste(
    "Pour chaque variable quantitative, la normalit\u00e9 (Shapiro-Wilk) et l'homog\u00e9n\u00e9it\u00e9",
    "des variances (Levene) sont v\u00e9rifi\u00e9es dans chaque groupe, puis le test adapt\u00e9 est",
    "appliqu\u00e9 : t de Welch / Wilcoxon-Mann-Whitney (2 groupes) ; ANOVA, ANOVA de Welch ou",
    "Kruskal-Wallis (3 groupes ou plus). Les variables cat\u00e9gorielles sont compar\u00e9es par",
    "le khi-deux, ou le test exact de Fisher lorsque des effectifs th\u00e9oriques sont inf\u00e9rieurs",
    "\u00e0 5. Seuil de signification : 5 %."))
  doc <- ajouter_texte(doc, "")

  n_tab <- 0; n_fig <- 0
  note <- "* p < 0,05 ; ** p < 0,01 ; *** p < 0,001 ; ns : non significatif."

  if (length(blocs_quanti)) {
    n_tab <- n_tab + 1
    doc <- ajouter_texte(doc, "Variables quantitatives", gras = TRUE, taille = 12)
    doc <- ajouter_texte(doc, paste0("Tableau ", n_tab, " : variables quantitatives selon ",
                                     variable_groupe, "."), italique = TRUE)
    doc <- flextable::body_add_flextable(doc, construire_ft(blocs_quanti, noms_g, entetes_g))
    doc <- ajouter_texte(doc, note, italique = TRUE, taille = 9)
    for (v in variables_quanti) {
      n_fig <- n_fig + 1
      f <- file.path(dossier_fig, paste0("boxplot_", n_fig, ".png"))
      p <- graphique_boxplot(donnees, v, "groupe",
                             titre = paste(v, "selon", variable_groupe), ylab = v)
      enregistrer_graphique(p, f, 6.5, 4.4)
      doc <- officer::body_add_img(doc, f, width = 6, height = 4.06)
      doc <- ajouter_texte(doc, paste0("Figure ", n_fig, " : ", v, " selon ", variable_groupe, "."),
                           italique = TRUE, align = "center")
    }
  }

  if (length(blocs_cat)) {
    n_tab <- n_tab + 1
    doc <- ajouter_texte(doc, "Variables cat\u00e9gorielles", gras = TRUE, taille = 12)
    doc <- ajouter_texte(doc, paste0("Tableau ", n_tab, " : variables cat\u00e9gorielles selon ",
                                     variable_groupe, " (n et % en colonne)."), italique = TRUE)
    doc <- flextable::body_add_flextable(doc, construire_ft(blocs_cat, noms_g, entetes_g))
    doc <- ajouter_texte(doc, note, italique = TRUE, taille = 9)
    for (v in variables_cat) {
      n_fig <- n_fig + 1
      f <- file.path(dossier_fig, paste0("barres_", n_fig, ".png"))
      p <- graphique_barres_pct(donnees, v, "groupe",
                                titre = paste(v, "selon", variable_groupe))
      enregistrer_graphique(p, f, 7, 4.2)
      doc <- officer::body_add_img(doc, f, width = 6, height = 3.6)
      doc <- ajouter_texte(doc, paste0("Figure ", n_fig, " : ", v, " selon ", variable_groupe, "."),
                           italique = TRUE, align = "center")
    }
  }

  chemin <- file.path(dossier_sortie, fichier_sortie)
  print(doc, target = chemin)
  message("Rapport genere : ", normalizePath(chemin))
  invisible(chemin)
}

