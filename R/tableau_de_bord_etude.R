#' Tableau de bord d'etude (HTML et Word), avec interpretations
#'
#' A partir du resultat de assistant_etude(), produit un rapport au style d'un
#' memoire : synthese, interpretations en francais, graphiques et tableaux
#' d'effectifs, en page HTML et en document Word. Un document Word modele
#' (par exemple le chapitre 3 de votre memoire) peut servir de reference pour
#' les styles : titres, corps de texte, legendes et marges sont alors repris.
#' Quand un groupe compte moins de 5 repondants, le rapport ajoute une analyse
#' de sensibilite sans ce groupe et presente les deux resultats cote a cote.
#' Le rendu demande Quarto.
#'
#' @param resultats Liste renvoyee par assistant_etude().
#' @param dossier Dossier de sortie (rapport.qmd, donnees.rds, style.css).
#' @param titre Titre du rapport.
#' @param auteur Nom affiche comme auteur.
#' @param couleur Couleur des barres (hexadecimal), par defaut gris fonce.
#' @param modele_word Chemin d'un document Word (.docx) servant de modele de styles.
#' @param rendre Logique. TRUE pour produire le HTML et le Word avec Quarto.
#' @param libelles Vecteur nomme de libelles courts pour les phrases
#'   d'interpretation : le nom est celui de la variable, la valeur est le texte
#'   insere apres "entre", par exemple c(site = "le site").
#' @param chapitre Numero de chapitre pour numeroter les sections, par exemple
#'   "III" donne "III.1.", "III.2.". NULL pour ne pas numeroter.
#' @return Chemin du fichier .qmd, ou du .html si le rendu a reussi (invisiblement).
#' @examples
#' \dontrun{
#' res <- assistant_etude(donnees = d, interactif = FALSE, objectifs = list(
#'   list(texte = "comparer la diarrhee selon le site", variable = "x", groupe = "y")))
#' tableau_de_bord_etude(res, dossier = "rapport", modele_word = "memoire_chapitre3.docx",
#'                       libelles = c(x = "la diarrhee", y = "le site"), chapitre = "III")
#' }
#' @export
tableau_de_bord_etude <- function(resultats, dossier = "tableau_de_bord",
                                  titre = "Conditions de vie et acc\u00e8s aux services",
                                  auteur = "Ir. Fazili Bagalwa Ars\u00e8ne",
                                  couleur = "#404040", modele_word = NULL, rendre = TRUE,
                                  libelles = NULL, chapitre = NULL) {
  if (is.null(resultats$resultats)) {
    stop("Fournissez le resultat de assistant_etude().", call. = FALSE)
  }
  checkmate::assert_string(couleur, pattern = "^#[0-9A-Fa-f]{6}$")
  checkmate::assert_character(libelles, null.ok = TRUE, names = "named")
  if (!is.null(chapitre)) checkmate::assert_string(chapitre)

  dictionnaire <- attr(resultats$donnees, "dictionnaire")
  analyses <- list()
  for (k in seq_along(resultats$resultats)) {
    res <- resultats$resultats[[k]]
    if (is.null(res)) next
    obj <- resultats$objectifs[[k]]
    analyses[[length(analyses) + 1]] <- preparer_analyse(
      res, obj$texte,
      libelle_phrase(obj$variable, dictionnaire, libelles),
      libelle_phrase(obj$groupe, dictionnaire, libelles))
  }
  if (length(analyses) == 0) {
    stop("Aucune analyse categorielle a presenter.", call. = FALSE)
  }

  dir.create(dossier, showWarnings = FALSE, recursive = TRUE)
  saveRDS(list(couleur = couleur, chapitre = chapitre, analyses = analyses),
          file.path(dossier, "donnees.rds"))
  avec_word <- !is.null(modele_word)
  if (avec_word) {
    checkmate::assert_file_exists(modele_word)
    file.copy(modele_word, file.path(dossier, "modele_memoire.docx"), overwrite = TRUE)
  }
  ecrire_utf8(gabarit_qmd(titre, auteur, couleur, avec_word),
              file.path(dossier, "rapport.qmd"))
  ecrire_utf8(gabarit_css(couleur), file.path(dossier, "style.css"))

  qmd <- file.path(dossier, "rapport.qmd")
  if (!rendre) return(invisible(qmd))
  html <- rendre_quarto(dossier, "rapport.qmd")
  invisible(if (is.null(html)) qmd else html)
}

# Elements d'une analyse pour le gabarit.
# Si un groupe compte moins de `seuil_effectif` repondants, une analyse de
# sensibilite sans ce groupe est calculee en plus de l'analyse principale.
preparer_analyse <- function(res, texte, nom_mesure, nom_groupe, seuil_effectif = 5) {
  m <- unclass(res$tableau)
  positif <- if ("Oui" %in% rownames(m)) "Oui" else rownames(m)[nrow(m)]
  effectifs <- colSums(m)
  prop <- as.numeric(m[positif, ] / effectifs)
  rares <- effectifs < seuil_effectif
  sensibilite <- NULL
  if (any(rares) && sum(!rares) >= 2) {
    sensibilite <- analyse_sensibilite(m, rares, res, nom_mesure, nom_groupe)
  }
  list(
    titre = texte,
    methode = res$methode,
    p = res$p_value,
    p_txt = fr_p(res$p_value),
    v_txt = if (is.null(res$v_cramer) || is.na(res$v_cramer)) "-" else fr_num(res$v_cramer),
    interpretation = interpreter_categoriel(res, nom_mesure, nom_groupe),
    tableau = data.frame(Reponse = rownames(m), as.data.frame.matrix(m),
                         check.names = FALSE, stringsAsFactors = FALSE),
    prop = data.frame(groupe = colnames(m), prop = prop, n = as.numeric(effectifs),
                      stringsAsFactors = FALSE),
    positif = positif,
    sensibilite = sensibilite
  )
}

# Analyse de sensibilite : meme test, sans les groupes a tres faible effectif.
analyse_sensibilite <- function(m, rares, res, nom_mesure, nom_groupe) {
  m2 <- m[, !rares, drop = FALSE]
  if (nrow(m2) < 2 || ncol(m2) < 2) return(NULL)
  df <- as.data.frame(as.table(m2), stringsAsFactors = FALSE)
  idx <- rep(seq_len(nrow(df)), df$Freq)
  res2 <- tryCatch(tester_categoriel_complet(df[[1]][idx], df[[2]][idx]),
                   error = function(e) NULL)
  if (is.null(res2)) return(NULL)
  list(
    retires = paste0(colnames(m)[rares], " (n = ", colSums(m)[rares], ")"),
    interpretation = interpreter_categoriel(res2, nom_mesure, nom_groupe),
    resume = rbind(
      ligne_resume("Tous les groupes", res, sum(m)),
      ligne_resume("Groupes de moins de 5 retir\u00e9s", res2, sum(m2)))
  )
}

# Une ligne du tableau comparant l'analyse principale et la sensibilite.
ligne_resume <- function(analyse, res, n) {
  data.frame(
    Analyse = analyse,
    N = as.integer(n),
    Test = res$methode,
    `Khi-deux` = if (is.null(res$statistique_chi2)) "-" else fr_num(res$statistique_chi2),
    ddl = if (is.null(res$ddl)) "-" else as.character(res$ddl),
    p = fr_p(res$p_value),
    `V de Cramer` = if (is.null(res$v_cramer) || is.na(res$v_cramer)) "-" else fr_num(res$v_cramer),
    check.names = FALSE, stringsAsFactors = FALSE)
}

# Libelle lisible : question d'origine Kobo sans numero, ou nom court a defaut.
libelle_variable <- function(nom, dictionnaire) {
  if (is.null(dictionnaire)) return(nom)
  i <- match(nom, dictionnaire$nom)
  if (is.na(i)) return(nom)
  sub("^[0-9]+\\.[[:space:]]*", "", dictionnaire$origine[i])
}

# Libelle pour une phrase : libelle court fourni, sinon la question d'origine
# entre guillemets, sans le point d'interrogation final.
libelle_phrase <- function(nom, dictionnaire, libelles = NULL) {
  if (!is.null(libelles) && nom %in% names(libelles)) {
    return(unname(libelles[[nom]]))
  }
  l <- libelle_variable(nom, dictionnaire)
  l <- trimws(sub("[[:space:]]*\\?[[:space:]]*$", "", l))
  paste0("\u00ab ", l, " \u00bb")
}

gabarit_qmd <- function(titre, auteur, couleur, avec_word = FALSE) {
  lignes <- c(
  "---",
  "title: \"__TITRE__\"",
  "author: \"__AUTEUR__\"",
  "date: today",
  "lang: fr",
  "format:",
  "  html:",
  "    toc: false",
  "    embed-resources: true",
  "    css: style.css",
  "__DOCX__",
  "execute:",
  "  echo: false",
  "  warning: false",
  "  message: false",
  "---",
  "",
  "Ce tableau de bord pr\u00e9sente les analyses de l'\u00e9tude : synth\u00e8se, interpr\u00e9tations, graphiques et tableaux d'effectifs.",
  "",
  "```{r}",
  "#| label: prep",
  "library(ggplot2)",
  "d <- readRDS('donnees.rds')",
  "couleur <- d$couleur",
  "```",
  "",
  "```{r}",
  "#| label: fonctions",
  "tableau_md <- function(df) {",
  "  df[] <- lapply(df, as.character)",
  "  al <- c('l', rep('c', ncol(df) - 1))",
  "  w <- vapply(seq_along(df), function(j) max(nchar(c(names(df)[j], df[[j]])), 4), numeric(1))",
  "  w <- pmax(round(80 * w / sum(w)), 10)",
  "  traits <- vapply(seq_along(df), function(j) {",
  "    tir <- strrep('-', w[j])",
  "    if (al[j] == 'l') paste0(':', tir) else paste0(':', tir, ':')",
  "  }, character(1))",
  "  ligne <- function(x) paste0('| ', paste(x, collapse = ' | '), ' |')",
  "  cat(ligne(names(df)), '\\n', sep = '')",
  "  cat('|', paste(traits, collapse = '|'), '|\\n', sep = '')",
  "  for (i in seq_len(nrow(df))) cat(ligne(vapply(df, function(col) col[i], character(1))), '\\n', sep = '')",
  "  cat('\\n&nbsp;\\n\\n')",
  "}",
  "legende <- function(style, texte) {",
  "  cat('::: {custom-style=\"', style, '\"}\\n', texte, '\\n:::\\n\\n', sep = '')",
  "}",
  "etiquettes <- function(g, n) {",
  "  court <- vapply(g, function(s) paste(strwrap(s, 14), collapse = '\\n'), character(1))",
  "  paste0(court, '\\n(n = ', n, ')')",
  "}",
  "graphique <- function(a) {",
  "  p <- a$prop",
  "  p$groupe <- factor(p$groupe, levels = p$groupe)",
  "  p$rare <- p$n < 5",
  "  ggplot(p, aes(x = groupe, y = prop, fill = rare)) +",
  "    geom_col(width = 0.55) +",
  "    scale_fill_manual(values = c('FALSE' = couleur, 'TRUE' = '#BFBFBF'), guide = 'none') +",
  "    geom_text(aes(label = paste0(round(100 * prop), ' %')), vjust = -0.5, size = 4, family = 'serif') +",
  "    scale_x_discrete(labels = etiquettes(levels(p$groupe), p$n)) +",
  "    scale_y_continuous(limits = c(0, 1.12),",
  "      labels = function(x) paste0(round(100 * x), ' %')) +",
  "    labs(x = NULL, y = paste0('Proportion (', a$positif, ')')) +",
  "    theme_classic(base_size = 12, base_family = 'serif')",
  "}",
  "```",
  "",
  "## Synth\u00e8se",
  "",
  "```{r}",
  "#| label: synthese",
  "#| results: asis",
  "syn <- do.call(rbind, lapply(d$analyses, function(a) {",
  "  data.frame(Objectif = a$titre, Test = a$methode,",
  "             p = a$p_txt, `V de Cramer` = a$v_txt,",
  "             check.names = FALSE, stringsAsFactors = FALSE)",
  "}))",
  "legende('Table Caption', '**Tableau 1.** Synth\u00e8se des analyses')",
  "tableau_md(syn)",
  "```",
  "",
  "```{r}",
  "#| label: resultats",
  "#| results: asis",
  "#| fig-width: 6.3",
  "#| fig-height: 3.8",
  "#| fig-dpi: 200",
  "#| fig-align: center",
  "n_tab <- 1",
  "n_fig <- 0",
  "for (i in seq_along(d$analyses)) {",
  "  a <- d$analyses[[i]]",
  "  num <- if (is.null(d$chapitre)) '' else paste0(d$chapitre, '.', i, '. ')",
  "  titre <- paste0(toupper(substr(a$titre, 1, 1)), substr(a$titre, 2, nchar(a$titre)))",
  "  cat('\\n## ', num, titre, '\\n\\n', sep = '')",
  "  cat(a$interpretation, '\\n\\n', sep = '')",
  "  n_fig <- n_fig + 1",
  "  print(graphique(a))",
  "  note <- if (any(a$prop$n < 5)) ' Les groupes de moins de 5 r\u00e9pondants sont en gris clair.' else ''",
  "  cat('\\n\\n')",
  "  legende('Image Caption', paste0('**Figure ', n_fig, '.** ', a$titre, ' : proportion de la r\u00e9ponse \u00ab ', a$positif, ' \u00bb par groupe.', note))",
  "  n_tab <- n_tab + 1",
  "  legende('Table Caption', paste0('**Tableau ', n_tab, '.** Effectifs (', a$methode, ')'))",
  "  tableau_md(a$tableau)",
  "  if (!is.null(a$sensibilite)) {",
  "    cat('**Analyse de sensibilit\u00e9.** Groupes retir\u00e9s : ', paste(a$sensibilite$retires, collapse = ', '), '. ', a$sensibilite$interpretation, '\\n\\n', sep = '')",
  "    n_tab <- n_tab + 1",
  "    legende('Table Caption', paste0('**Tableau ', n_tab, '.** Analyse principale et analyse de sensibilit\u00e9'))",
  "    tableau_md(a$sensibilite$resume)",
  "  }",
  "}",
  "```",
  "",
  "## M\u00e9thodes",
  "",
  "Le test est choisi selon les effectifs attendus (khi-deux d'ind\u00e9pendance ou test exact de Fisher). Le seuil de signification est fix\u00e9 \u00e0 0,05. Le V de Cramer mesure l'intensit\u00e9 de l'association. Lorsqu'un groupe compte moins de 5 r\u00e9pondants, il est signal\u00e9 en gris clair et une analyse de sensibilit\u00e9 sans ce groupe est pr\u00e9sent\u00e9e en compl\u00e9ment. Les r\u00e9sultats doivent \u00eatre lus avec les effectifs de chaque modalit\u00e9."
  )
  bloc_docx <- c("  docx:", "    toc: false",
                 if (avec_word) "    reference-doc: modele_memoire.docx")
  ix <- which(lignes == "__DOCX__")
  lignes <- append(lignes[-ix], bloc_docx, after = ix - 1)
  lignes <- gsub("__TITRE__", echapper_yaml(titre), lignes, fixed = TRUE)
  lignes <- gsub("__AUTEUR__", echapper_yaml(auteur), lignes, fixed = TRUE)
  lignes
}

gabarit_css <- function(couleur) {
  lignes <- c(
  ":root { --couleur: __COULEUR__; }",
  "body { font-family: \"Times New Roman\", Times, serif; font-size: 12pt; line-height: 1.5; text-align: justify; color: #000000; max-width: 17cm; margin: 2.5cm auto; }",
  "h1.title, h1 { font-family: \"Times New Roman\", Times, serif; font-size: 12pt; font-weight: bold; text-align: center; text-transform: uppercase; color: #000000; margin: 15pt 0 10pt; }",
  "h2 { font-family: \"Times New Roman\", Times, serif; font-size: 12pt; font-weight: bold; text-align: justify; color: #000000; margin: 14pt 0 0 0; }",
  "h3 { font-family: \"Times New Roman\", Times, serif; font-size: 12pt; font-weight: bold; font-style: italic; text-align: justify; color: #000000; margin: 6pt 0 0 0; }",
  "p { margin: 0 0 10pt 0; }",
  "table { border-collapse: collapse; margin: 0 auto 12pt auto; font-size: 11pt; border-top: 1.5pt solid #000000 !important; border-bottom: 1.5pt solid #000000 !important; }",
  "table th, table td { border: none !important; box-shadow: none !important; background: transparent !important; padding: 2pt 8pt; text-align: center; }",
  "table th:first-child, table td:first-child { text-align: left; }",
  "table thead th { border-bottom: 0.75pt solid #000000 !important; font-weight: bold; }",
  "div[data-custom-style=\"Image Caption\"] { text-align: center; }",
  "figure { text-align: center; margin: 12pt 0; }",
  "figure img, p img { max-width: 100%; height: auto; display: block; margin: 0 auto; }"
  )
  gsub("__COULEUR__", couleur, lignes, fixed = TRUE)
}

echapper_yaml <- function(x) gsub("\"", "'", x, fixed = TRUE)

ecrire_utf8 <- function(lignes, chemin) {
  con <- file(chemin, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(lignes, con)
  invisible(chemin)
}

rendre_quarto <- function(dossier, fichier) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    message("Quarto introuvable. Ouvrez rapport.qmd dans RStudio et cliquez sur Render.")
    return(NULL)
  }
  ancien <- setwd(dossier)
  on.exit(setwd(ancien), add = TRUE)
  statut <- system2(quarto, c("render", fichier))
  if (!isTRUE(statut == 0)) {
    message("Le rendu Quarto a echoue. Ouvrez rapport.qmd dans RStudio pour voir l'erreur.")
    return(NULL)
  }
  file.path(dossier, sub("\\.qmd$", ".html", fichier))
}
