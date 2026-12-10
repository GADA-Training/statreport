# Styles de tableaux et de figures : catalogue, choix, apercu

.styles_tableaux <- list(
  booktabs = list(
    libelle = "Academique (filets horizontaux)",
    description = "Filets horizontaux seuls, en-tete en gras, Times New Roman 9 pt. Style par defaut, proche des memoires UEA.",
    police = "Times New Roman", taille = 9,
    entete_fond = NULL, entete_texte = "#000000",
    bordures = "booktabs", couleur_bordure = "#000000", alternance = NULL),
  entete_gris = list(
    libelle = "En-tete gris clair",
    description = "Filets horizontaux et en-tete gris clair (E7E6E6), Times New Roman 10 pt.",
    police = "Times New Roman", taille = 10,
    entete_fond = "#E7E6E6", entete_texte = "#000000",
    bordures = "booktabs", couleur_bordure = "#000000", alternance = NULL),
  grille_grise = list(
    libelle = "Grille grise",
    description = "Quadrillage fin gris (BFBFBF) et en-tete gris (D9D9D9), Times New Roman 9 pt.",
    police = "Times New Roman", taille = 9,
    entete_fond = "#D9D9D9", entete_texte = "#000000",
    bordures = "grille", couleur_bordure = "#BFBFBF", alternance = NULL),
  lignes_alternees = list(
    libelle = "Lignes alternees",
    description = "Filets horizontaux gris clair, lignes alternees gris tres pale, Times New Roman 10 pt.",
    police = "Times New Roman", taille = 10,
    entete_fond = "#F2F2F2", entete_texte = "#000000",
    bordures = "horizontal", couleur_bordure = "#BFBFBF", alternance = "#F7F7F7"),
  sans_epure = list(
    libelle = "Sans-serif epure",
    description = "Calibri 10 pt, filets horizontaux seuls. Adapte aux rapports institutionnels modernes.",
    police = "Calibri", taille = 10,
    entete_fond = NULL, entete_texte = "#000000",
    bordures = "booktabs", couleur_bordure = "#000000", alternance = NULL),
  institution_bleu = list(
    libelle = "En-tete bleu institutionnel",
    description = "En-tete bleu (2C5F7C) a texte blanc, Calibri 10 pt, filets horizontaux gris.",
    police = "Calibri", taille = 10,
    entete_fond = "#2C5F7C", entete_texte = "#FFFFFF",
    bordures = "horizontal", couleur_bordure = "#BFBFBF", alternance = NULL)
)

.styles_figures <- list(
  couleur_sobre = list(
    libelle = "Couleurs sobres (defaut)",
    description = "Bleu, ocre, vert, rouge, violet ; police serif. Defaut de statreport.",
    famille = "serif",
    couleurs = c("#2C5F7C", "#D98E04", "#4C7A57", "#B0413E", "#6B5B95", "#8C8C8C")),
  academique_gris = list(
    libelle = "Niveaux de gris (impression)",
    description = "Palette en niveaux de gris, lisible en noir et blanc ; police serif.",
    famille = "serif",
    couleurs = c("#1A1A1A", "#5C5C5C", "#8C8C8C", "#BDBDBD", "#3A3A3A", "#D9D9D9")),
  okabe_ito = list(
    libelle = "Daltonisme (Okabe-Ito)",
    description = "Palette accessible aux personnes daltoniennes ; police sans-serif.",
    famille = "sans",
    couleurs = c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#F0E442")),
  bleus_institution = list(
    libelle = "Bleus institutionnels",
    description = "Nuances de bleu avec touches d'ocre et de vert ; police sans-serif.",
    famille = "sans",
    couleurs = c("#2C5F7C", "#6FA3BF", "#A9CBDB", "#1B3A4B", "#D98E04", "#4C7A57"))
)

.fichier_config_styles <- function() {
  file.path(tools::R_user_dir("statreport", which = "config"), "styles.yaml")
}

lire_config_styles <- function() {
  f <- .fichier_config_styles()
  if (!file.exists(f)) return(list())
  tryCatch(yaml::read_yaml(f), error = function(e) list())
}

#' Catalogue des styles de tableaux
#' @return data.frame (nom, libelle, description).
#' @export
styles_tableaux <- function() {
  data.frame(
    nom = names(.styles_tableaux),
    libelle = vapply(.styles_tableaux, function(s) s$libelle, character(1)),
    description = vapply(.styles_tableaux, function(s) s$description, character(1)),
    row.names = NULL, stringsAsFactors = FALSE)
}

#' Catalogue des styles de figures
#' @return data.frame (nom, libelle, description).
#' @export
styles_figures <- function() {
  data.frame(
    nom = names(.styles_figures),
    libelle = vapply(.styles_figures, function(s) s$libelle, character(1)),
    description = vapply(.styles_figures, function(s) s$description, character(1)),
    row.names = NULL, stringsAsFactors = FALSE)
}

#' Recuperer un style (argument, puis option de session, puis fichier de configuration)
#' @param type "tableaux" ou "figures".
#' @param nom Nom du style ; NULL pour le style courant.
#' @return La specification du style, avec son nom.
#' @export
obtenir_style <- function(type = c("tableaux", "figures"), nom = NULL) {
  type <- match.arg(type)
  catalogue <- if (type == "tableaux") .styles_tableaux else .styles_figures
  if (is.null(nom)) nom <- getOption(paste0("statreport.style_", type))
  if (is.null(nom)) nom <- lire_config_styles()[[type]]
  if (is.null(nom)) nom <- if (type == "tableaux") "booktabs" else "couleur_sobre"
  if (!is.character(nom) || length(nom) != 1 || !nom %in% names(catalogue))
    stop("Style inconnu pour ", type, " : ", nom,
         ". Voir styles_", type, "().", call. = FALSE)
  s <- catalogue[[nom]]
  s$nom <- nom
  s
}

#' Definir le style courant (session, et optionnellement fichier permanent)
#' @param tableaux Nom d'un style de tableau, ou NULL pour ne pas changer.
#' @param figures Nom d'un style de figure, ou NULL pour ne pas changer.
#' @param persistant Si TRUE, enregistre le choix pour les sessions suivantes.
#' @return Invisiblement, la liste des styles definis.
#' @export
definir_style <- function(tableaux = NULL, figures = NULL, persistant = FALSE) {
  if (!is.null(tableaux)) {
    obtenir_style("tableaux", tableaux)
    options(statreport.style_tableaux = tableaux)
  }
  if (!is.null(figures)) {
    obtenir_style("figures", figures)
    options(statreport.style_figures = figures)
  }
  if (persistant) {
    conf <- lire_config_styles()
    if (!is.null(tableaux)) conf$tableaux <- tableaux
    if (!is.null(figures)) conf$figures <- figures
    dir.create(dirname(.fichier_config_styles()), recursive = TRUE, showWarnings = FALSE)
    yaml::write_yaml(conf, .fichier_config_styles())
    message("Choix enregistre : ", .fichier_config_styles())
  }
  invisible(list(tableaux = tableaux, figures = figures))
}

#' Appliquer un style de tableau a un flextable
#' @param ft Objet flextable.
#' @param style Nom du style (NULL = style courant) ou specification.
#' @param taille,police Remplacent la taille ou la police du style si fournis.
#' @return Un objet flextable.
#' @export
appliquer_style_ft <- function(ft, style = NULL, taille = NULL, police = NULL) {
  s <- if (is.list(style)) style else obtenir_style("tableaux", style)
  if (!is.null(police)) s$police <- police
  if (!is.null(taille)) s$taille <- taille
  n <- nrow(ft$body$dataset)

  ft <- flextable::font(ft, fontname = s$police, part = "all")
  ft <- flextable::fontsize(ft, size = s$taille, part = "all")
  ft <- flextable::bold(ft, part = "header", bold = TRUE)
  ft <- flextable::color(ft, part = "header", color = s$entete_texte)
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  ft <- flextable::border_remove(ft)

  trait_epais <- officer::fp_border(color = s$couleur_bordure, width = 1)
  trait_fin <- officer::fp_border(color = s$couleur_bordure, width = 0.5)

  if (s$bordures == "booktabs") {
    ft <- flextable::hline_top(ft, part = "header", border = trait_epais)
    ft <- flextable::hline_bottom(ft, part = "header", border = trait_fin)
    ft <- flextable::hline_bottom(ft, part = "body", border = trait_epais)
  } else if (s$bordures == "horizontal") {
    ft <- flextable::hline_top(ft, part = "header", border = trait_epais)
    ft <- flextable::hline_bottom(ft, part = "header", border = trait_fin)
    if (n > 1) ft <- flextable::hline(ft, i = seq_len(n - 1), border = trait_fin, part = "body")
    ft <- flextable::hline_bottom(ft, part = "body", border = trait_epais)
  } else if (s$bordures == "grille") {
    ft <- flextable::border_outer(ft, part = "all", border = trait_fin)
    ft <- flextable::border_inner(ft, part = "all", border = trait_fin)
  }

  if (!is.null(s$entete_fond))
    ft <- flextable::bg(ft, part = "header", bg = s$entete_fond)
  if (!is.null(s$alternance) && n > 1)
    ft <- flextable::bg(ft, i = seq(2, n, by = 2), part = "body", bg = s$alternance)

  flextable::autofit(ft)
}

#' Creer un document Word d'apercu de tous les styles
#'
#' Produit un .docx montrant chaque style de tableau et de figure sur les memes
#' donnees fictives, pour comparer avant de choisir.
#' @param dossier Dossier de sortie.
#' @param fichier Nom du fichier .docx.
#' @return Invisiblement, le chemin du fichier cree.
#' @export
apercu_styles <- function(dossier = "apercu_styles", fichier = "apercu_styles.docx") {
  dir.create(dossier, showWarnings = FALSE, recursive = TRUE)

  tab <- data.frame(
    Variable = c("Age (ans), moyenne (ET)", "Rendement (t/ha), moyenne (ET)", "Femmes, n (%)"),
    "Groupe A" = c("34,2 (8,1)", "4,10 (1,20)", "12 (48 %)"),
    "Groupe B" = c("36,8 (7,4)", "5,30 (1,45)", "17 (68 %)"),
    p = c("0,231 ns", "<0,001 ***", "0,044 *"),
    check.names = FALSE, stringsAsFactors = FALSE)

  d <- withr::with_seed(2026, data.frame(
    groupe = rep(c("A", "B", "C"), each = 20),
    valeur = c(stats::rnorm(20, 10, 2), stats::rnorm(20, 12, 2), stats::rnorm(20, 14, 2))))

  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "Apercu des styles de tableaux", style = "heading 1")
  for (nom in names(.styles_tableaux)) {
    s <- obtenir_style("tableaux", nom)
    doc <- officer::body_add_par(doc, paste0(s$libelle, " (", nom, ") : ", s$description),
                                 style = "Normal")
    doc <- flextable::body_add_flextable(doc, appliquer_style_ft(flextable::flextable(tab), style = nom))
    doc <- officer::body_add_par(doc, "", style = "Normal")
  }

  doc <- officer::body_add_par(doc, "Apercu des styles de figures", style = "heading 1")
  for (nom in names(.styles_figures)) {
    s <- obtenir_style("figures", nom)
    p <- withr::with_options(list(statreport.style_figures = nom),
      graphique_boxplot(d, "valeur", "groupe", titre = s$libelle, afficher_test = FALSE))
    f <- file.path(dossier, paste0("figure_", nom, ".png"))
    enregistrer_graphique(p, f, 6, 3.6)
    doc <- officer::body_add_par(doc, paste0(s$libelle, " (", nom, ") : ", s$description),
                                 style = "Normal")
    doc <- officer::body_add_img(doc, f, width = 5.5, height = 3.3)
  }

  chemin <- file.path(dossier, fichier)
  print(doc, target = chemin)
  message("Apercu cree : ", normalizePath(chemin))
  invisible(chemin)
}

#' Choisir un style de maniere interactive
#'
#' Cree l'apercu Word, puis propose un menu. En mode non interactif, ne fait que
#' signaler le style courant.
#' @param type "tableaux" ou "figures".
#' @param persistant Si TRUE, le choix est memorise pour les sessions suivantes.
#' @return Invisiblement, le nom du style choisi (NULL si annule).
#' @export
choisir_style <- function(type = c("tableaux", "figures"), persistant = TRUE) {
  type <- match.arg(type)
  if (!interactive()) {
    message("Style courant (", type, ") : ", obtenir_style(type)$nom)
    return(invisible(NULL))
  }
  apercu_styles()
  message("Ouvrez le fichier Word d'apercu pour comparer les styles.")
  cat_ <- if (type == "tableaux") styles_tableaux() else styles_figures()
  choix <- utils::menu(paste0(cat_$libelle, " [", cat_$nom, "]"),
                       title = "Choisissez un style (0 pour annuler)")
  if (choix == 0) return(invisible(NULL))
  nom <- cat_$nom[choix]
  definir_style(tableaux = if (type == "tableaux") nom else NULL,
                figures = if (type == "figures") nom else NULL,
                persistant = persistant)
  invisible(nom)
}
