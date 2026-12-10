
#' Theme ggplot2 sobre pour rapports
#' @param base_size Taille de base.
#' @param style Nom d'un style de figure (NULL = style courant).
#' @return Un theme ggplot2.
#' @export
theme_rapport <- function(base_size = 11, style = NULL) {
  s <- obtenir_style("figures", style)
  ggplot2::theme_minimal(base_size = base_size, base_family = s$famille) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_blank())
}

#' Palette de couleurs nommee pour les groupes
#' @param noms Vecteur de noms de groupes.
#' @param couleurs Vecteur de couleurs hexadecimales ; NULL = palette du style courant.
#' @return Un vecteur de couleurs nomme.
#' @export
definir_palette <- function(noms, couleurs = NULL) {
  if (is.null(couleurs)) couleurs <- obtenir_style("figures")$couleurs
  stats::setNames(rep_len(couleurs, length(noms)), noms)
}

#' Diagramme en barres (pourcentages par groupe)
#'
#' @param donnees data.frame.
#' @param variable Nom de la variable categorielle.
#' @param groupe Nom de la colonne de groupe.
#' @param titre Titre du graphique.
#' @param palette Palette nommee (par modalite) ; defaut automatique.
#' @return Un objet ggplot.
#' @export
graphique_barres_pct <- function(donnees, variable, groupe = "groupe",
                                 titre = NULL, palette = NULL) {
  d <- data.frame(modalite = factor(donnees[[variable]]), g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  tab <- as.data.frame(table(modalite = d$modalite, g = d$g), stringsAsFactors = FALSE)
  tot <- stats::ave(tab$Freq, tab$g, FUN = sum)
  tab$pct <- ifelse(tot > 0, tab$Freq / tot, 0)
  if (is.null(palette)) palette <- definir_palette(levels(d$modalite))

  ggplot2::ggplot(tab, ggplot2::aes(x = g, y = pct, fill = modalite)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.75) +
    ggplot2::geom_text(
      ggplot2::aes(label = scales::percent(pct, accuracy = 1, decimal.mark = ",")),
      position = ggplot2::position_dodge(width = 0.8), vjust = -0.4, size = 3) +
    ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1, decimal.mark = ","),
      expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(title = titre, x = NULL, y = "Pourcentage") +
    theme_rapport()
}

#' Boite a moustaches par groupe (avec resultat du test)
#'
#' @param donnees data.frame.
#' @param variable Nom de la variable quantitative.
#' @param groupe Nom de la colonne de groupe.
#' @param titre Titre.
#' @param ylab Etiquette de l'axe Y.
#' @param palette Palette nommee (par groupe) ; defaut automatique.
#' @param afficher_test Afficher le test et la p-value en sous-titre.
#' @return Un objet ggplot.
#' @export
graphique_boxplot <- function(donnees, variable, groupe = "groupe",
                              titre = NULL, ylab = variable,
                              palette = NULL, afficher_test = TRUE) {
  d <- data.frame(v = suppressWarnings(as.numeric(donnees[[variable]])),
                  g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (is.null(palette)) palette <- definir_palette(levels(d$g))

  sous_titre <- NULL
  if (afficher_test) {
    r <- tryCatch(executer_test(d$v, d$g, "quanti"), error = function(e) NULL)
    if (!is.null(r)) sous_titre <- paste0(r$nom, " : p ", fmt_p(r$p))
  }

  ggplot2::ggplot(d, ggplot2::aes(x = g, y = v, fill = g)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.85) +
    ggplot2::geom_jitter(width = 0.12, alpha = 0.35, size = 1) +
    ggplot2::scale_fill_manual(values = palette, guide = "none") +
    ggplot2::labs(title = titre, subtitle = sous_titre, x = NULL, y = ylab) +
    theme_rapport()
}

#' Enregistrer un graphique en PNG
#' @param p Objet ggplot.
#' @param fichier Chemin du fichier .png.
#' @param largeur,hauteur Dimensions en pouces.
#' @param dpi Resolution.
#' @return Le chemin du fichier (invisible).
#' @export
enregistrer_graphique <- function(p, fichier, largeur = 6.5, hauteur = 4.5, dpi = 300) {
  ggplot2::ggsave(fichier, p, width = largeur, height = hauteur, dpi = dpi, bg = "white")
  invisible(fichier)
}

