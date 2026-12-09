
palette_okabe <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#F0E442")

#' Theme graphique professionnel
#'
#' @param base Taille de base de la police.
#' @return Un theme ggplot2.
#' @export
theme_pro <- function(base = 11) {
  ggplot2::theme_classic(base_size = base, base_family = "serif") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0),
                   plot.subtitle = ggplot2::element_text(colour = "grey30"),
                   legend.position = "bottom",
                   legend.title = ggplot2::element_blank(),
                   strip.background = ggplot2::element_blank())
}

#' Boites a moustaches avec lettres de significativite
#'
#' @param donnees data.frame.
#' @param variable Variable quantitative.
#' @param groupe Colonne de groupe.
#' @param lettres Vecteur nomme des lettres (posthoc_quanti), ou NULL.
#' @param titre Titre.
#' @param ylab Libelle de l'axe Y.
#' @return Un objet ggplot.
#' @export
graphique_boxplot_lettres <- function(donnees, variable, groupe, lettres = NULL,
                                      titre = NULL, ylab = variable) {
  d <- data.frame(v = suppressWarnings(as.numeric(donnees[[variable]])),
                  g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = g, y = v, fill = g)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.85) +
    ggplot2::geom_jitter(width = 0.12, alpha = 0.3, size = 1) +
    ggplot2::scale_fill_manual(values = rep_len(palette_okabe, nlevels(d$g)), guide = "none") +
    ggplot2::labs(title = titre, x = NULL, y = ylab) +
    theme_pro()
  if (!is.null(lettres)) {
    ymax <- stats::aggregate(v ~ g, data = d, FUN = max)
    rang <- diff(range(d$v))
    ymax$y <- ymax$v + 0.06 * rang
    ymax$lettre <- lettres[as.character(ymax$g)]
    p <- p + ggplot2::geom_text(data = ymax,
                                ggplot2::aes(x = g, y = y, label = lettre),
                                inherit.aes = FALSE, fontface = "bold", size = 4)
  }
  p
}

#' Graphique en foret des tailles d'effet
#'
#' @param tab data.frame avec label, valeur, ic_bas, ic_haut.
#' @param titre Titre.
#' @param xlab Libelle de l'axe X.
#' @return Un objet ggplot.
#' @export
graphique_forest <- function(tab, titre = "Tailles d'effet (IC 95 %)",
                             xlab = "Taille d'effet") {
  tab$label <- factor(tab$label, levels = rev(unique(tab$label)))
  ggplot2::ggplot(tab, ggplot2::aes(x = valeur, y = label)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = ic_bas, xmax = ic_haut),
                           width = 0.2, orientation = "y") +
    ggplot2::geom_point(size = 3, colour = palette_okabe[1]) +
    ggplot2::labs(title = titre, x = xlab, y = NULL) +
    theme_pro()
}

#' Barres 100 % empilees pour une variable categorielle
#'
#' @param donnees data.frame.
#' @param variable Variable categorielle.
#' @param groupe Colonne de groupe.
#' @param titre Titre.
#' @return Un objet ggplot.
#' @export
graphique_barres_empilees <- function(donnees, variable, groupe, titre = NULL) {
  d <- data.frame(modalite = factor(donnees[[variable]]), g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(x = g, fill = modalite)) +
    ggplot2::geom_bar(position = "fill") +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::scale_fill_manual(values = rep_len(palette_okabe, nlevels(d$modalite))) +
    ggplot2::labs(title = titre, x = NULL, y = "Proportion", fill = NULL) +
    theme_pro()
}

