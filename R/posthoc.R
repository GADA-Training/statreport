
#' Comparaisons deux a deux avec lettres de significativite
#'
#' Kruskal-Wallis : Dunn (Holm). ANOVA : Tukey HSD. ANOVA de Welch :
#' Games-Howell. Deux groupes : test retenu. Lettres via multcompView.
#' Des groupes qui partagent une lettre ne different pas significativement.
#'
#' @param valeurs Vecteur numerique.
#' @param groupe Vecteur de groupes.
#' @param test Code du test retenu.
#' @param alpha Seuil de signification.
#' @return Liste : table, lettres, methode.
#' @examples
#' posthoc_quanti(mtcars$mpg, mtcars$cyl, test = "kruskal.test")
#' @export
posthoc_quanti <- function(valeurs, groupe, test = "kruskal.test", alpha = 0.05) {
  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  niv <- levels(d$g)
  if (length(niv) < 2) stop("Au moins deux groupes sont n\u00e9cessaires.")

  if (length(niv) == 2) {
    forcer <- if (test %in% c("t.test", "wilcox.test")) test else NULL
    p <- executer_test(d$v, d$g, type = "quanti", test_force = forcer)$p
    comp <- paste(niv[1], niv[2], sep = "-")
    methode <- if (is.null(forcer)) "test automatique" else nom_test_fr(forcer)
  } else if (test == "anova") {
    tk <- stats::TukeyHSD(stats::aov(v ~ g, data = d))$g
    comp <- rownames(tk); p <- tk[, "p adj"]
    methode <- "Tukey HSD"
  } else if (test == "oneway.test") {
    gh <- rstatix::games_howell_test(d, v ~ g)
    comp <- paste(gh$group1, gh$group2, sep = "-"); p <- gh$p.adj
    methode <- "Games-Howell"
  } else {
    dn <- FSA::dunnTest(v ~ g, data = d, method = "holm")$res
    comp <- gsub(" - ", "-", dn$Comparison, fixed = TRUE); p <- dn$P.adj
    methode <- "Dunn avec correction de Holm"
  }

  p <- as.numeric(p)
  lettres <- multcompView::multcompLetters(stats::setNames(p, comp), threshold = alpha)$Letters
  lettres <- lettres[niv]

  list(table = data.frame(comparaison = comp, p_ajustee = p,
                          signif = etoile_p(p), stringsAsFactors = FALSE),
       lettres = lettres, methode = methode)
}

