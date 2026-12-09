
#' Bloc de resultats pour une variable categorielle
#'
#' Effectifs (pourcentages en colonne) par groupe et test d'association
#' (khi-deux, ou Fisher si des effectifs theoriques sont < 5).
#'
#' @param x Vecteur categoriel.
#' @param groupe Vecteur de groupes.
#' @param nom_variable Nom a afficher.
#' @param test_force \code{NULL}, "chisq" ou "fisher".
#' @return Une liste utilisable par \code{\link{construire_ft}}.
#' @examples
#' bloc_categorielle(mtcars$gear, mtcars$cyl, "Vitesses")
#' @export
bloc_categorielle <- function(x, groupe, nom_variable = "Variable",
                              test_force = NULL) {
  g <- factor(groupe)
  x <- factor(x)
  ok <- !is.na(x) & !is.na(g)
  x <- droplevels(x[ok]); g <- g[ok]

  tab <- table(x, g)                       # g garde tous ses niveaux
  tot_col <- colSums(tab)
  pct <- sweep(tab, 2, pmax(tot_col, 1), "/") * 100

  modalites <- data.frame(Modalite = rownames(tab), stringsAsFactors = FALSE)
  for (niv in colnames(tab)) {
    modalites[[niv]] <- vapply(seq_len(nrow(tab)),
      function(i) fmt_np(tab[i, niv], pct[i, niv]), character(1))
  }
  tot_ligne <- rowSums(tab)
  modalites[["Ensemble"]] <- vapply(seq_len(nrow(tab)),
    function(i) fmt_np(tot_ligne[i], 100 * tot_ligne[i] / sum(tab)), character(1))

  res <- executer_test(x, g, type = "cat", test_force = test_force)

  list(type = "cat", variable = nom_variable, modalites = modalites,
       test = res$nom, p = res$p)
}

#' Bloc de resultats pour une variable quantitative
#'
#' Statistique descriptive par groupe (moyenne +/- ecart-type si un test
#' parametrique est retenu, sinon mediane \[Q1-Q3\]) et test choisi
#' automatiquement apres verification des conditions.
#'
#' @param x Vecteur numerique.
#' @param groupe Vecteur de groupes.
#' @param nom_variable Nom a afficher.
#' @param test_force \code{NULL} ou nom d'un test (voir \code{\link{executer_test}}).
#' @param digits Nombre de decimales.
#' @return Une liste utilisable par \code{\link{construire_ft}}.
#' @examples
#' bloc_quantitative(mtcars$mpg, mtcars$cyl, "Consommation")
#' @export
bloc_quantitative <- function(x, groupe, nom_variable = "Variable",
                              test_force = NULL, digits = 1) {
  x <- suppressWarnings(as.numeric(x))
  g <- factor(groupe)
  ok <- !is.na(x) & !is.na(g)
  res <- executer_test(x[ok], g[ok], type = "quanti", test_force = test_force)
  parametrique <- res$code %in% c("t.test", "anova", "oneway.test")

  resume <- function(v) {
    if (length(v) == 0) return("-")
    if (parametrique) {
      paste0(fmt_num(mean(v), digits), " \u00b1 ",
             fmt_num(if (length(v) > 1) stats::sd(v) else 0, digits))
    } else {
      q <- stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
      paste0(fmt_num(q[2], digits), " [", fmt_num(q[1], digits), "-",
             fmt_num(q[3], digits), "]")
    }
  }

  valeurs <- vapply(levels(g), function(l) resume(x[ok & g == l]), character(1))
  valeurs <- c(valeurs, Ensemble = resume(x[ok]))

  list(type = "quanti", variable = nom_variable,
       statistique = if (parametrique) "moy. \u00b1 ET" else "m\u00e9d. [Q1-Q3]",
       valeurs = valeurs, test = res$nom, p = res$p,
       conditions = res$conditions)
}

