
#' Taille d'effet adaptee au test, avec intervalle de confiance 95 %
#'
#' Deux groupes, t : g de Hedges. Deux groupes, Wilcoxon : r de Rosenthal
#' (rstatix). Plus de deux groupes : eta2 (Kruskal-Wallis ou ANOVA).
#' Categorielle : V de Cramer. IC par bootstrap (graine fixe).
#'
#' @param valeurs Vecteur numerique ou categoriel.
#' @param groupe Vecteur de groupes.
#' @param type "quanti" ou "cat".
#' @param test Code du test retenu (ex. "t.test", "kruskal.test").
#' @param B Nombre de replicats bootstrap.
#' @param graine Graine du bootstrap.
#' @return data.frame : mesure, valeur, ic_bas, ic_haut, interpretation.
#' @examples
#' taille_effet(mtcars$mpg, mtcars$am, "quanti", test = "t.test")
#' taille_effet(mtcars$gear, mtcars$cyl, "cat")
#' @export
taille_effet <- function(valeurs, groupe, type = c("quanti", "cat"),
                         test = NULL, B = 1000, graine = 2026) {
  type <- match.arg(type)
  resultat <- function(mesure, est, ic, famille) {
    data.frame(mesure = mesure, valeur = as.numeric(est), ic_bas = ic[1],
               ic_haut = ic[2], interpretation = classer_effet(est, famille),
               stringsAsFactors = FALSE)
  }

  if (type == "cat") {
    x <- factor(valeurs); g <- factor(groupe)
    ok <- !is.na(x) & !is.na(g)
    x <- droplevels(x[ok]); g <- droplevels(g[ok])
    v_cramer <- function(i) {
      tab <- table(x[i], g[i])
      if (nrow(tab) < 2 || ncol(tab) < 2) return(NA_real_)
      chi2 <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$statistic)
      unname(sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1))))
    }
    est <- v_cramer(seq_along(x))
    ic <- ic_bootstrap(length(x), v_cramer, B, graine)
    return(resultat("V de Cramer", est, ic, "v"))
  }

  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  k <- nlevels(d$g)
  if (k < 2) stop("Au moins deux groupes sont n\u00e9cessaires.")
  niv <- levels(d$g)

  if (k == 2) {
    if (identical(test, "wilcox.test")) {
      fn <- function(df) abs(suppressWarnings(as.numeric(rstatix::wilcox_effsize(df, v ~ g)$effsize)))
      mesure <- "r de Rosenthal"; famille <- "r"
    } else {
      fn <- function(df) {
        x <- df$v[df$g == niv[1]]; y <- df$v[df$g == niv[2]]
        nx <- length(x); ny <- length(y)
        sp <- sqrt(((nx - 1) * stats::var(x) + (ny - 1) * stats::var(y)) / (nx + ny - 2))
        (1 - 3 / (4 * (nx + ny) - 9)) * (mean(x) - mean(y)) / sp
      }
      mesure <- "g de Hedges"; famille <- "d"
    }
  } else {
    if (identical(test, "kruskal.test")) {
      fn <- function(df) suppressWarnings(as.numeric(rstatix::kruskal_effsize(df, v ~ g)$effsize))
      mesure <- "eta2 de Kruskal-Wallis"
    } else {
      fn <- function(df) {
        s <- summary(stats::aov(v ~ g, data = df))[[1]]
        unname(s[["Sum Sq"]][1] / sum(s[["Sum Sq"]]))
      }
      mesure <- "eta2 (ANOVA)"
    }
    famille <- "eta2"
  }

  est <- safe(fn(d))
  ic <- ic_bootstrap(nrow(d), function(i) fn(d[i, , drop = FALSE]), B, graine)
  resultat(mesure, est, ic, famille)
}

