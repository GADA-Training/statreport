
# Test de Levene (version Brown-Forsythe, centre sur la mediane)
levene_p <- function(v, g) {
  med <- stats::ave(v, g, FUN = stats::median)
  z   <- abs(v - med)
  tab <- summary(stats::aov(z ~ g))[[1]]
  tab[["Pr(>F)"]][1]
}

#' Verifier les conditions d'application et choisir le test
#'
#' Pour une variable quantitative comparee entre groupes : teste la normalite
#' dans chaque groupe (Shapiro-Wilk, si 3 <= n <= 5000) et l'homogeneite des
#' variances (Levene), puis recommande le test adapte :
#' \itemize{
#'   \item 2 groupes : t de Welch (normalite OK) ou Wilcoxon-Mann-Whitney ;
#'   \item 3 groupes ou plus : ANOVA (normalite + variances homogenes),
#'     ANOVA de Welch (normalite mais variances inegales) ou Kruskal-Wallis.
#' }
#'
#' @param valeurs Vecteur numerique.
#' @param groupe Vecteur (ou facteur) definissant les groupes.
#' @param alpha Seuil de signification (defaut 0.05).
#' @return Une liste : \code{test_recommande}, \code{normalite_par_groupe}
#'   (data.frame), \code{normalite_ok}, \code{homogeneite_p},
#'   \code{homogeneite_ok}, \code{n_groupes}.
#' @examples
#' verifier_conditions(mtcars$mpg, mtcars$cyl)
#' @export
verifier_conditions <- function(valeurs, groupe, alpha = 0.05) {
  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  n_grp <- nlevels(d$g)
  if (n_grp < 2) stop("Il faut au moins 2 groupes avec des donnees.")

  niveaux <- levels(d$g)
  n_par_g <- as.integer(table(d$g)[niveaux])
  p_norm <- vapply(niveaux, function(l) {
    x <- d$v[d$g == l]
    if (length(x) >= 3 && length(x) <= 5000 && stats::sd(x) > 0) {
      tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
    } else NA_real_
  }, numeric(1))

  # Normalite : OK si p > alpha ; si n > 5000 on l'accepte (theoreme central limite)
  ok_g <- ifelse(n_par_g > 5000, TRUE, !is.na(p_norm) & p_norm > alpha)
  normalite_ok <- all(ok_g)

  p_homog <- tryCatch(levene_p(d$v, d$g), error = function(e) NA_real_)
  homogeneite_ok <- isTRUE(p_homog > alpha)

  test_recommande <- if (n_grp == 2) {
    if (normalite_ok) "t.test" else "wilcox.test"
  } else {
    if (normalite_ok && homogeneite_ok) "anova"
    else if (normalite_ok) "oneway.test"
    else "kruskal.test"
  }

  list(
    test_recommande      = test_recommande,
    normalite_par_groupe = data.frame(groupe = niveaux, n = n_par_g,
                                      p_shapiro = p_norm,
                                      row.names = NULL),
    normalite_ok   = normalite_ok,
    homogeneite_p  = p_homog,
    homogeneite_ok = homogeneite_ok,
    n_groupes      = n_grp
  )
}

# Noms francais des tests
nom_test_fr <- function(code) {
  switch(code,
    t.test       = "t de Welch",
    wilcox.test  = "Wilcoxon-Mann-Whitney",
    anova        = "ANOVA",
    oneway.test  = "ANOVA de Welch",
    kruskal.test = "Kruskal-Wallis",
    chisq        = "Khi-deux",
    fisher       = "Fisher exact",
    code)
}

#' Executer automatiquement le test statistique approprie
#'
#' Verifie les conditions d'application puis execute le test recommande
#' (ou celui impose par \code{test_force}).
#'
#' @param valeurs Vecteur numerique (type "quanti") ou categoriel (type "cat").
#' @param groupe Vecteur de groupes.
#' @param type \code{"quanti"} (defaut) ou \code{"cat"}.
#' @param test_force \code{NULL} (choix automatique) ou l'un de :
#'   "t.test", "wilcox.test", "anova", "oneway.test", "kruskal.test"
#'   (variables quantitatives) ; "chisq" ou "fisher" (variables categorielles).
#' @return Une liste : \code{code} (nom R du test), \code{nom} (nom francais),
#'   \code{p} (p-value), \code{objet} (resultat du test) et, pour le type
#'   "quanti", \code{conditions}.
#' @examples
#' executer_test(mtcars$mpg, mtcars$cyl)
#' executer_test(mtcars$gear, mtcars$cyl, type = "cat")
#' @export
executer_test <- function(valeurs, groupe, type = c("quanti", "cat"),
                          test_force = NULL) {
  type <- match.arg(type)

  if (type == "cat") {
    x <- factor(valeurs); g <- factor(groupe)
    ok <- !is.na(x) & !is.na(g)
    tab <- table(droplevels(x[ok]), droplevels(g[ok]))
    if (nrow(tab) < 2 || ncol(tab) < 2) {
      return(list(code = "chisq", nom = nom_test_fr("chisq"),
                  p = NA_real_, objet = NULL))
    }
    ch <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    utiliser_fisher <- if (!is.null(test_force)) test_force == "fisher"
                       else any(ch$expected < 5)
    if (utiliser_fisher) {
      ft <- tryCatch(
        stats::fisher.test(tab, workspace = 2e7),
        error = function(e) {
          set.seed(123)
          stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)
        })
      return(list(code = "fisher", nom = nom_test_fr("fisher"),
                  p = ft$p.value, objet = ft))
    }
    return(list(code = "chisq", nom = nom_test_fr("chisq"),
                p = ch$p.value, objet = ch))
  }

  # --- variable quantitative ---
  cond <- verifier_conditions(valeurs, groupe)
  code <- if (!is.null(test_force)) test_force else cond$test_recommande
  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)

  if (code %in% c("t.test", "wilcox.test") && nlevels(d$g) != 2) {
    stop("Le test '", code, "' exige exactement 2 groupes.")
  }

  res <- switch(code,
    t.test       = stats::t.test(v ~ g, data = d),
    wilcox.test  = suppressWarnings(stats::wilcox.test(v ~ g, data = d, exact = FALSE)),
    anova        = stats::aov(v ~ g, data = d),
    oneway.test  = stats::oneway.test(v ~ g, data = d),
    kruskal.test = stats::kruskal.test(v ~ g, data = d),
    stop("Test inconnu : ", code))

  p <- if (code == "anova") summary(res)[[1]][["Pr(>F)"]][1] else res$p.value

  list(code = code, nom = nom_test_fr(code), p = p,
       objet = res, conditions = cond)
}

