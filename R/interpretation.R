# Interpretations en francais des resultats de tests.
# Les textes en francais utilisent des \u escapes : fichier source en ASCII.

# Nombre au format francais : 14,12
fr_num <- function(x, digits = 2) {
  format(round(x, digits), nsmall = digits, decimal.mark = ",", trim = TRUE)
}

# p-valeur au format francais : "p < 0,001" ou "p = 0,0123"
fr_p <- function(p) {
  if (is.na(p)) return("p = NA")
  if (p < 0.001) "p < 0,001" else paste0("p = ", fr_num(p, 4))
}

# Intensite d'une association (reperes de Cohen, corriges par le nombre de ddl minimal).
classer_v_cramer <- function(v, ddl_min = 1) {
  if (is.null(v) || is.na(v)) return(NA_character_)
  seuils <- c(0.1, 0.3, 0.5) / sqrt(max(ddl_min, 1))
  if (v < seuils[1]) {
    "n\u00e9gligeable"
  } else if (v < seuils[2]) {
    "faible"
  } else if (v < seuils[3]) {
    "mod\u00e9r\u00e9e"
  } else {
    "forte"
  }
}

#' Interpretation en francais d'un test sur tableau de contingence
#'
#' Produit une phrase de conclusion, la statistique, l'intensite de
#' l'association et un avertissement si un effectif attendu est inferieur a 5.
#'
#' @param res Resultat de tester_categoriel_complet().
#' @param nom_mesure Libelle de la variable mesuree.
#' @param nom_groupe Libelle de la variable de groupe.
#' @return Texte en francais.
#' @examples
#' res <- list(
#'   tableau = matrix(c(31, 12, 34, 28, 12, 27), nrow = 2,
#'                    dimnames = list(c("Non", "Oui"), c("A", "B", "C"))),
#'   p_value = 0.00086, statistique_chi2 = 14.12, ddl = 2,
#'   v_cramer = 0.31, effectifs_attendus_min = 18.1,
#'   methode = "Khi-deux d'independance")
#' interpreter_categoriel(res, "la diarrhee", "le site")
#' @export
interpreter_categoriel <- function(res, nom_mesure = "la variable mesuree",
                                   nom_groupe = "le groupe") {
  p <- res$p_value
  if (!is.null(p) && !is.na(p) && p <= 0.05) {
    phrase <- sprintf("Il existe une association statistiquement significative entre %s et %s",
                      nom_mesure, nom_groupe)
  } else {
    phrase <- sprintf("Aucune association statistiquement significative n'est mise en \u00e9vidence entre %s et %s",
                      nom_mesure, nom_groupe)
  }
  stats_txt <- c(
    if (!is.null(res$statistique_chi2)) paste0("khi-deux = ", fr_num(res$statistique_chi2)),
    if (!is.null(res$ddl)) paste0("ddl = ", res$ddl),
    fr_p(p)
  )
  texte <- paste0(phrase, " (", paste(stats_txt, collapse = " ; "), ").")

  ddl_min <- min(dim(res$tableau)) - 1
  intensite <- classer_v_cramer(res$v_cramer, ddl_min)
  if (!is.na(intensite)) {
    texte <- paste0(texte, sprintf(" Son intensit\u00e9 est %s (V de Cramer = %s).",
                                   intensite, fr_num(res$v_cramer)))
  }
  if (!is.null(res$effectifs_attendus_min) && res$effectifs_attendus_min < 5) {
    texte <- paste0(texte, sprintf(
      " Attention : l'effectif attendu minimal est de %s (inf\u00e9rieur \u00e0 5). Interpr\u00e9tez ce r\u00e9sultat avec prudence, ou regroupez les modalit\u00e9s rares.",
      fr_num(res$effectifs_attendus_min, 1)))
  }
  texte
}
