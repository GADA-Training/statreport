
#' Taille d'echantillon par groupe pour un test t
#'
#' @param d Taille d'effet attendue (d de Cohen).
#' @param alpha Seuil.
#' @param puissance Puissance visee.
#' @return Effectif minimal par groupe.
#' @export
taille_echantillon_t <- function(d, alpha = 0.05, puissance = 0.8) {
  if (!requireNamespace("pwr", quietly = TRUE)) stop("Installez le package pwr.")
  ceiling(pwr::pwr.t.test(d = d, sig.level = alpha, power = puissance, type = "two.sample")$n)
}

#' Puissance observee pour un test t
#'
#' @param d Taille d'effet observee.
#' @param n_par_groupe Effectif par groupe.
#' @param alpha Seuil.
#' @return Puissance (0-1).
#' @export
puissance_observee_t <- function(d, n_par_groupe, alpha = 0.05) {
  if (!requireNamespace("pwr", quietly = TRUE)) stop("Installez le package pwr.")
  pwr::pwr.t.test(d = d, n = n_par_groupe, sig.level = alpha, type = "two.sample")$power
}

#' Taille d'echantillon pour un test du khi-deux
#'
#' @param w Taille d'effet (w de Cohen).
#' @param df Degres de liberte.
#' @param alpha Seuil.
#' @param puissance Puissance visee.
#' @return Effectif total.
#' @export
taille_echantillon_chi2 <- function(w, df, alpha = 0.05, puissance = 0.8) {
  if (!requireNamespace("pwr", quietly = TRUE)) stop("Installez le package pwr.")
  ceiling(pwr::pwr.chisq.test(w = w, df = df, sig.level = alpha, power = puissance)$N)
}

