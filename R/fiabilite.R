
#' Fiabilite d'une echelle (alpha de Cronbach)
#'
#' @param items data.frame des items.
#' @return Liste : alpha, interpretation, details.
#' @export
fiabilite_echelle <- function(items) {
  if (!requireNamespace("psych", quietly = TRUE)) stop("Installez le package psych.")
  a <- psych::alpha(as.data.frame(items), check.keys = TRUE, warnings = FALSE)
  alpha <- a$total$raw_alpha
  interp <- if (alpha >= 0.9) "excellente" else if (alpha >= 0.8) "bonne" else
    if (alpha >= 0.7) "acceptable" else if (alpha >= 0.6) "faible" else "insuffisante"
  list(alpha = alpha, interpretation = interp, details = a$item.stats)
}

#' Analyse factorielle exploratoire (varimax)
#'
#' @param items data.frame des items.
#' @param nfacteurs Nombre de facteurs.
#' @return data.frame des charges factorielles.
#' @export
analyse_factorielle <- function(items, nfacteurs = 2) {
  if (!requireNamespace("psych", quietly = TRUE)) stop("Installez le package psych.")
  f <- psych::fa(as.data.frame(items), nfactors = nfacteurs, rotate = "varimax", fm = "minres")
  charges <- unclass(f$loadings)
  data.frame(item = rownames(charges), charges, check.names = FALSE, stringsAsFactors = FALSE)
}

