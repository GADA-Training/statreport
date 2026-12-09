
#' Diagnostic des donnees manquantes
#'
#' @param donnees data.frame.
#' @return Liste : tableau, mcar (test de Little si naniar est installe).
#' @export
diagnostic_manquants <- function(donnees) {
  tab <- data.frame(variable = names(donnees),
                    n_manquants = vapply(donnees, function(x) as.integer(sum(is.na(x))), integer(1)),
                    stringsAsFactors = FALSE)
  tab$pct_manquants <- round(100 * tab$n_manquants / nrow(donnees), 1)
  mcar <- NULL
  if (requireNamespace("naniar", quietly = TRUE)) {
    num <- donnees[vapply(donnees, is.numeric, logical(1))]
    mcar <- tryCatch(naniar::mcar_test(num), error = function(e) NULL)
  }
  list(tableau = tab[order(-tab$pct_manquants), , drop = FALSE], mcar = mcar)
}

#' Analyse de sensibilite par imputation multiple (mice)
#'
#' @param formule Formule lineaire.
#' @param donnees data.frame.
#' @param m Nombre d'imputations.
#' @param graine Graine.
#' @return Coefficients combines (regles de Rubin).
#' @export
analyse_sensibilite_imputation <- function(formule, donnees, m = 20, graine = 2026) {
  if (!requireNamespace("mice", quietly = TRUE)) stop("Installez le package mice.")
  imp <- mice::mice(donnees, m = m, seed = graine, printFlag = FALSE)
  modeles <- lapply(seq_len(m), function(i) stats::lm(formule, data = mice::complete(imp, i)))
  summary(mice::pool(mice::as.mira(modeles)), conf.int = TRUE)
}

