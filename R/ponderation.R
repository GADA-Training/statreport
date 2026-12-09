
#' Estimation ponderee d'une variable quantitative (plan d'enquete)
#'
#' @param donnees data.frame.
#' @param variable Variable quantitative.
#' @param poids Colonne de poids.
#' @param groupe Colonne de groupe (NULL = ensemble).
#' @param grappes Colonne de grappes (NULL = aucune).
#' @param strate Colonne de strates (NULL = aucune).
#' @return data.frame : groupe, estimation, se, ic_bas, ic_haut.
#' @export
estimer_pondere <- function(donnees, variable, poids, groupe = NULL,
                            grappes = NULL, strate = NULL) {
  if (!requireNamespace("survey", quietly = TRUE)) stop("Installez le package survey.")
  ids <- if (is.null(grappes)) ~1 else stats::as.formula(paste0("~", grappes))
  strata <- if (is.null(strate)) NULL else stats::as.formula(paste0("~", strate))
  plan <- survey::svydesign(ids = ids, strata = strata,
                            weights = stats::as.formula(paste0("~", poids)),
                            data = donnees, nest = TRUE)
  f <- stats::as.formula(paste0("~", variable))
  if (is.null(groupe)) {
    m <- survey::svymean(f, plan, na.rm = TRUE)
    est <- as.numeric(m); se <- as.numeric(survey::SE(m))
    return(data.frame(groupe = "Ensemble", estimation = est, se = se,
                      ic_bas = est - 1.96 * se, ic_haut = est + 1.96 * se,
                      stringsAsFactors = FALSE))
  }
  r <- survey::svyby(f, stats::as.formula(paste0("~", groupe)), plan,
                     survey::svymean, na.rm = TRUE, vartype = "se")
  est <- r[[variable]]; se <- r$se
  data.frame(groupe = as.character(r[[groupe]]), estimation = est, se = se,
             ic_bas = est - 1.96 * se, ic_haut = est + 1.96 * se,
             stringsAsFactors = FALSE)
}

