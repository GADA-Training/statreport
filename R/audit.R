
#' Audit de la qualite des donnees avant analyse
#'
#' Verifie la completude, les doublons, les variables constantes, les valeurs
#' aberrantes (methode IQR) et l'equilibre des groupes. Score de qualite sur 100.
#'
#' @param donnees data.frame.
#' @param variable_groupe Nom de la colonne de groupe (optionnel).
#' @param seuil_completude Taux de renseignement minimal (0.9 = 90 %).
#' @return Liste : synthese, problemes, score_qualite, doublons.
#' @examples
#' audit_donnees(donnees_exemple(), "region")
#' @export
audit_donnees <- function(donnees, variable_groupe = NULL, seuil_completude = 0.9) {
  checkmate::assert_data_frame(donnees, min.rows = 1, min.cols = 1)
  checkmate::assert_number(seuil_completude, lower = 0, upper = 1)
  n <- nrow(donnees)

  synthese <- do.call(rbind, lapply(names(donnees), function(v) {
    x <- donnees[[v]]
    est_num <- is.numeric(x)
    n_mod <- length(unique(stats::na.omit(x)))
    data.frame(
      variable = v,
      type = if (est_num) "quantitative" else "categorielle",
      n_manquants = as.integer(sum(is.na(x))),
      taux_renseignement = round(1 - sum(is.na(x)) / n, 3),
      n_modalites = as.integer(n_mod),
      constante = n_mod <= 1,
      valeurs_aberrantes = if (est_num) aberrantes_iqr(x) else NA_integer_,
      stringsAsFactors = FALSE)
  }))

  n_dup <- sum(duplicated(donnees))
  n_incomp <- sum(synthese$taux_renseignement < seuil_completude)
  n_const <- sum(synthese$constante)

  problemes <- character(0)
  if (n_dup > 0) problemes <- c(problemes,
    sprintf("%d ligne(s) dupliqu\u00e9e(s) d\u00e9tect\u00e9e(s).", n_dup))
  if (n_incomp > 0) problemes <- c(problemes, sprintf(
    "%d variable(s) sous le seuil de compl\u00e9tude (%s %%).", n_incomp,
    fmt_num(100 * seuil_completude, 0)))
  if (n_const > 0) problemes <- c(problemes, sprintf(
    "%d variable(s) constante(s) : a exclure des analyses.", n_const))

  if (!is.null(variable_groupe)) {
    checkmate::assert_choice(variable_groupe, names(donnees))
    eff <- table(donnees[[variable_groupe]])
    if (length(eff) > 1 && min(eff) / max(eff) < 0.3) problemes <- c(problemes,
      sprintf("Groupes d\u00e9s\u00e9quilibr\u00e9s (effectifs de %d \u00e0 %d) : privil\u00e9gier les tests non param\u00e9triques et v\u00e9rifier la puissance.",
              min(eff), max(eff)))
  }

  score <- 100 * mean(synthese$taux_renseignement) -
    min(20, 200 * n_dup / n) - min(20, 5 * n_incomp) - min(10, 5 * n_const)
  score <- round(max(0, min(100, score)), 1)

  list(synthese = synthese, problemes = problemes, score_qualite = score,
       doublons = donnees[duplicated(donnees), , drop = FALSE])
}

