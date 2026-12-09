
#' Lire et valider le plan d'analyses (YAML)
#'
#' @param chemin Chemin du fichier .yaml.
#' @return Liste validee.
#' @export
lire_plan <- function(chemin) {
  checkmate::assert_file_exists(chemin)
  plan <- yaml::read_yaml(chemin)
  checkmate::assert_string(plan$titre)
  checkmate::assert_string(plan$groupe)
  checkmate::assert_list(plan$objectifs, min.len = 1)
  for (o in plan$objectifs) {
    checkmate::assert_number(o$numero)
    checkmate::assert_string(o$titre)
  }
  plan
}

#' Tableau Objectif - Variable - Test - Conditions
#'
#' @param plan Plan lu par lire_plan().
#' @param donnees data.frame.
#' @return data.frame.
#' @export
plan_analyses <- function(plan, donnees) {
  oui_non <- function(x) if (isTRUE(x)) "respect\u00e9e" else "non respect\u00e9e"
  lignes <- list()
  for (o in plan$objectifs) {
    grp <- if (!is.null(o$comparaison)) o$comparaison else plan$groupe
    checkmate::assert_subset(grp, names(donnees))
    checkmate::assert_subset(as.character(c(o$variables_quanti, o$variables_cat)), names(donnees))
    etiquette <- paste0(o$numero, ". ", o$titre)
    for (v in o$variables_quanti) {
      cond <- verifier_conditions(donnees[[v]], donnees[[grp]])
      lignes[[length(lignes) + 1]] <- data.frame(
        Objectif = etiquette, Variable = v, Type = "quantitative", Groupes = grp,
        Test = nom_test_fr(cond$test_recommande),
        Normalite = oui_non(cond$normalite_ok),
        Homogeneite = oui_non(cond$homogeneite_ok),
        stringsAsFactors = FALSE)
    }
    for (v in o$variables_cat) {
      lignes[[length(lignes) + 1]] <- data.frame(
        Objectif = etiquette, Variable = v, Type = "categorielle", Groupes = grp,
        Test = "Khi-deux ou Fisher (selon effectifs)",
        Normalite = "-", Homogeneite = "-", stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, lignes)
}

