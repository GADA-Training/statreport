
#' Journal de reproductibilite (JSON)
#'
#' @param donnees data.frame analyse.
#' @param graine Graine utilisee.
#' @param parametres Liste de parametres.
#' @param dossier_sortie Dossier d'ecriture.
#' @param nom_fichier Nom du fichier JSON.
#' @return Liste du journal (invisible).
#' @export
creer_journal <- function(donnees, graine = NULL, parametres = list(),
                          dossier_sortie = ".", nom_fichier = "journal_reproductibilite.json") {
  pkgs <- c("statreport", "rlang", "checkmate", "rstatix", "FSA", "multcompView",
            "gtsummary", "flextable", "officer", "ggplot2", "withr", "yaml",
            "jsonlite", "digest")
  versions <- vapply(pkgs, function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "non installe"
  }, character(1))
  journal <- list(
    horodatage = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    version_R = as.character(getRversion()),
    systeme = utils::sessionInfo()$running,
    packages = as.list(versions),
    graine = graine,
    empreinte_donnees_sha256 = digest::digest(donnees, algo = "sha256"),
    n_lignes = nrow(donnees),
    n_colonnes = ncol(donnees),
    parametres = parametres)
  dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(journal, file.path(dossier_sortie, nom_fichier),
                       pretty = TRUE, auto_unbox = TRUE)
  invisible(journal)
}

