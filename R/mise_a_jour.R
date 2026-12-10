#' Verifier si une version plus recente de statreport est disponible
#'
#' Compare la version installee avec la version publiee sur GitHub.
#' Necessite une connexion internet.
#'
#' @param depot Depot GitHub au format "proprietaire/nom".
#' @param branche Branche de reference.
#' @return Invisiblement, la version publiee (NULL si GitHub est inaccessible).
#' @examples
#' \dontrun{
#' verifier_mise_a_jour()
#' }
#' @export
verifier_mise_a_jour <- function(depot = "GADA-Training/statreport", branche = "main") {
  url <- sprintf("https://raw.githubusercontent.com/%s/%s/DESCRIPTION", depot, branche)
  lignes <- tryCatch(readLines(url, warn = FALSE), error = function(e) NULL)
  if (is.null(lignes)) {
    message("Impossible de joindre GitHub. Verifiez votre connexion.")
    return(invisible(NULL))
  }
  publiee <- sub("^Version:[[:space:]]*", "", grep("^Version:", lignes, value = TRUE))
  if (length(publiee) != 1 || !nzchar(publiee)) {
    message("Version publiee introuvable dans le fichier DESCRIPTION.")
    return(invisible(NULL))
  }
  installee <- as.character(utils::packageVersion("statreport"))
  if (utils::compareVersion(publiee, installee) > 0) {
    message(sprintf("Mise a jour disponible : %s (installee : %s).", publiee, installee))
    message(sprintf('Pour mettre a jour : remotes::install_github("%s", upgrade = "never")', depot))
  } else {
    message(sprintf("statreport est a jour (version %s).", installee))
  }
  invisible(publiee)
}
