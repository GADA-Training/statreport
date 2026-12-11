# Assistant IA optionnel. Desactive par defaut : rien ne quitte la machine
# sans accord_envoi = TRUE.

.ia_consigne_systeme <- paste(
  "Tu es un guide en statistique pour des etudiants et chercheurs.",
  "Explique les resultats en francais, simplement et en 200 mots maximum.",
  "N'invente aucune valeur absente du contexte et ne calcule pas de nouveaux chiffres.",
  "Si une information manque, dis-le.",
  "Tu ne vois jamais les donnees individuelles, seulement des resumes.",
  "N'affirme jamais une cause ou un effet : un test indique une association ou une difference, pas une causalite.",
  "Rappelle que la p-valeur ne mesure ni l'ampleur ni l'importance pratique de l'effet."
)

#' Contexte d'etude envoye a l'assistant (metadonnees seulement)
#'
#' Construit un resume texte : nom du test, variables, p-valeur, effectifs.
#' Aucune ligne de donnees n'est incluse.
#'
#' @param test Nom du test (texte).
#' @param variables Vecteur des noms de variables.
#' @param p_value p-valeur (nombre), ou NULL.
#' @param effectifs Vecteur nomme des effectifs par groupe, ou NULL.
#' @return Une chaine de caracteres.
#' @export
ia_contexte_etude <- function(test, variables, p_value = NULL, effectifs = NULL) {
  lignes <- c(paste("Test :", test),
              paste("Variables :", paste(variables, collapse = ", ")))
  if (!is.null(p_value)) lignes <- c(lignes, paste("p-valeur :", signif(p_value, 3)))
  if (!is.null(effectifs)) {
    lignes <- c(lignes, paste("Effectifs :",
                              paste(names(effectifs), effectifs, sep = " = ", collapse = ", ")))
  }
  paste(lignes, collapse = "\n")
}

#' Poser une question a l'assistant IA
#'
#' @param question Question en francais.
#' @param contexte Texte issu de ia_contexte_etude(), ou NULL.
#' @param accord_envoi Doit valoir TRUE pour envoyer la requete a un service externe.
#' @param fournisseurs Liste de fournisseurs (par defaut, ceux dont la cle est definie).
#' @return Liste : texte et fournisseur ayant repondu.
#' @export
assistant_ia <- function(question, contexte = NULL, accord_envoi = FALSE,
                         fournisseurs = NULL) {
  checkmate::assert_string(question)
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("Le package 'httr2' est requis : install.packages(\"httr2\").", call. = FALSE)
  }
  if (!isTRUE(accord_envoi)) {
    stop("Envoi vers un service externe desactive. Mettez accord_envoi = TRUE ",
         "pour confirmer que seules des metadonnees seront envoyees.", call. = FALSE)
  }
  
  contenu_user <- if (is.null(contexte)) question else
    paste0(question, "\n\nResultats de l'etude :\n", contexte)
  
  messages <- list(
    list(role = "system", content = .ia_consigne_systeme),
    list(role = "user", content = contenu_user)
  )
  
  invisible(ia_repondre_chaine(messages, fournisseurs %ou% ia_fournisseurs_disponibles()))
}
