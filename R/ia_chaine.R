# Chaine de secours : essaie les fournisseurs dans l'ordre, saute ceux qui
# sont en refroidissement ou au quota du jour, et renvoie la premiere reponse.

.ia_etat <- new.env(parent = emptyenv())

`%ou%` <- function(x, y) if (is.null(x)) y else x

ia_fournisseurs_disponibles <- function(config = ia_fournisseurs_config()) {
  a_cle <- vapply(config, function(f) nzchar(Sys.getenv(f$cle_env, "")), logical(1))
  config[a_cle]
}

.ia_cle_jour <- function(nom) paste0("quota_", nom, "_", format(Sys.Date()))

.ia_appels_jour <- function(nom) get0(.ia_cle_jour(nom), envir = .ia_etat, ifnotfound = 0)

.ia_en_refroidissement <- function(nom) {
  fin <- get0(paste0("froid_", nom), envir = .ia_etat, ifnotfound = NULL)
  !is.null(fin) && Sys.time() < fin
}

.ia_mettre_en_refroidissement <- function(nom, secondes) {
  assign(paste0("froid_", nom), Sys.time() + secondes, envir = .ia_etat)
}

ia_repondre_chaine <- function(messages,
                               fournisseurs = ia_fournisseurs_disponibles(),
                               refroidissement = 300) {
  if (length(fournisseurs) == 0) {
    stop("Aucun fournisseur configure : definissez au moins une cle d'API dans ",
         "les variables d'environnement (ex. GROQ_API_KEY).", call. = FALSE)
  }

  echecs <- character(0)

  for (nom in names(fournisseurs)) {
    f <- fournisseurs[[nom]]

    if (.ia_en_refroidissement(nom)) {
      echecs <- c(echecs, paste0(f$nom, " : en pause (erreur recente)"))
      next
    }
    if (.ia_appels_jour(nom) >= f$quota_jour) {
      echecs <- c(echecs, paste0(f$nom, " : quota du jour atteint"))
      next
    }

    assign(.ia_cle_jour(nom), .ia_appels_jour(nom) + 1, envir = .ia_etat)
    rep <- ia_appeler_fournisseur(f, messages)

    if (isTRUE(rep$ok)) {
      return(list(texte = rep$texte, fournisseur = f$nom))
    }

    switch(rep$raison,
           limite = , reseau = , serveur = .ia_mettre_en_refroidissement(nom, refroidissement),
           cle_refusee = .ia_mettre_en_refroidissement(nom, 1e9),
           NULL
    )

    echecs <- c(echecs, paste0(f$nom, " : ", rep$raison))
    message(f$nom, " indisponible (", rep$raison, "), essai du suivant.")
  }

  stop("Aucun fournisseur n'a repondu.\n",
       paste0("  - ", echecs, collapse = "\n"),
       call. = FALSE)
}
