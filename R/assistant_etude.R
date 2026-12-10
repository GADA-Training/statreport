# Assistant d'etude : de la base de donnees au premier resultat, pas a pas.
# Textes en ASCII (sans accents) pour la compatibilite des fichiers source.

#' Classer une phrase d'objectif en type d'analyse
#'
#' Regles en francais : la phrase est comparee a des mots-cles. Les accents
#' sont ignores. Seul le type "comparer" est calcule par l'assistant pour
#' l'instant ; les autres sont reconnus et signales.
#'
#' @param texte Phrase decrivant l'objectif, par exemple
#'   "comparer l'acces a l'eau selon le site".
#' @return Liste : type ("comparer", "appaire", "association", "proportion",
#'   "modeliser", "decrire" ou NA) et explication.
#' @examples
#' classer_objectif("comparer le revenu selon le site")$type
#' @export
classer_objectif <- function(texte) {
  checkmate::assert_string(texte)
  t <- iconv(tolower(texte), from = "UTF-8", to = "ASCII//TRANSLIT")
  if (is.na(t)) t <- tolower(texte)
  type <- if (grepl("avant.*apres|apres.*avant|mesures? repetee|appaire|meme(s)? (personnes|menages|individus)", t)) {
    "appaire"
  } else if (grepl("associ|correl|lien entre|relation entre|liaison", t)) {
    "association"
  } else if (grepl("predi|explique|determinant|influence|facteurs? de", t)) {
    "modeliser"
  } else if (grepl("proportion|pourcentage|taux|prevalence|part des", t)) {
    "proportion"
  } else if (grepl("compar|differ|selon|par rapport|effet de|entre les groupes", t)) {
    "comparer"
  } else if (grepl("decri|profil|caracteris|repartition|distribution|combien", t)) {
    "decrire"
  } else {
    NA_character_
  }
  explications <- c(
    comparer = "Comparer des groupes sur une variable (test choisi selon le type de variable).",
    appaire = "Comparer deux mesures sur les memes personnes (test apparie). Pas encore calcule par l'assistant.",
    association = "Mesurer le lien entre deux variables (correlation). Pas encore calcule par l'assistant.",
    proportion = "Estimer ou comparer des proportions. Pas encore calcule par l'assistant.",
    modeliser = "Expliquer ou predire un resultat a partir de plusieurs facteurs. Pas encore calcule par l'assistant.",
    decrire = "Decrire la population (effectifs, moyennes, proportions). Pas encore calcule par l'assistant."
  )
  list(type = type,
       explication = if (is.na(type)) {
         "Objectif non reconnu : utilisez un verbe comme comparer, associer, predire ou decrire."
       } else {
         unname(explications[type])
       })
}

#' Typer les variables d'une base
#'
#' @param donnees data.frame.
#' @return data.frame : variable, type ("quantitative", "binaire",
#'   "categorielle" ou "date") et n_modalites.
#' @examples
#' typer_variables(data.frame(x = c(1.2, 3.4, 2.2), b = c(0, 1, 1), c = c("a", "b", "a")))
#' @export
typer_variables <- function(donnees) {
  checkmate::assert_data_frame(donnees)
  types <- vapply(donnees, function(x) {
    n <- length(unique(stats::na.omit(x)))
    if (inherits(x, c("Date", "POSIXct", "POSIXt"))) {
      "date"
    } else if (is.numeric(x) && n <= 2) {
      "binaire"
    } else if (is.numeric(x)) {
      "quantitative"
    } else {
      "categorielle"
    }
  }, character(1))
  data.frame(variable = names(donnees),
             type = unname(types),
             n_modalites = vapply(donnees, function(x) length(unique(stats::na.omit(x))),
                                  integer(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

#' Assistant d'etude pas a pas
#'
#' Importe la base (export Kobo ou csv), controle sa qualite, demande les
#' objectifs, choisit le test selon le type de variable et produit le tableau
#' des analyses. En mode non interactif, fournir `objectifs` :
#' une liste de listes `list(texte, variable, groupe)`.
#'
#' @param chemin Fichier xlsx ou csv (si `donnees` n'est pas fourni).
#' @param donnees data.frame deja importe (optionnel).
#' @param feuille Feuille du fichier xlsx.
#' @param objectifs Liste d'objectifs (mode non interactif).
#' @param titre Titre de l'etude, utilise dans le plan.
#' @param fichier_plan Chemin optionnel pour enregistrer le plan au format YAML.
#' @param interactif Logique. TRUE pour poser les questions dans la console.
#' @return Liste invisible : donnees, audit, types, objectifs, resultats, plan, tableau.
#' @export
assistant_etude <- function(chemin = NULL, donnees = NULL, feuille = 1,
                            objectifs = NULL, titre = "Etude",
                            fichier_plan = NULL, interactif = interactive()) {
  if (is.null(donnees)) {
    if (is.null(chemin)) {
      if (!interactif) stop("Indiquez 'chemin' ou 'donnees'.", call. = FALSE)
      chemin <- readline("Etape 1/4 - Chemin du fichier (xlsx ou csv) : ")
    }
    donnees <- importer_kobo(chemin, feuille = feuille)
  }
  cat(sprintf("Etape 1/4 - Base prete : %d lignes, %d variables.\n",
              nrow(donnees), ncol(donnees)))

  audit <- audit_donnees(donnees)
  types <- typer_variables(donnees)
  cat(sprintf("Etape 2/4 - Qualite des donnees : score %s / 100.\n", audit$score_qualite))
  for (p in audit$problemes) cat("  - ", p, "\n", sep = "")
  cat("Variables disponibles :\n")
  print(types, row.names = FALSE)

  if (is.null(objectifs)) {
    if (!interactif) stop("Fournissez 'objectifs' ou lancez l'assistant en mode interactif.", call. = FALSE)
    objectifs <- saisir_objectifs(donnees, types)
  }
  if (length(objectifs) == 0) {
    cat("Aucun objectif calculable retenu.\n")
    return(invisible(list(donnees = donnees, audit = audit, types = types)))
  }

  cat("Etape 3/4 - Analyses par objectif :\n")
  resultats <- list()
  plan_objs <- list()
  for (k in seq_along(objectifs)) {
    o <- objectifs[[k]]
    v <- donnees[[o$variable]]
    g <- donnees[[o$groupe]]
    cat(sprintf("\nObjectif %d : %s\n", k, o$texte))
    if (is.numeric(v) && length(unique(stats::na.omit(v))) > 2) {
      plan_objs <- c(plan_objs, list(list(titre = o$texte,
                                          variables_quanti = o$variable,
                                          variables_cat = character(0),
                                          comparaison = o$groupe)))
    } else {
      res <- tester_categoriel_complet(v, g)
      cat("  Test retenu : ", res$methode, "\n", sep = "")
      cat("  p-valeur : ", format(res$p_value, digits = 4), "\n", sep = "")
      print(table(Variable = v, Groupe = g))
      resultats[[k]] <- res
    }
  }

  plan <- NULL
  tab <- NULL
  if (length(plan_objs) > 0) {
    plan <- list(titre = titre, groupe = objectifs[[1]]$groupe,
                 objectifs = lapply(seq_along(plan_objs),
                                    function(i) c(list(numero = i), plan_objs[[i]])))
    if (!is.null(fichier_plan)) yaml::write_yaml(plan, fichier_plan)
    tab <- plan_analyses(plan, donnees)
    cat("\nEtape 4/4 - Plan d'analyses (variables quantitatives) :\n")
    print(tab, row.names = FALSE)
  }
  cat("\nEtape 4/4 - Termine. Pour le rapport Word : ?generer_rapport_pro\n")
  invisible(list(donnees = donnees, audit = audit, types = types,
                 objectifs = objectifs, resultats = resultats,
                 plan = plan, tableau = tab))
}

# Saisie interactive des objectifs (console).
saisir_objectifs <- function(donnees, types) {
  objectifs <- list()
  repeat {
    texte <- trimws(readline("Objectif en une phrase (vide pour terminer) : "))
    if (!nzchar(texte)) break
    cl <- classer_objectif(texte)
    if (is.na(cl$type)) {
      cat(cl$explication, "\n")
      next
    }
    cat("Type reconnu : ", cl$type, ". ", cl$explication, "\n", sep = "")
    if (!identical(cl$type, "comparer")) {
      cat("Cet objectif n'est pas encore calcule par l'assistant : il est ignore pour l'instant.\n")
      next
    }
    v <- choisir_variable("Numero de la variable a mesurer (resultat)",
                          seq_len(nrow(types)), types)
    g <- choisir_variable("Numero de la variable de groupe (2 a 10 modalites)",
                          which(types$n_modalites >= 2 & types$n_modalites <= 10), types)
    objectifs <- c(objectifs, list(list(texte = texte, variable = v, groupe = g)))
    cat("Objectif enregistre.\n")
  }
  objectifs
}

# Choix d'une variable par son numero, avec nouvelle saisie si invalide.
choisir_variable <- function(invite, indices, types) {
  for (k in indices) cat(sprintf("  %d. %s (%s)\n", k, types$variable[k], types$type[k]))
  repeat {
    choix <- suppressWarnings(as.integer(readline(paste0(invite, " : "))))
    if (!is.na(choix) && choix %in% indices) return(types$variable[choix])
    cat("Numero invalide, reessayez.\n")
  }
}
