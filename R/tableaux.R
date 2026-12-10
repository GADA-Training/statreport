
#' Construire un tableau flextable a partir de blocs
#'
#' @param blocs Liste de blocs produits par \code{\link{bloc_categorielle}}
#'   ou \code{\link{bloc_quantitative}}.
#' @param noms_groupes Noms des groupes (niveaux du facteur).
#' @param entetes_groupes Entetes de colonnes (par defaut, \code{noms_groupes}).
#' @param titre_colonne Titre de la 1ere colonne.
#' @param police Police du tableau ; NULL = police du style.
#' @param taille Taille de police ; NULL = taille du style.
#' @param style Nom d'un style de tableau (NULL = style courant, voir \code{\link{styles_tableaux}}).
#' @return Un objet \code{flextable}.
#' @export
construire_ft <- function(blocs, noms_groupes, entetes_groupes = noms_groupes,
                          titre_colonne = "Caract\u00e9ristique",
                          police = NULL, taille = NULL, style = NULL) {
  cols_val <- c(noms_groupes, "Ensemble")
  lignes <- list(); gras <- integer(0); i <- 0

  vide <- function() stats::setNames(rep("", length(cols_val)), cols_val)

  for (b in blocs) {
    if (b$type == "cat") {
      i <- i + 1; gras <- c(gras, i)
      lignes[[i]] <- c(list(Caracteristique = b$variable), as.list(vide()),
                       list(Test = b$test, p = fmt_p(b$p)))
      for (k in seq_len(nrow(b$modalites))) {
        i <- i + 1
        lignes[[i]] <- c(
          list(Caracteristique = paste0("    ", b$modalites$Modalite[k])),
          as.list(unlist(b$modalites[k, cols_val, drop = FALSE])),
          list(Test = "", p = ""))
      }
    } else {
      i <- i + 1; gras <- c(gras, i)
      lignes[[i]] <- c(
        list(Caracteristique = paste0(b$variable, " (", b$statistique, ")")),
        as.list(b$valeurs[cols_val]),
        list(Test = b$test, p = fmt_p(b$p)))
    }
  }

  df <- do.call(rbind, lapply(lignes, function(l)
    as.data.frame(l, stringsAsFactors = FALSE, check.names = FALSE)))
  noms_internes <- c("Caracteristique", paste0("c", seq_along(cols_val)), "Test", "p")
  names(df) <- noms_internes

  etiquettes <- c(titre_colonne, entetes_groupes, "Ensemble", "Test", "p")
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(
    ft, values = stats::setNames(as.list(etiquettes), noms_internes))
  ft <- flextable::align(ft, j = seq_along(cols_val) + 1, align = "center", part = "all")
  ft <- flextable::align(ft, j = c(length(cols_val) + 2, length(cols_val) + 3),
                         align = "center", part = "all")
  if (length(gras)) ft <- flextable::bold(ft, i = gras, j = 1, part = "body")
  appliquer_style_ft(ft, style = style, taille = taille, police = police)
}
