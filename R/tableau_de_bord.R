#' Creer un tableau de bord interactif Quarto
#'
#' Ecrit les donnees (RDS) et un fichier .qmd au format dashboard.
#' Ouvrez le .qmd dans RStudio puis cliquez sur Render (necessite Quarto).
#'
#' @param donnees data.frame.
#' @param variable_groupe Colonne de groupe.
#' @param variables_quanti Variables quantitatives.
#' @param variables_cat Variables categorielles.
#' @param dossier Dossier de sortie.
#' @param titre Titre du tableau de bord.
#' @return Chemin du fichier .qmd (invisible).
#' @export
creer_tableau_de_bord <- function(donnees, variable_groupe, variables_quanti = character(0),
                                  variables_cat = character(0), dossier = ".",
                                  titre = "Tableau de bord") {
  dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  saveRDS(donnees, file.path(dossier, "donnees_tableau_de_bord.rds"))
  vec <- function(x) paste0("c(", paste0('"', x, '"', collapse = ", "), ")")
  modele <- c(
    "---",
    "title: \"TITRE_TB\"",
    "format:",
    "  dashboard:",
    "    orientation: columns",
    "    theme: cosmo",
    "---",
    "",
    "```{r}",
    "#| include: false",
    "library(statreport)",
    "d <- readRDS('donnees_tableau_de_bord.rds')",
    "d$groupe <- factor(d[['GROUPE_TB']])",
    "vars_quanti <- VARS_Q_TB",
    "vars_cat <- VARS_C_TB",
    "audit <- audit_donnees(d[, setdiff(names(d), c('groupe', 'GROUPE_TB')), drop = FALSE], 'GROUPE_TB')",
    "```",
    "",
    "## Colonne {width=30%}",
    "",
    "### Indicateurs",
    "",
    "```{r}",
    "cat('Observations :', nrow(d), '\\n')",
    "cat('Groupes :', nlevels(d$groupe), '\\n')",
    "cat('Score de qualite :', audit$score_qualite, '/ 100\\n')",
    "```",
    "",
    "## Colonne {width=70%}",
    "",
    "### Qualite des donnees",
    "",
    "```{r}",
    "knitr::kable(audit$synthese)",
    "```",
    "",
    "### Distributions",
    "",
    "```{r}",
    "for (v in vars_quanti) print(graphique_boxplot_lettres(d, v, 'groupe', titre = v))",
    "```",
    "",
    "### Repartitions",
    "",
    "```{r}",
    "for (v in vars_cat) print(graphique_barres_empilees(d, v, 'groupe', titre = v))",
    "```"
  )
  modele <- gsub("TITRE_TB", titre, modele, fixed = TRUE)
  modele <- gsub("GROUPE_TB", variable_groupe, modele, fixed = TRUE)
  modele <- gsub("VARS_Q_TB", vec(variables_quanti), modele, fixed = TRUE)
  modele <- gsub("VARS_C_TB", vec(variables_cat), modele, fixed = TRUE)
  chemin <- file.path(dossier, "tableau_de_bord.qmd")
  writeLines(modele, chemin, useBytes = TRUE)
  message("Tableau de bord ecrit : ", normalizePath(chemin))
  invisible(chemin)
}
