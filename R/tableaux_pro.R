
#' Tableau 1 de caracteristiques (format publication)
#'
#' P-values, q-values (Benjamini-Hochberg) et mise en gras des valeurs significatives.
#'
#' @param donnees data.frame.
#' @param groupe Colonne de groupe.
#' @param variables_cat Variables categorielles.
#' @param variables_quanti Variables quantitatives.
#' @return Un objet flextable.
#' @export
table1_pro <- function(donnees, groupe, variables_cat = character(0),
                       variables_quanti = character(0)) {
  if (!requireNamespace("gtsummary", quietly = TRUE)) stop("Installez le package gtsummary.")
  d <- donnees[, c(groupe, variables_cat, variables_quanti), drop = FALSE]
  names(d)[1] <- "groupe"
  d$groupe <- factor(d$groupe)
  for (v in variables_cat) d[[v]] <- factor(d[[v]])
  for (v in variables_quanti) d[[v]] <- suppressWarnings(as.numeric(d[[v]]))
  tbl <- gtsummary::tbl_summary(d, by = "groupe", missing = "ifany",
           statistic = list(gtsummary::all_continuous() ~ "{mean} ({sd})"))
  tbl <- gtsummary::add_p(tbl, test = list(
    gtsummary::all_continuous() ~ "kruskal.test",
    gtsummary::all_categorical() ~ "chisq.test"))
  tbl <- gtsummary::add_q(tbl, method = "BH")
  tbl <- gtsummary::bold_p(tbl, t = 0.05, q = TRUE)
  gtsummary::as_flex_table(tbl)
}

