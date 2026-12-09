
#' Carte choropleth d'un indicateur par zone
#'
#' @param carte_sf Objet sf (polygones).
#' @param variable Colonne a representer.
#' @param titre Titre.
#' @param legende Libelle de la legende.
#' @return Un objet ggplot.
#' @export
carte_choropleth <- function(carte_sf, variable, titre = NULL, legende = variable) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Installez le package sf.")
  ggplot2::ggplot(carte_sf) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[variable]]), colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_viridis_c(option = "cividis", name = legende) +
    ggplot2::labs(title = titre) +
    ggplot2::theme_void(base_family = "serif") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   legend.position = "right")
}

