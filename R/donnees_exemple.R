
#' Jeu de donnees fictif pour tester le package
#'
#' @param n Nombre de lignes.
#' @param graine Graine aleatoire (reproductibilite).
#' @return Un data.frame avec region, sexe, niveau, satisfaction, age, revenu, score.
#' @examples
#' head(donnees_exemple())
#' @export
donnees_exemple <- function(n = 150, graine = 123) {
  set.seed(graine)
  region <- sample(c("Nord", "Centre", "Sud"), n, replace = TRUE)
  decal <- c(Nord = 0, Centre = 5, Sud = 10)[region]
  data.frame(
    region       = region,
    sexe         = sample(c("Femme", "Homme"), n, replace = TRUE),
    niveau       = sample(c("Primaire", "Secondaire", "Superieur"), n,
                          replace = TRUE, prob = c(0.3, 0.45, 0.25)),
    satisfaction = sample(c("Faible", "Moyenne", "Elevee"), n, replace = TRUE),
    age          = round(stats::rnorm(n, 35, 10)),
    revenu       = round(stats::rlnorm(n, 5, 0.6)),
    score        = round(stats::rnorm(n, 60 + decal, 12), 1),
    stringsAsFactors = FALSE
  )
}

