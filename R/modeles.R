
#' Modele de regression avec coefficients, IC 95 % et rapports exponentiels
#'
#' @param formule Formule du modele.
#' @param donnees data.frame.
#' @param famille "lineaire", "logistique", "poisson" ou "binomiale_negative".
#' @return Liste : modele, coefficients, aic, n.
#' @examples
#' modele_regression(score ~ region + age, donnees_exemple())
#' @export
modele_regression <- function(formule, donnees,
                              famille = c("lineaire", "logistique", "poisson", "binomiale_negative")) {
  famille <- match.arg(famille)
  checkmate::assert_formula(formule)
  m <- switch(famille,
    lineaire = stats::lm(formule, data = donnees),
    logistique = stats::glm(formule, data = donnees, family = stats::binomial()),
    poisson = stats::glm(formule, data = donnees, family = stats::poisson()),
    binomiale_negative = {
      if (!requireNamespace("MASS", quietly = TRUE)) stop("Installez le package MASS.")
      MASS::glm.nb(formule, data = donnees)
    })
  coefs <- summary(m)$coefficients
  est <- coefs[, 1]
  p <- coefs[, ncol(coefs)]
  ic <- if (famille == "lineaire") stats::confint(m) else stats::confint.default(m)
  tab <- data.frame(terme = rownames(coefs), estimation = est,
                    ic_bas = ic[, 1], ic_haut = ic[, 2], p = p,
                    stringsAsFactors = FALSE)
  if (famille != "lineaire") {
    tab$rapport_exp <- exp(est)
    tab$rapport_exp_ic_bas <- exp(ic[, 1])
    tab$rapport_exp_ic_haut <- exp(ic[, 2])
  }
  list(modele = m, coefficients = tab, aic = stats::AIC(m), n = stats::nobs(m))
}

#' Modele lineaire mixte (effets aleatoires)
#'
#' Exemple de formule : score ~ pratique + age + (1 | commune)
#'
#' @param formule Formule avec effet aleatoire.
#' @param donnees data.frame.
#' @return Liste : modele, coefficients, icc.
#' @export
modele_mixte <- function(formule, donnees) {
  for (p in c("lme4", "lmerTest")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Installez le package ", p, ".")
  }
  m <- lmerTest::lmer(formule, data = donnees)
  coefs <- summary(m)$coefficients
  est <- coefs[, "Estimate"]; se <- coefs[, "Std. Error"]
  tab <- data.frame(terme = rownames(coefs), estimation = est,
                    ic_bas = est - 1.96 * se, ic_haut = est + 1.96 * se,
                    p = coefs[, "Pr(>|t|)"], stringsAsFactors = FALSE)
  vc <- as.data.frame(lme4::VarCorr(m))
  icc <- vc$vcov[1] / sum(vc$vcov)
  list(modele = m, coefficients = tab, icc = icc)
}

#' Diagnostics d'un modele (residus et Q-Q plot)
#'
#' @param modele Objet lm ou glm.
#' @return Liste de deux objets ggplot : residus et qq.
#' @export
graphique_diagnostics <- function(modele) {
  d <- data.frame(ajustees = as.numeric(stats::fitted(modele)),
                  residus = as.numeric(stats::residuals(modele)))
  p1 <- ggplot2::ggplot(d, ggplot2::aes(x = ajustees, y = residus)) +
    ggplot2::geom_point(alpha = 0.5) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
    ggplot2::labs(title = "R\u00e9sidus en fonction des valeurs ajust\u00e9es",
                  x = "Valeurs ajust\u00e9es", y = "R\u00e9sidus") +
    theme_pro()
  qq <- stats::qqnorm(d$residus, plot.it = FALSE)
  q <- data.frame(th = qq$x, emp = qq$y)
  p2 <- ggplot2::ggplot(q, ggplot2::aes(x = th, y = emp)) +
    ggplot2::geom_point(alpha = 0.5) +
    ggplot2::geom_abline(intercept = mean(d$residus), slope = stats::sd(d$residus),
                         linetype = "dashed") +
    ggplot2::labs(title = "Q-Q plot des r\u00e9sidus",
                  x = "Quantiles th\u00e9oriques", y = "Quantiles observ\u00e9s") +
    theme_pro()
  list(residus = p1, qq = p2)
}

