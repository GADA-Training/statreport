
# Utilitaires internes de la version 0.2

safe <- function(expr) tryCatch(expr, error = function(e) NA_real_)

# Intervalle de confiance bootstrap, reproductible sans toucher a la graine globale
ic_bootstrap <- function(n, fn, B = 1000, graine = 2026, niveau = 0.95) {
  vals <- withr::with_seed(graine, vapply(seq_len(B), function(b) {
    i <- sample.int(n, replace = TRUE)
    tryCatch(as.numeric(fn(i)), error = function(e) NA_real_)
  }, numeric(1)))
  vals <- vals[is.finite(vals)]
  if (length(vals) < 50) return(c(NA_real_, NA_real_))
  a <- (1 - niveau) / 2
  as.numeric(stats::quantile(vals, c(a, 1 - a), names = FALSE))
}

fmt_ic <- function(est, lo, hi, digits = 2) {
  if (is.na(est)) return("NA")
  if (is.na(lo) || is.na(hi)) return(fmt_num(est, digits))
  sprintf("%s [%s ; %s]", fmt_num(est, digits), fmt_num(lo, digits), fmt_num(hi, digits))
}

aberrantes_iqr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 4) return(0L)
  q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  as.integer(sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr))
}

seuils_effet <- list(d = c(0.2, 0.5, 0.8), r = c(0.1, 0.3, 0.5),
                     eta2 = c(0.01, 0.06, 0.14), v = c(0.1, 0.3, 0.5))

classer_effet <- function(x, famille = "d") {
  if (is.na(x)) return("")
  s <- seuils_effet[[famille]]
  a <- abs(x)
  if (a < s[1]) "negligeable" else if (a < s[2]) "petit" else if (a < s[3]) "moyen" else "grand"
}

style_ft <- function(ft, taille = 9) {
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = taille, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::theme_booktabs(ft)
  flextable::autofit(ft)
}

