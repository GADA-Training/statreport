
# Fonctions internes de formatage (virgule francaise)

fmt_num <- function(x, digits = 1) {
  formatC(x, format = "f", digits = digits, decimal.mark = ",")
}

etoile_p <- function(p) {
  ifelse(is.na(p), "",
    ifelse(p < 0.001, "***",
      ifelse(p < 0.01, "**",
        ifelse(p < 0.05, "*", "ns"))))
}

fmt_p <- function(p) {
  if (is.na(p)) return("NA")
  paste0(if (p < 0.001) "<0,001" else fmt_num(p, 3), " ", etoile_p(p))
}

fmt_np <- function(n, p) {
  paste0(as.integer(n), " (", fmt_num(p, 1), ")")
}

