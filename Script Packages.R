# =============================================================================
#  CREER LE PACKAGE "statreport" ET L'HEBERGER SUR GITHUB  (RStudio)
#  Package generique : choix/verification automatique des tests statistiques,
#  tableaux (flextable), figures (ggplot2) et rapport Word (officer).
#
#  COMMENT UTILISER CE SCRIPT
#  - Ouvrez-le dans RStudio et executez-le ETAPE PAR ETAPE (Ctrl + Entree).
#  - Modifiez uniquement la section "0. VOS INFORMATIONS".
#  - Les etapes 7 a 9 (GitHub) demandent une connexion internet et un compte
#    GitHub gratuit (https://github.com).
# =============================================================================


# -----------------------------------------------------------------------------
# 0. VOS INFORMATIONS  (A MODIFIER)
# -----------------------------------------------------------------------------
prenom      <- "GeoAgri"                       # nom affiche sur le profil GitHub
nom         <- "Data Analytics"
email       <- "gadasolution.rdc@gmail.com"    # a verifier : doit etre l'e-mail du compte GitHub
pseudo_gh   <- "GADA-Training"                 # github.com/GADA-Training
dossier_pkg <- "~/statreport"                  # sous Windows : Documents/statreport


# -----------------------------------------------------------------------------
# 1. INSTALLER LES OUTILS DE DEVELOPPEMENT ET LES DEPENDANCES  (une seule fois)
# -----------------------------------------------------------------------------
install.packages(c(
  "usethis", "devtools", "roxygen2", "testthat", "gitcreds", "gh", "pkgdown",
  # dependances du package
  "readxl", "officer", "flextable", "ggplot2", "scales"
))
# Sous Windows, installez aussi Rtools si RStudio vous le demande
# (https://cran.r-project.org/bin/windows/Rtools/), et Git :
# https://git-scm.com/downloads


# -----------------------------------------------------------------------------
# 2. CONFIGURER GIT (une seule fois sur votre ordinateur)
# -----------------------------------------------------------------------------
usethis::use_git_config(user.name = paste(prenom, nom), user.email = email)


# -----------------------------------------------------------------------------
# 3. CREER LE SQUELETTE DU PACKAGE
# -----------------------------------------------------------------------------
dossier_pkg <- path.expand(dossier_pkg)

usethis::create_package(
  path   = dossier_pkg,
  fields = list(
    Title       = "Analyses Statistiques Automatisees et Rapports Word",
    Version     = "0.1.0",
    `Authors@R` = sprintf(
      'person("%s", "%s", email = "%s", role = c("aut", "cre"))',
      prenom, nom, email),
    Description = paste(
      "Choix automatique et verification des conditions d'application de tests",
      "statistiques (khi-deux, Fisher, t de Student/Welch, Wilcoxon, ANOVA,",
      "Kruskal-Wallis), tableaux flextable, figures ggplot2 et generation",
      "d'un rapport Word complet pour n'importe quelle etude."),
    Language    = "fr"
  ),
  rstudio = TRUE,
  open    = FALSE
)

# On travaille maintenant DANS le projet cree
usethis::proj_set(dossier_pkg)
setwd(dossier_pkg)

usethis::use_gpl3_license()        # licence libre
usethis::use_roxygen_md()          # documentation automatique

usethis::use_package("R", type = "Depends", min_version = "4.0.0")
for (p in c("readxl", "officer", "flextable", "ggplot2", "scales",
            "stats", "utils", "tools", "grDevices")) {
  usethis::use_package(p, type = "Imports")
}
usethis::use_package("testthat", type = "Suggests")


# -----------------------------------------------------------------------------
# 4. ECRIRE LES FICHIERS DU PACKAGE
#    (chaque fichier est ecrit dans le dossier R/ ; ne rien modifier ici)
# -----------------------------------------------------------------------------
ecrire <- function(chemin_relatif, contenu) {
  chemin <- file.path(dossier_pkg, chemin_relatif)
  dir.create(dirname(chemin), recursive = TRUE, showWarnings = FALSE)
  writeLines(contenu, chemin, useBytes = TRUE)
  message("Ecrit : ", chemin_relatif)
}

# ---- 4.1  R/statreport-package.R --------------------------------------------
ecrire("R/statreport-package.R", r"---(
#' statreport : analyses statistiques automatisees et rapports Word
#'
#' Choix et verification automatiques des tests statistiques, tableaux,
#' figures et rapport Word pour n'importe quelle etude.
#'
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c("g", "v", "pct", "modalite", "etiquette"))
)---")

# ---- 4.2  R/utils.R ---------------------------------------------------------
ecrire("R/utils.R", r"---(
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
)---")

# ---- 4.3  R/choix_test.R ----------------------------------------------------
ecrire("R/choix_test.R", r"---(
# Test de Levene (version Brown-Forsythe, centre sur la mediane)
levene_p <- function(v, g) {
  med <- stats::ave(v, g, FUN = stats::median)
  z   <- abs(v - med)
  tab <- summary(stats::aov(z ~ g))[[1]]
  tab[["Pr(>F)"]][1]
}

#' Verifier les conditions d'application et choisir le test
#'
#' Pour une variable quantitative comparee entre groupes : teste la normalite
#' dans chaque groupe (Shapiro-Wilk, si 3 <= n <= 5000) et l'homogeneite des
#' variances (Levene), puis recommande le test adapte :
#' \itemize{
#'   \item 2 groupes : t de Welch (normalite OK) ou Wilcoxon-Mann-Whitney ;
#'   \item 3 groupes ou plus : ANOVA (normalite + variances homogenes),
#'     ANOVA de Welch (normalite mais variances inegales) ou Kruskal-Wallis.
#' }
#'
#' @param valeurs Vecteur numerique.
#' @param groupe Vecteur (ou facteur) definissant les groupes.
#' @param alpha Seuil de signification (defaut 0.05).
#' @return Une liste : \code{test_recommande}, \code{normalite_par_groupe}
#'   (data.frame), \code{normalite_ok}, \code{homogeneite_p},
#'   \code{homogeneite_ok}, \code{n_groupes}.
#' @examples
#' verifier_conditions(mtcars$mpg, mtcars$cyl)
#' @export
verifier_conditions <- function(valeurs, groupe, alpha = 0.05) {
  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  n_grp <- nlevels(d$g)
  if (n_grp < 2) stop("Il faut au moins 2 groupes avec des donnees.")

  niveaux <- levels(d$g)
  n_par_g <- as.integer(table(d$g)[niveaux])
  p_norm <- vapply(niveaux, function(l) {
    x <- d$v[d$g == l]
    if (length(x) >= 3 && length(x) <= 5000 && stats::sd(x) > 0) {
      tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
    } else NA_real_
  }, numeric(1))

  # Normalite : OK si p > alpha ; si n > 5000 on l'accepte (theoreme central limite)
  ok_g <- ifelse(n_par_g > 5000, TRUE, !is.na(p_norm) & p_norm > alpha)
  normalite_ok <- all(ok_g)

  p_homog <- tryCatch(levene_p(d$v, d$g), error = function(e) NA_real_)
  homogeneite_ok <- isTRUE(p_homog > alpha)

  test_recommande <- if (n_grp == 2) {
    if (normalite_ok) "t.test" else "wilcox.test"
  } else {
    if (normalite_ok && homogeneite_ok) "anova"
    else if (normalite_ok) "oneway.test"
    else "kruskal.test"
  }

  list(
    test_recommande      = test_recommande,
    normalite_par_groupe = data.frame(groupe = niveaux, n = n_par_g,
                                      p_shapiro = p_norm,
                                      row.names = NULL),
    normalite_ok   = normalite_ok,
    homogeneite_p  = p_homog,
    homogeneite_ok = homogeneite_ok,
    n_groupes      = n_grp
  )
}

# Noms francais des tests
nom_test_fr <- function(code) {
  switch(code,
    t.test       = "t de Welch",
    wilcox.test  = "Wilcoxon-Mann-Whitney",
    anova        = "ANOVA",
    oneway.test  = "ANOVA de Welch",
    kruskal.test = "Kruskal-Wallis",
    chisq        = "Khi-deux",
    fisher       = "Fisher exact",
    code)
}

#' Executer automatiquement le test statistique approprie
#'
#' Verifie les conditions d'application puis execute le test recommande
#' (ou celui impose par \code{test_force}).
#'
#' @param valeurs Vecteur numerique (type "quanti") ou categoriel (type "cat").
#' @param groupe Vecteur de groupes.
#' @param type \code{"quanti"} (defaut) ou \code{"cat"}.
#' @param test_force \code{NULL} (choix automatique) ou l'un de :
#'   "t.test", "wilcox.test", "anova", "oneway.test", "kruskal.test"
#'   (variables quantitatives) ; "chisq" ou "fisher" (variables categorielles).
#' @return Une liste : \code{code} (nom R du test), \code{nom} (nom francais),
#'   \code{p} (p-value), \code{objet} (resultat du test) et, pour le type
#'   "quanti", \code{conditions}.
#' @examples
#' executer_test(mtcars$mpg, mtcars$cyl)
#' executer_test(mtcars$gear, mtcars$cyl, type = "cat")
#' @export
executer_test <- function(valeurs, groupe, type = c("quanti", "cat"),
                          test_force = NULL) {
  type <- match.arg(type)

  if (type == "cat") {
    x <- factor(valeurs); g <- factor(groupe)
    ok <- !is.na(x) & !is.na(g)
    tab <- table(droplevels(x[ok]), droplevels(g[ok]))
    if (nrow(tab) < 2 || ncol(tab) < 2) {
      return(list(code = "chisq", nom = nom_test_fr("chisq"),
                  p = NA_real_, objet = NULL))
    }
    ch <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    utiliser_fisher <- if (!is.null(test_force)) test_force == "fisher"
                       else any(ch$expected < 5)
    if (utiliser_fisher) {
      ft <- tryCatch(
        stats::fisher.test(tab, workspace = 2e7),
        error = function(e) {
          set.seed(123)
          stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)
        })
      return(list(code = "fisher", nom = nom_test_fr("fisher"),
                  p = ft$p.value, objet = ft))
    }
    return(list(code = "chisq", nom = nom_test_fr("chisq"),
                p = ch$p.value, objet = ch))
  }

  # --- variable quantitative ---
  cond <- verifier_conditions(valeurs, groupe)
  code <- if (!is.null(test_force)) test_force else cond$test_recommande
  d <- data.frame(v = suppressWarnings(as.numeric(valeurs)), g = factor(groupe))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)

  if (code %in% c("t.test", "wilcox.test") && nlevels(d$g) != 2) {
    stop("Le test '", code, "' exige exactement 2 groupes.")
  }

  res <- switch(code,
    t.test       = stats::t.test(v ~ g, data = d),
    wilcox.test  = suppressWarnings(stats::wilcox.test(v ~ g, data = d, exact = FALSE)),
    anova        = stats::aov(v ~ g, data = d),
    oneway.test  = stats::oneway.test(v ~ g, data = d),
    kruskal.test = stats::kruskal.test(v ~ g, data = d),
    stop("Test inconnu : ", code))

  p <- if (code == "anova") summary(res)[[1]][["Pr(>F)"]][1] else res$p.value

  list(code = code, nom = nom_test_fr(code), p = p,
       objet = res, conditions = cond)
}
)---")

# ---- 4.4  R/blocs.R ---------------------------------------------------------
ecrire("R/blocs.R", r"---(
#' Bloc de resultats pour une variable categorielle
#'
#' Effectifs (pourcentages en colonne) par groupe et test d'association
#' (khi-deux, ou Fisher si des effectifs theoriques sont < 5).
#'
#' @param x Vecteur categoriel.
#' @param groupe Vecteur de groupes.
#' @param nom_variable Nom a afficher.
#' @param test_force \code{NULL}, "chisq" ou "fisher".
#' @return Une liste utilisable par \code{\link{construire_ft}}.
#' @examples
#' bloc_categorielle(mtcars$gear, mtcars$cyl, "Vitesses")
#' @export
bloc_categorielle <- function(x, groupe, nom_variable = "Variable",
                              test_force = NULL) {
  g <- factor(groupe)
  x <- factor(x)
  ok <- !is.na(x) & !is.na(g)
  x <- droplevels(x[ok]); g <- g[ok]

  tab <- table(x, g)                       # g garde tous ses niveaux
  tot_col <- colSums(tab)
  pct <- sweep(tab, 2, pmax(tot_col, 1), "/") * 100

  modalites <- data.frame(Modalite = rownames(tab), stringsAsFactors = FALSE)
  for (niv in colnames(tab)) {
    modalites[[niv]] <- vapply(seq_len(nrow(tab)),
      function(i) fmt_np(tab[i, niv], pct[i, niv]), character(1))
  }
  tot_ligne <- rowSums(tab)
  modalites[["Ensemble"]] <- vapply(seq_len(nrow(tab)),
    function(i) fmt_np(tot_ligne[i], 100 * tot_ligne[i] / sum(tab)), character(1))

  res <- executer_test(x, g, type = "cat", test_force = test_force)

  list(type = "cat", variable = nom_variable, modalites = modalites,
       test = res$nom, p = res$p)
}

#' Bloc de resultats pour une variable quantitative
#'
#' Statistique descriptive par groupe (moyenne +/- ecart-type si un test
#' parametrique est retenu, sinon mediane [Q1-Q3]) et test choisi
#' automatiquement apres verification des conditions.
#'
#' @param x Vecteur numerique.
#' @param groupe Vecteur de groupes.
#' @param nom_variable Nom a afficher.
#' @param test_force \code{NULL} ou nom d'un test (voir \code{\link{executer_test}}).
#' @param digits Nombre de decimales.
#' @return Une liste utilisable par \code{\link{construire_ft}}.
#' @examples
#' bloc_quantitative(mtcars$mpg, mtcars$cyl, "Consommation")
#' @export
bloc_quantitative <- function(x, groupe, nom_variable = "Variable",
                              test_force = NULL, digits = 1) {
  x <- suppressWarnings(as.numeric(x))
  g <- factor(groupe)
  ok <- !is.na(x) & !is.na(g)
  res <- executer_test(x[ok], g[ok], type = "quanti", test_force = test_force)
  parametrique <- res$code %in% c("t.test", "anova", "oneway.test")

  resume <- function(v) {
    if (length(v) == 0) return("-")
    if (parametrique) {
      paste0(fmt_num(mean(v), digits), " \u00b1 ",
             fmt_num(if (length(v) > 1) stats::sd(v) else 0, digits))
    } else {
      q <- stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
      paste0(fmt_num(q[2], digits), " [", fmt_num(q[1], digits), "-",
             fmt_num(q[3], digits), "]")
    }
  }

  valeurs <- vapply(levels(g), function(l) resume(x[ok & g == l]), character(1))
  valeurs <- c(valeurs, Ensemble = resume(x[ok]))

  list(type = "quanti", variable = nom_variable,
       statistique = if (parametrique) "moy. \u00b1 ET" else "m\u00e9d. [Q1-Q3]",
       valeurs = valeurs, test = res$nom, p = res$p,
       conditions = res$conditions)
}
)---")

# ---- 4.5  R/tableaux.R ------------------------------------------------------
ecrire("R/tableaux.R", r"---(
#' Construire un tableau flextable a partir de blocs
#'
#' @param blocs Liste de blocs produits par \code{\link{bloc_categorielle}}
#'   ou \code{\link{bloc_quantitative}}.
#' @param noms_groupes Noms des groupes (niveaux du facteur).
#' @param entetes_groupes Entetes de colonnes (par defaut, \code{noms_groupes}).
#' @param titre_colonne Titre de la 1ere colonne.
#' @param police Police du tableau.
#' @param taille Taille de police.
#' @return Un objet \code{flextable}.
#' @export
construire_ft <- function(blocs, noms_groupes, entetes_groupes = noms_groupes,
                          titre_colonne = "Caract\u00e9ristique",
                          police = "Times New Roman", taille = 9) {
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
  ft <- flextable::font(ft, fontname = police, part = "all")
  ft <- flextable::fontsize(ft, size = taille, part = "all")
  ft <- flextable::bold(ft, part = "header")
  if (length(gras)) ft <- flextable::bold(ft, i = gras, j = 1, part = "body")
  ft <- flextable::align(ft, j = seq_along(cols_val) + 1, align = "center", part = "all")
  ft <- flextable::align(ft, j = c(length(cols_val) + 2, length(cols_val) + 3),
                         align = "center", part = "all")
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::autofit(ft)
  ft
}
)---")

# ---- 4.6  R/figures.R -------------------------------------------------------
ecrire("R/figures.R", r"---(
#' Theme ggplot2 sobre pour rapports
#' @param base_size Taille de base.
#' @return Un theme ggplot2.
#' @export
theme_rapport <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "serif") +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_blank())
}

#' Palette de couleurs nommee pour les groupes
#' @param noms Vecteur de noms de groupes.
#' @param couleurs Vecteur de couleurs hexadecimales (recyclees).
#' @return Un vecteur de couleurs nomme.
#' @export
definir_palette <- function(noms,
    couleurs = c("#2C5F7C", "#D98E04", "#4C7A57", "#B0413E", "#6B5B95", "#8C8C8C")) {
  stats::setNames(rep_len(couleurs, length(noms)), noms)
}

#' Diagramme en barres (pourcentages par groupe)
#'
#' @param donnees data.frame.
#' @param variable Nom de la variable categorielle.
#' @param groupe Nom de la colonne de groupe.
#' @param titre Titre du graphique.
#' @param palette Palette nommee (par modalite) ; defaut automatique.
#' @return Un objet ggplot.
#' @export
graphique_barres_pct <- function(donnees, variable, groupe = "groupe",
                                 titre = NULL, palette = NULL) {
  d <- data.frame(modalite = factor(donnees[[variable]]), g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  tab <- as.data.frame(table(modalite = d$modalite, g = d$g), stringsAsFactors = FALSE)
  tot <- stats::ave(tab$Freq, tab$g, FUN = sum)
  tab$pct <- ifelse(tot > 0, tab$Freq / tot, 0)
  if (is.null(palette)) palette <- definir_palette(levels(d$modalite))

  ggplot2::ggplot(tab, ggplot2::aes(x = g, y = pct, fill = modalite)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.75) +
    ggplot2::geom_text(
      ggplot2::aes(label = scales::percent(pct, accuracy = 1, decimal.mark = ",")),
      position = ggplot2::position_dodge(width = 0.8), vjust = -0.4, size = 3) +
    ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1, decimal.mark = ","),
      expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(title = titre, x = NULL, y = "Pourcentage") +
    theme_rapport()
}

#' Boite a moustaches par groupe (avec resultat du test)
#'
#' @param donnees data.frame.
#' @param variable Nom de la variable quantitative.
#' @param groupe Nom de la colonne de groupe.
#' @param titre Titre.
#' @param ylab Etiquette de l'axe Y.
#' @param palette Palette nommee (par groupe) ; defaut automatique.
#' @param afficher_test Afficher le test et la p-value en sous-titre.
#' @return Un objet ggplot.
#' @export
graphique_boxplot <- function(donnees, variable, groupe = "groupe",
                              titre = NULL, ylab = variable,
                              palette = NULL, afficher_test = TRUE) {
  d <- data.frame(v = suppressWarnings(as.numeric(donnees[[variable]])),
                  g = factor(donnees[[groupe]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (is.null(palette)) palette <- definir_palette(levels(d$g))

  sous_titre <- NULL
  if (afficher_test) {
    r <- tryCatch(executer_test(d$v, d$g, "quanti"), error = function(e) NULL)
    if (!is.null(r)) sous_titre <- paste0(r$nom, " : p ", fmt_p(r$p))
  }

  ggplot2::ggplot(d, ggplot2::aes(x = g, y = v, fill = g)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.85) +
    ggplot2::geom_jitter(width = 0.12, alpha = 0.35, size = 1) +
    ggplot2::scale_fill_manual(values = palette, guide = "none") +
    ggplot2::labs(title = titre, subtitle = sous_titre, x = NULL, y = ylab) +
    theme_rapport()
}

#' Enregistrer un graphique en PNG
#' @param p Objet ggplot.
#' @param fichier Chemin du fichier .png.
#' @param largeur,hauteur Dimensions en pouces.
#' @param dpi Resolution.
#' @return Le chemin du fichier (invisible).
#' @export
enregistrer_graphique <- function(p, fichier, largeur = 6.5, hauteur = 4.5, dpi = 300) {
  ggplot2::ggsave(fichier, p, width = largeur, height = hauteur, dpi = dpi, bg = "white")
  invisible(fichier)
}
)---")

# ---- 4.7  R/donnees_exemple.R ----------------------------------------------
ecrire("R/donnees_exemple.R", r"---(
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
)---")

# ---- 4.8  R/rapport.R -------------------------------------------------------
ecrire("R/rapport.R", r"---(
# Ajoute un paragraphe formate
ajouter_texte <- function(doc, texte, gras = FALSE, italique = FALSE,
                          taille = 11, align = "left") {
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(texte, prop = officer::fp_text(
      bold = gras, italic = italique,
      font.family = "Times New Roman", font.size = taille)),
    fp_p = officer::fp_par(text.align = align)))
}

#' Generer un rapport Word complet pour une etude
#'
#' Importe les donnees, choisit et verifie automatiquement les tests,
#' produit tableaux et figures, puis assemble un document Word.
#'
#' @param chemin_donnees Chemin d'un fichier .xlsx, .xls ou .csv
#'   (\code{NULL} si \code{donnees} est fourni).
#' @param donnees data.frame deja charge (alternative a \code{chemin_donnees}).
#' @param nom_feuille Feuille Excel a lire (nom ou numero).
#' @param variable_groupe Nom de la colonne definissant les groupes.
#' @param variables_cat Noms des variables categorielles.
#' @param variables_quanti Noms des variables quantitatives.
#' @param fichier_sortie Nom du fichier .docx.
#' @param dossier_sortie Dossier de sortie.
#' @param titre_rapport Titre du rapport.
#' @param garder_figures Conserver les PNG dans \code{dossier_sortie/figures}.
#' @return Le chemin du rapport (invisible).
#' @examples
#' \dontrun{
#' generer_rapport(donnees = donnees_exemple(),
#'                 variable_groupe = "region",
#'                 variables_cat = c("sexe", "niveau", "satisfaction"),
#'                 variables_quanti = c("age", "revenu", "score"))
#' }
#' @export
generer_rapport <- function(chemin_donnees = NULL, donnees = NULL,
                            nom_feuille = 1,
                            variable_groupe,
                            variables_cat = character(0),
                            variables_quanti = character(0),
                            fichier_sortie = "Rapport_Analyses.docx",
                            dossier_sortie = ".",
                            titre_rapport = "Rapport d'analyses statistiques",
                            garder_figures = FALSE) {
  # --- 1. Import ---
  if (is.null(donnees)) {
    if (is.null(chemin_donnees)) stop("Fournir 'chemin_donnees' ou 'donnees'.")
    ext <- tolower(tools::file_ext(chemin_donnees))
    donnees <- if (ext == "csv") {
      d <- utils::read.csv(chemin_donnees, stringsAsFactors = FALSE, check.names = FALSE)
      if (ncol(d) == 1) d <- utils::read.csv2(chemin_donnees, stringsAsFactors = FALSE,
                                              check.names = FALSE)
      d
    } else if (ext %in% c("xlsx", "xls")) {
      as.data.frame(readxl::read_excel(chemin_donnees, sheet = nom_feuille))
    } else stop("Format non pris en charge : ", ext)
  }
  donnees <- as.data.frame(donnees)
  names(donnees) <- trimws(names(donnees))

  if (!variable_groupe %in% names(donnees))
    stop("Variable de groupe introuvable : ", variable_groupe)
  manq <- setdiff(c(variables_cat, variables_quanti), names(donnees))
  if (length(manq)) warning("Variables ignorees (introuvables) : ", paste(manq, collapse = ", "))
  variables_cat    <- intersect(variables_cat, names(donnees))
  variables_quanti <- intersect(variables_quanti, names(donnees))

  donnees <- donnees[!is.na(donnees[[variable_groupe]]), , drop = FALSE]
  donnees$groupe <- factor(donnees[[variable_groupe]])
  noms_g   <- levels(donnees$groupe)
  entetes_g <- sprintf("%s (n = %d)", noms_g, as.integer(table(donnees$groupe)[noms_g]))

  dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)
  dossier_fig <- if (garder_figures) file.path(dossier_sortie, "figures") else
    file.path(tempdir(), "statreport_figures")
  dir.create(dossier_fig, recursive = TRUE, showWarnings = FALSE)

  # --- 2. Blocs, tableaux ---
  blocs_quanti <- lapply(variables_quanti, function(v)
    bloc_quantitative(donnees[[v]], donnees$groupe, v))
  blocs_cat <- lapply(variables_cat, function(v)
    bloc_categorielle(donnees[[v]], donnees$groupe, v))

  # --- 3. Document Word ---
  doc <- officer::read_docx()
  doc <- ajouter_texte(doc, titre_rapport, gras = TRUE, taille = 14, align = "center")
  doc <- ajouter_texte(doc, sprintf("Comparaison selon la variable : %s (%d groupes, N = %d)",
                                    variable_groupe, length(noms_g), nrow(donnees)),
                       italique = TRUE, align = "center")
  doc <- ajouter_texte(doc, "")
  doc <- ajouter_texte(doc, "M\u00e9thodes statistiques", gras = TRUE, taille = 12)
  doc <- ajouter_texte(doc, paste(
    "Pour chaque variable quantitative, la normalit\u00e9 (Shapiro-Wilk) et l'homog\u00e9n\u00e9it\u00e9",
    "des variances (Levene) sont v\u00e9rifi\u00e9es dans chaque groupe, puis le test adapt\u00e9 est",
    "appliqu\u00e9 : t de Welch / Wilcoxon-Mann-Whitney (2 groupes) ; ANOVA, ANOVA de Welch ou",
    "Kruskal-Wallis (3 groupes ou plus). Les variables cat\u00e9gorielles sont compar\u00e9es par",
    "le khi-deux, ou le test exact de Fisher lorsque des effectifs th\u00e9oriques sont inf\u00e9rieurs",
    "\u00e0 5. Seuil de signification : 5 %."))
  doc <- ajouter_texte(doc, "")

  n_tab <- 0; n_fig <- 0
  note <- "* p < 0,05 ; ** p < 0,01 ; *** p < 0,001 ; ns : non significatif."

  if (length(blocs_quanti)) {
    n_tab <- n_tab + 1
    doc <- ajouter_texte(doc, "Variables quantitatives", gras = TRUE, taille = 12)
    doc <- ajouter_texte(doc, paste0("Tableau ", n_tab, " : variables quantitatives selon ",
                                     variable_groupe, "."), italique = TRUE)
    doc <- flextable::body_add_flextable(doc, construire_ft(blocs_quanti, noms_g, entetes_g))
    doc <- ajouter_texte(doc, note, italique = TRUE, taille = 9)
    for (v in variables_quanti) {
      n_fig <- n_fig + 1
      f <- file.path(dossier_fig, paste0("boxplot_", n_fig, ".png"))
      p <- graphique_boxplot(donnees, v, "groupe",
                             titre = paste(v, "selon", variable_groupe), ylab = v)
      enregistrer_graphique(p, f, 6.5, 4.4)
      doc <- officer::body_add_img(doc, f, width = 6, height = 4.06)
      doc <- ajouter_texte(doc, paste0("Figure ", n_fig, " : ", v, " selon ", variable_groupe, "."),
                           italique = TRUE, align = "center")
    }
  }

  if (length(blocs_cat)) {
    n_tab <- n_tab + 1
    doc <- ajouter_texte(doc, "Variables cat\u00e9gorielles", gras = TRUE, taille = 12)
    doc <- ajouter_texte(doc, paste0("Tableau ", n_tab, " : variables cat\u00e9gorielles selon ",
                                     variable_groupe, " (n et % en colonne)."), italique = TRUE)
    doc <- flextable::body_add_flextable(doc, construire_ft(blocs_cat, noms_g, entetes_g))
    doc <- ajouter_texte(doc, note, italique = TRUE, taille = 9)
    for (v in variables_cat) {
      n_fig <- n_fig + 1
      f <- file.path(dossier_fig, paste0("barres_", n_fig, ".png"))
      p <- graphique_barres_pct(donnees, v, "groupe",
                                titre = paste(v, "selon", variable_groupe))
      enregistrer_graphique(p, f, 7, 4.2)
      doc <- officer::body_add_img(doc, f, width = 6, height = 3.6)
      doc <- ajouter_texte(doc, paste0("Figure ", n_fig, " : ", v, " selon ", variable_groupe, "."),
                           italique = TRUE, align = "center")
    }
  }

  chemin <- file.path(dossier_sortie, fichier_sortie)
  print(doc, target = chemin)
  message("Rapport genere : ", normalizePath(chemin))
  invisible(chemin)
}
)---")

# ---- 4.9  Tests automatiques (testthat) -------------------------------------
usethis::use_testthat()
ecrire("tests/testthat/test-choix_test.R", r"---(
test_that("verifier_conditions recommande un test valide", {
  r <- verifier_conditions(mtcars$mpg, mtcars$cyl)
  expect_true(r$test_recommande %in%
                c("t.test", "wilcox.test", "anova", "oneway.test", "kruskal.test"))
  expect_equal(r$n_groupes, 3)
})

test_that("executer_test renvoie une p-value", {
  r <- executer_test(mtcars$mpg, mtcars$cyl)
  expect_true(is.numeric(r$p))
  expect_true(r$p >= 0 && r$p <= 1)
  rc <- executer_test(mtcars$gear, mtcars$cyl, type = "cat")
  expect_true(rc$code %in% c("chisq", "fisher"))
})

test_that("les blocs se transforment en tableau", {
  d <- donnees_exemple()
  g <- factor(d$region)
  blocs <- list(bloc_quantitative(d$score, g, "Score"),
                bloc_categorielle(d$sexe, g, "Sexe"))
  ft <- construire_ft(blocs, levels(g))
  expect_s3_class(ft, "flextable")
})
)---")
ecrire("tests/testthat/test-rapport.R", r"---(
test_that("generer_rapport produit un fichier docx", {
  skip_on_cran()
  dossier <- tempfile("rapport"); dir.create(dossier)
  f <- generer_rapport(donnees = donnees_exemple(), variable_groupe = "region",
                       variables_cat = c("sexe", "niveau"),
                       variables_quanti = c("age", "score"),
                       dossier_sortie = dossier, fichier_sortie = "test.docx")
  expect_true(file.exists(f))
})
)---")

# ---- 4.10  README -----------------------------------------------------------
ecrire("README.md", sprintf(r"---(
# statreport

Analyses statistiques automatisees et rapports Word pour n'importe quelle etude.

- Choix **et verification** automatiques des tests (normalite, homogeneite des variances)
- Tableaux (flextable) et figures (ggplot2)
- Rapport Word complet en une seule fonction

## Installation

```r
# install.packages("remotes")
remotes::install_github("%s/statreport")
```

## Exemple

```r
library(statreport)

generer_rapport(
  donnees          = donnees_exemple(),
  variable_groupe  = "region",
  variables_cat    = c("sexe", "niveau", "satisfaction"),
  variables_quanti = c("age", "revenu", "score"),
  fichier_sortie   = "Rapport_Exemple.docx",
  titre_rapport    = "Etude exemple"
)

# Avec un fichier Excel :
# generer_rapport(chemin_donnees = "enquete.xlsx", nom_feuille = "Donnees",
#                 variable_groupe = "commune", variables_cat = c("sexe"),
#                 variables_quanti = c("revenu"))

# Analyses ponctuelles
verifier_conditions(mtcars$mpg, mtcars$cyl)
executer_test(mtcars$mpg, mtcars$cyl)
```
)---", pseudo_gh))


# -----------------------------------------------------------------------------
# 5. GENERER LA DOCUMENTATION, VERIFIER ET TESTER
# -----------------------------------------------------------------------------
devtools::document()      # cree NAMESPACE et les fichiers man/
devtools::load_all()      # charge le package pour l'essayer
devtools::test()          # lance les tests

# Essai rapide : doit creer "Rapport_Exemple.docx" dans le dossier du package
generer_rapport(
  donnees          = donnees_exemple(),
  variable_groupe  = "region",
  variables_cat    = c("sexe", "niveau", "satisfaction"),
  variables_quanti = c("age", "revenu", "score"),
  fichier_sortie   = "Rapport_Exemple.docx",
  dossier_sortie   = tempdir()
)
browseURL(file.path(tempdir(), "Rapport_Exemple.docx"))   # ouvre le Word

# Verification complete (peut afficher des NOTES, ce n'est pas bloquant)
devtools::check()


# -----------------------------------------------------------------------------
# 6. PREPARER LE DEPOT GIT
# -----------------------------------------------------------------------------
usethis::use_git()        # initialise Git et propose un 1er commit : repondre "Yes"


# -----------------------------------------------------------------------------
# 7. CONNECTER R A GITHUB (une seule fois)
#    a) un navigateur s'ouvre : connectez-vous a GitHub, validez, puis
#       COPIEZ le jeton (token) affiche ;
#    b) collez-le quand R le demande.
# -----------------------------------------------------------------------------
usethis::create_github_token()
gitcreds::gitcreds_set()          # coller le token ici
usethis::gh_token_help()          # (diagnostic) doit indiquer que le token est OK


# -----------------------------------------------------------------------------
# 8. CREER LE DEPOT GITHUB PUBLIC ET Y ENVOYER LE PACKAGE
# -----------------------------------------------------------------------------
usethis::use_github(private = FALSE)
# -> cree https://github.com/<pseudo>/statreport et envoie le code.
# Si une erreur de branche apparait : usethis::git_default_branch_configure()


# -----------------------------------------------------------------------------
# 9. (OPTIONNEL) VERIFICATION AUTOMATIQUE + SITE WEB GRATUIT
# -----------------------------------------------------------------------------
usethis::use_github_action("check-standard")   # teste le package a chaque envoi
usethis::use_pkgdown()
usethis::use_pkgdown_github_pages()            # site : https://<pseudo>.github.io/statreport/


# -----------------------------------------------------------------------------
# 10. APRES CHAQUE MODIFICATION DU CODE
#     (depuis RStudio : onglet "Git" -> Commit -> Push, ou en R :)
# -----------------------------------------------------------------------------
# devtools::document()
# devtools::check()
# Puis dans l'onglet Git : cocher les fichiers > "Commit" > "Push"


# -----------------------------------------------------------------------------
# 11. INSTALLATION PAR N'IMPORTE QUEL UTILISATEUR (a donner a vos collegues)
# -----------------------------------------------------------------------------
# install.packages("remotes")
# remotes::install_github("votre-pseudo-github/statreport")
# library(statreport)


install.packages("remotes")   # une seule fois
remotes::install_github("GADA-Training/statreport")
library(statreport)



generer_rapport(
  donnees          = donnees_exemple(),
  variable_groupe  = "region",
  variables_cat    = c("sexe", "niveau", "satisfaction"),
  variables_quanti = c("age", "revenu", "score"),
  fichier_sortie   = "Rapport_Exemple.docx",
  dossier_sortie   = "C:/Users/BAGALWA/Documents"
)
