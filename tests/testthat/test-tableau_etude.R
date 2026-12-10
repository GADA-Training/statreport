test_that("classer_v_cramer applique les reperes de Cohen corriges", {
  expect_equal(classer_v_cramer(0.05, 1), "n\u00e9gligeable")
  expect_equal(classer_v_cramer(0.31, 1), "mod\u00e9r\u00e9e")
  expect_equal(classer_v_cramer(0.6, 1), "forte")
  expect_true(is.na(classer_v_cramer(NA, 1)))
})

test_that("fr_num et fr_p utilisent la virgule decimale", {
  expect_equal(fr_num(14.11887), "14,12")
  expect_equal(fr_p(0.00086), "p < 0,001")
  expect_equal(fr_p(0.0123), "p = 0,0123")
})

test_that("interpreter_categoriel formule la conclusion et l'alerte d'effectif", {
  res <- list(
    tableau = matrix(c(31, 12, 34, 28, 12, 27), nrow = 2,
                     dimnames = list(c("Non", "Oui"), c("A", "B", "C"))),
    p_value = 0.00086, statistique_chi2 = 14.12, ddl = 2,
    v_cramer = 0.31, effectifs_attendus_min = 18.1,
    methode = "Khi-deux d'independance")
  txt <- interpreter_categoriel(res, "la diarrhee", "le site")
  expect_match(txt, "association statistiquement significative")
  expect_match(txt, "khi-deux = 14,12")
  expect_false(grepl("Attention", txt))
  res$effectifs_attendus_min <- 0.46
  expect_match(interpreter_categoriel(res, "la diarrhee", "le site"), "Attention")
})

test_that("tableau_de_bord_etude ecrit le .qmd et les donnees sans rendu", {
  dos <- tempfile("tableau_de_bord")
  res <- list(
    donnees = data.frame(x = 1),
    objectifs = list(list(texte = "comparer la diarrhee selon le site",
                          variable = "x", groupe = "g")),
    resultats = list(list(
      tableau = matrix(c(31, 12, 34, 28, 12, 27), nrow = 2,
                       dimnames = list(c("Non", "Oui"), c("A", "B", "C"))),
      p_value = 0.00086, statistique_chi2 = 14.12, ddl = 2,
      v_cramer = 0.31, effectifs_attendus_min = 18.1,
      methode = "Khi-deux d'independance")))
  qmd <- tableau_de_bord_etude(res, dossier = dos, rendre = FALSE)
  expect_true(file.exists(qmd))
  expect_true(file.exists(file.path(dos, "donnees.rds")))
  expect_true(file.exists(file.path(dos, "style.css")))
})
