test_that("classer_objectif reconnait les types d'objectifs", {
  expect_equal(classer_objectif("comparer le revenu selon le site")$type, "comparer")
  expect_equal(classer_objectif("estimer la proportion de menages sans eau")$type, "proportion")
  expect_equal(classer_objectif("lien entre revenu et sante")$type, "association")
  expect_equal(classer_objectif("predire la diarrhee a partir de l'eau")$type, "modeliser")
  expect_equal(classer_objectif("mesure avant et apres la formation")$type, "appaire")
  expect_true(is.na(classer_objectif("bonjour")$type))
})

test_that("typer_variables distingue quantitatives, binaires et categorielles", {
  d <- data.frame(x = c(1.2, 3.4, 2.2), b = c(0, 1, 1), c = c("a", "b", "a"))
  expect_equal(typer_variables(d)$type, c("quantitative", "binaire", "categorielle"))
})

test_that("importer_kobo retire refus, doublons et colonnes techniques", {
  f <- tempfile(fileext = ".csv")
  writeLines(c(
    "_uuid,start,_id,3. Le repondant donne son consentement verbal,5. Sexe du repondant,15. Que fait le menage ?/Rien",
    "a,2026-01-01,1,Oui,Feminin,1",
    "a,2026-01-01,1,Oui,Feminin,1",
    "b,2026-01-02,2,Non,,0",
    "c,2026-01-03,3,Oui,Masculin,0"
  ), f)
  d <- suppressMessages(importer_kobo(f))
  rap <- attr(d, "rapport")
  expect_equal(rap$doublons_supprimes, 1)
  expect_equal(rap$sans_consentement_oui, 1)
  expect_equal(nrow(d), 2)
  expect_false(any(grepl("^_", names(d))))
  expect_true("que_fait_le_menage__rien" %in% names(d))
  expect_true(is.integer(d[["que_fait_le_menage__rien"]]))
})

test_that("assistant_etude traite un objectif categoriel sans interaction", {
  d <- data.frame(malade = c(rep("oui", 20), rep("non", 40)),
                  site = rep(c("A", "B"), 30))
  out <- capture.output(res <- assistant_etude(
    donnees = d,
    objectifs = list(list(texte = "comparer la maladie selon le site",
                          variable = "malade", groupe = "site")),
    interactif = FALSE))
  expect_true(is.numeric(res$resultats[[1]]$p_value))
  expect_true(res$resultats[[1]]$p_value >= 0 && res$resultats[[1]]$p_value <= 1)
})
