
test_that("audit_donnees donne un score entre 0 et 100", {
  a <- audit_donnees(donnees_exemple(), "region")
  expect_true(a$score_qualite >= 0 && a$score_qualite <= 100)
  expect_true(is.data.frame(a$synthese))
})

test_that("taille_effet renvoie une ligne pour deux groupes", {
  r <- taille_effet(mtcars$mpg, mtcars$am, "quanti", test = "t.test")
  expect_equal(nrow(r), 1)
  expect_true(is.finite(r$valeur))
})

test_that("taille_effet categorielle donne un V entre 0 et 1", {
  r <- taille_effet(mtcars$gear, mtcars$cyl, "cat")
  expect_true(r$valeur >= 0 && r$valeur <= 1)
})

test_that("posthoc_quanti produit une lettre par groupe", {
  ph <- posthoc_quanti(mtcars$mpg, mtcars$cyl, test = "kruskal.test")
  expect_equal(length(ph$lettres), 3)
  expect_true(all(nchar(ph$lettres) > 0))
})

test_that("le plan YAML est lu et converti en tableau", {
  f <- system.file("extdata", "objectifs_exemple.yaml", package = "statreport")
  plan <- lire_plan(f)
  tab <- plan_analyses(plan, donnees_exemple())
  expect_true(nrow(tab) >= 3)
})

test_that("creer_journal ecrit un fichier JSON", {
  dossier <- tempfile("jr"); dir.create(dossier)
  creer_journal(donnees_exemple(), graine = 1, dossier_sortie = dossier)
  expect_true(file.exists(file.path(dossier, "journal_reproductibilite.json")))
})

test_that("le rapport professionnel est genere", {
  skip_on_cran()
  dossier <- tempfile("rp"); dir.create(dossier)
  f <- generer_rapport_pro(donnees = donnees_exemple(), variable_groupe = "region",
                           variables_cat = c("sexe", "niveau"),
                           variables_quanti = c("age", "score"),
                           dossier = dossier, fichier = "test.docx")
  expect_true(file.exists(f))
})

