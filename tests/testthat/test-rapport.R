
test_that("generer_rapport produit un fichier docx", {
  skip_on_cran()
  dossier <- tempfile("rapport"); dir.create(dossier)
  f <- generer_rapport(donnees = donnees_exemple(), variable_groupe = "region",
                       variables_cat = c("sexe", "niveau"),
                       variables_quanti = c("age", "score"),
                       dossier_sortie = dossier, fichier_sortie = "test.docx")
  expect_true(file.exists(f))
})

