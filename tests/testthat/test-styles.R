test_that("catalogues et resolution des styles", {
  expect_true(all(c("booktabs", "grille_grise") %in% styles_tableaux()$nom))
  expect_true("okabe_ito" %in% styles_figures()$nom)
  expect_error(obtenir_style("tableaux", "inexistant"), "Style inconnu")
  withr::with_options(list(statreport.style_figures = "okabe_ito"), {
    expect_equal(obtenir_style("figures")$nom, "okabe_ito")
  })
})

test_that("chaque style de tableau produit un flextable", {
  tab <- data.frame(Variable = "x", A = "1", p = "0,10", check.names = FALSE)
  for (nom in styles_tableaux()$nom) {
    expect_s3_class(appliquer_style_ft(flextable::flextable(tab), style = nom), "flextable")
  }
})

test_that("definir_style change le style de session", {
  withr::local_options(statreport.style_tableaux = NULL)
  definir_style(tableaux = "grille_grise")
  expect_equal(obtenir_style("tableaux")$nom, "grille_grise")
})

test_that("apercu_styles cree le fichier Word", {
  f <- apercu_styles(dossier = tempfile())
  expect_true(file.exists(f))
})
