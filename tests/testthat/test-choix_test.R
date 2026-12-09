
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

