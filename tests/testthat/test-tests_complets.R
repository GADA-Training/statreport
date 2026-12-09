test_that("decider_test applique correctement le seuil alpha", {
  r1 <- decider_test(0.01, alpha = 0.05)
  expect_true(r1$rejet_h0)

  r2 <- decider_test(0.20, alpha = 0.05)
  expect_false(r2$rejet_h0)
})

test_that("analyser_fonction_test calcule phi_obs et la courbe de puissance", {
  sim_fn <- function(theta, n_sim) rnorm(n_sim, mean = theta, sd = 1)
  res <- analyser_fonction_test(
    stat_obs = c(-1, 2.5),
    theta_grid = c(0, 2),
    sim_fun = sim_fn,
    seuil = 1.96,
    direction = "greater",
    n_sim = 200L
  )
  expect_equal(res$phi_obs, c(0, 1))
  expect_equal(nrow(res$courbe_puissance), 2L)
  expect_true(all(res$courbe_puissance$puissance_1_moins_beta >= 0 &
                  res$courbe_puissance$puissance_1_moins_beta <= 1))
})

test_that("cohens_d_effet et tests 1/2 echantillons et variances fonctionnent", {
  set.seed(10)
  x <- rnorm(20, mean = 10, sd = 2)
  y <- rnorm(20, mean = 12, sd = 2)

  expect_true(is.numeric(cohens_d_effet(x, mu0 = 10)))
  expect_true(is.numeric(cohens_d_effet(x, y)))
  expect_true(is.numeric(cohens_d_effet(x, y, paired = TRUE)))

  t1 <- tester_un_echantillon_t(x, mu0 = 10)
  expect_true(t1$p_value >= 0 && t1$p_value <= 1)

  v1 <- tester_variance_chi2(x, sigma0_sq = 4)
  expect_true(v1$statistique_chi2 >= 0)

  fv <- tester_egalite_variances(x, y)
  expect_true(fv$ratio_F > 0)

  d2 <- tester_deux_echantillons_complet(x, y)
  expect_true(d2$p_value >= 0 && d2$p_value <= 1)

  s1 <- tester_signes(x, m0 = 10)
  expect_equal(s1$n_positifs + s1$n_negatifs, s1$n_utiles_hors_ex_aequo)
})

test_that("ANOVA 1/2 facteurs, Friedman, KS et correlations fonctionnent", {
  set.seed(20)
  val <- c(rnorm(10, 5, 1), rnorm(10, 8, 1), rnorm(10, 11, 1))
  grp <- factor(rep(c("A", "B", "C"), each = 10))
  bloc <- factor(rep(paste0("S", 1:10), times = 3))
  f2 <- factor(rep(c("X", "Y"), length.out = 30))

  a1 <- tester_un_facteur_complet(val, grp)
  expect_true(a1$p_value >= 0 && a1$p_value <= 1)

  a2 <- tester_anova_deux_facteurs(val, grp, f2, avec_interaction = FALSE)
  expect_length(a2$effets, 2L)

  fr <- tester_friedman(val, grp, bloc)
  expect_true(fr$w_kendall >= 0 && fr$w_kendall <= 1)

  ks <- tester_kolmogorov_smirnov(val[1:10], val[11:20])
  expect_true(ks$statistique_D >= 0 && ks$statistique_D <= 1)

  cr <- tester_correlation_complete(val[1:10], val[11:20])
  expect_true(abs(cr$estimation) <= 1)
})

test_that("tests categoriels, proportions et dimensionner_etude fonctionnent", {
  a <- factor(c("Oui", "Non", "Oui", "Non", "Oui", "Non", "Oui", "Non"))
  b <- factor(c("A", "A", "B", "B", "A", "B", "A", "B"))
  cat_res <- tester_categoriel_complet(a, b)
  expect_true(cat_res$p_value >= 0 && cat_res$p_value <= 1)

  p_res <- tester_proportions(x = c(12, 8), n = c(20, 20))
  expect_true(p_res$p_value >= 0 && p_res$p_value <= 1)

  dim_res <- dimensionner_etude(type_test = "t", puissance = 0.80, effet = 0.6, alpha = 0.05)
  expect_true(dim_res$n > 1)
})
