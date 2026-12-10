# ==============================================================================
# Fichier : R/tests_complets_fromont_article.R
# Package : statreport (R / RStudio)
# Objet   : Ensemble complet des tests, tailles d'effet, puissance, taille
#           d'echantillon et concepts theoriques (Fromont & article methodo)
# ==============================================================================

#' Decision statistique a partir de la p-valeur et du seuil alpha
#'
#' @param p_value Valeur p comprise entre 0 et 1.
#' @param alpha Seuil de significativite (risque de premiere espece, defaut 0.05).
#' @return Liste contenant p_value, alpha, rejet_h0 et conclusion.
#' @export
decider_test <- function(p_value, alpha = 0.05) {
  stopifnot(is.numeric(p_value), length(p_value) == 1L, !is.na(p_value),
            p_value >= 0, p_value <= 1, alpha > 0, alpha < 1)
  rejet_h0 <- p_value <= alpha
  list(
    p_value = p_value,
    alpha = alpha,
    rejet_h0 = rejet_h0,
    conclusion = if (rejet_h0) {
      sprintf("Rejet de H0 au seuil alpha = %.3f (p = %.4g <= %.3f) : effet statistiquement significatif.",
              alpha, p_value, alpha)
    } else {
      sprintf("Non-rejet de H0 au seuil alpha = %.3f (p = %.4g > %.3f) : preuve insuffisante pour rejeter H0.",
              alpha, p_value, alpha)
    }
  )
}

#' Fonction de test phi(x) et courbe de puissance (cadre theorique Fromont)
#'
#' Evalue une fonction de test phi(x) dans entre 0 et 1 (non randomisee : 0 ou 1 ;
#' randomisee : valeur dans entre 0 et 1) et calcule le risque alpha et la puissance
#' 1 - beta(theta) sur une grille de parametres theta.
#'
#' @details Le cadre de Neyman-Pearson (region critique, risque alpha, puissance
#'   1 - beta(theta)) est implemente par cette fonction. Il n'existe pas de fonction
#'   dediee au lemme de Neyman-Pearson ni aux tests uniformement les plus puissants (UMP).
#'
#' @param stat_obs Vecteur numerique de statistiques observees (ou tirages sous theta).
#' @param theta_grid Vecteur de valeurs de parametre theta pour tracer la puissance.
#' @param sim_fun Fonction(theta, n_sim) retournant un vecteur de statistiques sous theta.
#' @param seuil Valeur critique (ou vecteur de deux seuils pour bilateral).
#' @param direction "greater", "less" ou "two.sided".
#' @param phi_randomisee Probabilite de rejet sur la frontiere si test randomise (0 par defaut).
#' @param n_sim Nombre de simulations Monte Carlo par valeur de theta.
#' @return Liste avec regle de decision, puissance empirique par theta et risque beta.
#' @export
analyser_fonction_test <- function(stat_obs = NULL,
                                   theta_grid = seq(-3, 3, by = 0.25),
                                   sim_fun = NULL,
                                   seuil = 1.96,
                                   direction = "two.sided",
                                   phi_randomisee = 0,
                                   n_sim = 2000L) {
  stopifnot(direction %in% c("greater", "less", "two.sided"))
  
  eval_phi <- function(s) {
    if (direction == "greater") {
      ifelse(s > seuil, 1, ifelse(abs(s - seuil) < .Machine$double.eps^0.5, phi_randomisee, 0))
    } else if (direction == "less") {
      ifelse(s < seuil, 1, ifelse(abs(s - seuil) < .Machine$double.eps^0.5, phi_randomisee, 0))
    } else {
      c_abs <- max(abs(seuil))
      ifelse(abs(s) > c_abs, 1, ifelse(abs(abs(s) - c_abs) < .Machine$double.eps^0.5, phi_randomisee, 0))
    }
  }
  
  phi_obs <- if (!is.null(stat_obs)) eval_phi(stat_obs) else NULL
  
  courbe_puissance <- NULL
  if (!is.null(sim_fun)) {
    courbe_puissance <- do.call(rbind, lapply(theta_grid, function(th) {
      tirages <- sim_fun(th, n_sim)
      puiss <- mean(eval_phi(tirages))
      data.frame(
        theta = th,
        puissance_1_moins_beta = puiss,
        risque_beta = 1 - puiss
      )
    }))
  }
  
  list(
    direction = direction,
    seuil = seuil,
    phi_randomisee = phi_randomisee,
    phi_obs = phi_obs,
    courbe_puissance = courbe_puissance
  )
}

#' Taille d'effet d de Cohen (1 echantillon, 2 groupes independants ou apparies)
#'
#' @param x Vecteur numerique.
#' @param y Vecteur numerique optionnel (pour 2 echantillons).
#' @param mu0 Moyenne de reference si y est NULL.
#' @param paired Logique, TRUE si echantillons apparies.
#' @return Valeur numerique de d de Cohen.
#' @export
cohens_d_effet <- function(x, y = NULL, mu0 = 0, paired = FALSE) {
  x <- stats::na.omit(as.numeric(x))
  if (is.null(y)) {
    return((mean(x) - mu0) / stats::sd(x))
  }
  y <- stats::na.omit(as.numeric(y))
  if (paired) {
    d_vec <- x - y
    return(mean(d_vec) / stats::sd(d_vec))
  }
  n1 <- length(x)
  n2 <- length(y)
  s_pooled <- sqrt(((n1 - 1) * stats::var(x) + (n2 - 1) * stats::var(y)) / (n1 + n2 - 2))
  (mean(x) - mean(y)) / s_pooled
}

#' Test t de Student sur 1 echantillon + taille d d'effet
#'
#' @param x Vecteur numerique.
#' @param mu0 Moyenne theorique sous H0.
#' @param alpha Seuil de significativite.
#' @param alternative "two.sided", "less" ou "greater".
#' @return Liste complete des resultats.
#' @export
tester_un_echantillon_t <- function(x, mu0 = 0, alpha = 0.05, alternative = "two.sided") {
  x <- stats::na.omit(as.numeric(x))
  norm_p <- if (length(x) >= 3 && length(x) <= 5000) stats::shapiro.test(x)$p.value else NA_real_
  tt <- stats::t.test(x, mu = mu0, alternative = alternative, conf.level = 1 - alpha)
  list(
    methode = "Test t de Student (1 echantillon)",
    n = length(x),
    moyenne = mean(x),
    ecart_type = stats::sd(x),
    mu0 = mu0,
    normalite_shapiro_p = norm_p,
    statistique_t = unname(tt$statistic),
    ddl = unname(tt$parameter),
    p_value = tt$p.value,
    intervalle_confiance = as.numeric(tt$conf.int),
    cohens_d = cohens_d_effet(x, mu0 = mu0),
    decision = decider_test(tt$p.value, alpha)
  )
}

#' Test du Khi-deux sur la variance d'une loi normale (1 echantillon)
#'
#' Teste H0 : sigma^2 = sigma0^2 contre H1 bilaterale ou unilaterale.
#'
#' @param x Vecteur numerique.
#' @param sigma0_sq Variance theorique sous H0 (> 0).
#' @param alpha Seuil de significativite.
#' @param alternative "two.sided", "less" ou "greater".
#' @return Liste avec statistique du Khi-deux, ddl, p-valeur et variance estimee.
#' @export
tester_variance_chi2 <- function(x, sigma0_sq, alpha = 0.05, alternative = "two.sided") {
  stopifnot(sigma0_sq > 0)
  x <- stats::na.omit(as.numeric(x))
  n <- length(x)
  ddl <- n - 1L
  var_obs <- stats::var(x)
  chi2_stat <- ddl * var_obs / sigma0_sq
  
  p_val <- switch(
    alternative,
    "two.sided" = 2 * min(stats::pchisq(chi2_stat, df = ddl, lower.tail = TRUE),
                          stats::pchisq(chi2_stat, df = ddl, lower.tail = FALSE)),
    "less"      = stats::pchisq(chi2_stat, df = ddl, lower.tail = TRUE),
    "greater"   = stats::pchisq(chi2_stat, df = ddl, lower.tail = FALSE)
  )
  p_val <- min(1, max(0, p_val))
  
  list(
    methode = "Test du Khi-deux de variance (modele gaussien)",
    n = n,
    ddl = ddl,
    variance_observee = var_obs,
    variance_theorique = sigma0_sq,
    statistique_chi2 = chi2_stat,
    p_value = p_val,
    decision = decider_test(p_val, alpha)
  )
}

#' Test de Fisher d'egalite de deux variances + test de Levene / Bartlett
#'
#' @param x Vecteur numerique groupe 1.
#' @param y Vecteur numerique groupe 2.
#' @param alpha Seuil de significativite.
#' @return Liste avec ratio de variances F et p-valeur.
#' @export
tester_egalite_variances <- function(x, y, alpha = 0.05) {
  x <- stats::na.omit(as.numeric(x))
  y <- stats::na.omit(as.numeric(y))
  ft <- stats::var.test(x, y, conf.level = 1 - alpha)
  list(
    methode = "Test F de Fisher d'egalite des variances",
    var_x = stats::var(x),
    var_y = stats::var(y),
    ratio_F = unname(ft$statistic),
    ddl = unname(ft$parameter),
    p_value = ft$p.value,
    intervalle_confiance = as.numeric(ft$conf.int),
    decision = decider_test(ft$p.value, alpha)
  )
}

#' Comparaison de 2 echantillons : Student, Welch, Wilcoxon apparie, Mann-Whitney
#'
#' Gere les cas parametriques et non parametriques, y compris avec ex-aequo.
#'
#' @param x Vecteur numerique groupe 1 (ou mesure avant).
#' @param y Vecteur numerique groupe 2 (ou mesure apres).
#' @param paired Logique, TRUE si apparie.
#' @param forcer_methode NULL ou "student", "welch", "mann_whitney", "wilcoxon_paired".
#' @param alpha Seuil de significativite.
#' @param alternative "two.sided", "less" ou "greater".
#' @return Liste detaillee des resultats.
#' @export
tester_deux_echantillons_complet <- function(x, y,
                                             paired = FALSE,
                                             forcer_methode = NULL,
                                             alpha = 0.05,
                                             alternative = "two.sided") {
  x <- stats::na.omit(as.numeric(x))
  y <- stats::na.omit(as.numeric(y))
  
  if (paired) {
    diffs <- x - y
    norm_diff <- if (length(diffs) >= 3 && length(diffs) <= 5000) stats::shapiro.test(diffs)$p.value else NA_real_
    utiliser_t <- if (!is.null(forcer_methode)) {
      forcer_methode == "student"
    } else {
      !is.na(norm_diff) && norm_diff > alpha
    }
    
    if (utiliser_t) {
      obj <- stats::t.test(x, y, paired = TRUE, alternative = alternative, conf.level = 1 - alpha)
      methode <- "Student apparie"
      stat_val <- unname(obj$statistic)
      p_val <- obj$p.value
    } else {
      obj <- stats::wilcox.test(x, y, paired = TRUE, alternative = alternative, exact = FALSE)
      methode <- "Wilcoxon signe sur rangs (apparie, ex-aequo geres)"
      stat_val <- unname(obj$statistic)
      p_val <- obj$p.value
    }
    
    return(list(
      methode = methode,
      normalite_differences_p = norm_diff,
      statistique = stat_val,
      p_value = p_val,
      cohens_d = cohens_d_effet(x, y, paired = TRUE),
      decision = decider_test(p_val, alpha)
    ))
  }
  
  norm_x <- if (length(x) >= 3 && length(x) <= 5000) stats::shapiro.test(x)$p.value else NA_real_
  norm_y <- if (length(y) >= 3 && length(y) <= 5000) stats::shapiro.test(y)$p.value else NA_real_
  var_test_obj <- stats::var.test(x, y)
  var_p <- var_test_obj$p.value
  
  methode_choisie <- if (!is.null(forcer_methode)) {
    forcer_methode
  } else if (!is.na(norm_x) && !is.na(norm_y) && norm_x > alpha && norm_y > alpha) {
    if (!is.na(var_p) && var_p > alpha) "student" else "welch"
  } else {
    "mann_whitney"
  }
  
  if (methode_choisie == "student") {
    obj <- stats::t.test(x, y, var.equal = TRUE, alternative = alternative, conf.level = 1 - alpha)
    nom_methode <- "Student (2 echantillons independants, variances egales)"
  } else if (methode_choisie == "welch") {
    obj <- stats::t.test(x, y, var.equal = FALSE, alternative = alternative, conf.level = 1 - alpha)
    nom_methode <- "Welch (2 echantillons independants, variances inegales)"
  } else {
    obj <- stats::wilcox.test(x, y, alternative = alternative, exact = FALSE)
    nom_methode <- "Mann-Whitney / Wilcoxon sur rangs (2 echantillons, ex-aequo geres)"
  }
  
  n1 <- length(x)
  n2 <- length(y)
  r_rang_biserial <- if (methode_choisie == "mann_whitney") {
    1 - (2 * unname(obj$statistic)) / (n1 * n2)
  } else {
    NA_real_
  }
  
  list(
    methode = nom_methode,
    normalite_p = c(x = norm_x, y = norm_y),
    egalite_variances_F_p = var_p,
    statistique = unname(obj$statistic),
    p_value = obj$p.value,
    cohens_d = cohens_d_effet(x, y, paired = FALSE),
    r_rang_biserial = r_rang_biserial,
    decision = decider_test(obj$p.value, alpha)
  )
}

#' Test des signes (1 echantillon par rapport a une mediane m0 ou 2 series appariees)
#'
#' @param x Vecteur numerique.
#' @param y Vecteur numerique optionnel (si apparie, teste x - y contre 0).
#' @param m0 Mediane theorique sous H0.
#' @param alpha Seuil de significativite.
#' @param alternative "two.sided", "less" ou "greater".
#' @return Liste avec nombre de differences positives, effectif utile et p-valeur binomiale.
#' @export
tester_signes <- function(x, y = NULL, m0 = 0, alpha = 0.05, alternative = "two.sided") {
  x <- as.numeric(x)
  diffs <- if (is.null(y)) x - m0 else x - as.numeric(y)
  diffs <- diffs[!is.na(diffs) & diffs != 0]
  n_plus <- sum(diffs > 0)
  n_utiles <- length(diffs)
  bt <- stats::binom.test(x = n_plus, n = n_utiles, p = 0.5, alternative = alternative)
  list(
    methode = "Test des signes (loi binomiale exacte)",
    n_positifs = n_plus,
    n_negatifs = n_utiles - n_plus,
    n_utiles_hors_ex_aequo = n_utiles,
    p_value = bt$p.value,
    decision = decider_test(bt$p.value, alpha)
  )
}

#' ANOVA a 1 facteur ou Kruskal-Wallis + tailles d'effet (eta2, omega2) et post-hoc
#'
#' @param valeur Vecteur numerique de la variable reponse.
#' @param groupe Vecteur facteur / caractere indiquant le groupe.
#' @param alpha Seuil de significativite.
#' @return Liste complete avec statistiques, tailles d'effet et tests post-hoc.
#' @export
tester_un_facteur_complet <- function(valeur, groupe, alpha = 0.05) {
  df <- stats::na.omit(data.frame(valeur = as.numeric(valeur), groupe = as.factor(groupe)))
  groupes_list <- split(df$valeur, df$groupe)
  norm_p <- vapply(groupes_list, function(v) {
    if (length(v) >= 3 && length(v) <= 5000) stats::shapiro.test(v)$p.value else NA_real_
  }, numeric(1))
  bartlett_p <- if (nlevels(df$groupe) >= 2) stats::bartlett.test(valeur ~ groupe, data = df)$p.value else NA_real_
  
  tous_normaux <- all(!is.na(norm_p)) && all(norm_p > alpha)
  homoscedastique <- !is.na(bartlett_p) && (bartlett_p > alpha)
  
  if (tous_normaux && homoscedastique) {
    fit <- stats::aov(valeur ~ groupe, data = df)
    tbl <- summary(fit)[[1]]
    ss_trt <- tbl[["Sum Sq"]][1]
    ss_res <- tbl[["Sum Sq"]][2]
    ss_tot <- sum(tbl[["Sum Sq"]])
    ms_res <- tbl[["Mean Sq"]][2]
    df_trt <- tbl[["Df"]][1]
    
    eta_sq <- ss_trt / ss_tot
    omega_sq <- max(0, (ss_trt - df_trt * ms_res) / (ss_tot + ms_res))
    f_val <- tbl[["F value"]][1]
    p_val <- tbl[["Pr(>F)"]][1]
    
    list(
      methode = "ANOVA a 1 facteur (parametrique)",
      normalite_par_groupe_p = norm_p,
      bartlett_p = bartlett_p,
      statistique_F = f_val,
      p_value = p_val,
      eta_carre = eta_sq,
      omega_carre = omega_sq,
      decision = decider_test(p_val, alpha),
      post_hoc = stats::TukeyHSD(fit, conf.level = 1 - alpha)
    )
  } else {
    kw <- stats::kruskal.test(valeur ~ groupe, data = df)
    h_val <- unname(kw$statistic)
    p_val <- kw$p.value
    n_tot <- nrow(df)
    k_grp <- nlevels(df$groupe)
    eta_h <- max(0, (h_val - k_grp + 1) / (n_tot - k_grp))
    
    list(
      methode = "Test de Kruskal-Wallis (non parametrique)",
      normalite_par_groupe_p = norm_p,
      bartlett_p = bartlett_p,
      statistique_H = h_val,
      p_value = p_val,
      eta_carre_rangs = eta_h,
      decision = decider_test(p_val, alpha),
      post_hoc = stats::pairwise.wilcox.test(df$valeur, df$groupe, p.adjust.method = "BH")
    )
  }
}

#' ANOVA a 2 facteurs (effets principaux + interaction) + eta2 partiel
#'
#' @param valeur Vecteur numerique.
#' @param facteur_a Premier facteur.
#' @param facteur_b Deuxieme facteur.
#' @param avec_interaction Logique, inclut facteur_a:facteur_b si TRUE.
#' @param alpha Seuil de significativite.
#' @return Liste contenant la table ANOVA, eta2 partiels et decisions.
#' @export
tester_anova_deux_facteurs <- function(valeur, facteur_a, facteur_b,
                                       avec_interaction = TRUE, alpha = 0.05) {
  df <- stats::na.omit(data.frame(
    valeur = as.numeric(valeur),
    facteur_a = as.factor(facteur_a),
    facteur_b = as.factor(facteur_b)
  ))
  formule <- if (avec_interaction) {
    valeur ~ facteur_a * facteur_b
  } else {
    valeur ~ facteur_a + facteur_b
  }
  fit <- stats::aov(formule, data = df)
  tbl <- summary(fit)[[1]]
  ss_res <- tbl["Residuals", "Sum Sq"]
  
  lignes <- rownames(tbl)
  effets <- lignes[trimws(lignes) != "Residuals"]
  res_effets <- lapply(effets, function(eff) {
    ss_eff <- tbl[eff, "Sum Sq"]
    p_eff <- tbl[eff, "Pr(>F)"]
    eta_partiel <- ss_eff / (ss_eff + ss_res)
    list(
      effet = trimws(eff),
      F_val = tbl[eff, "F value"],
      p_value = p_eff,
      eta_carre_partiel = eta_partiel,
      decision = decider_test(p_eff, alpha)
    )
  })
  
  list(
    methode = if (avec_interaction) "ANOVA a 2 facteurs avec interaction" else "ANOVA a 2 facteurs additif",
    table_anova = tbl,
    effets = res_effets
  )
}

#' Test de Friedman (donnees repetees / plans en blocs non parametriques)
#'
#' @param y Vecteur numerique de la mesure.
#' @param groupes Facteur de traitement / condition.
#' @param blocs Facteur bloc / sujet.
#' @param alpha Seuil de significativite.
#' @return Liste avec statistique Q de Friedman, W de Kendall et p-valeur.
#' @export
tester_friedman <- function(y, groupes, blocs, alpha = 0.05) {
  df <- stats::na.omit(data.frame(
    y = as.numeric(y),
    groupes = as.factor(groupes),
    blocs = as.factor(blocs)
  ))
  ft <- stats::friedman.test(y ~ groupes | blocs, data = df)
  k <- nlevels(df$groupes)
  n <- nlevels(df$blocs)
  q_val <- unname(ft$statistic)
  w_kendall <- q_val / (n * (k - 1))
  
  list(
    methode = "Test de Friedman (blocs / mesures repetees)",
    statistique_Q = q_val,
    ddl = unname(ft$parameter),
    p_value = ft$p.value,
    w_kendall = w_kendall,
    decision = decider_test(ft$p.value, alpha)
  )
}

#' Test de Kolmogorov-Smirnov (comparaison de 2 distributions ou 1 echantillon)
#'
#' @param x Vecteur numerique.
#' @param y Vecteur numerique optionnel (si NULL, teste face a une loi normale centree reduite).
#' @param alpha Seuil de significativite.
#' @return Liste avec statistique D et p-valeur.
#' @export
tester_kolmogorov_smirnov <- function(x, y = NULL, alpha = 0.05) {
  x <- stats::na.omit(as.numeric(x))
  if (is.null(y)) {
    ks <- stats::ks.test(x, "pnorm", mean = mean(x), sd = stats::sd(x))
    methode <- "Kolmogorov-Smirnov (ajustement normal empirique)"
  } else {
    y <- stats::na.omit(as.numeric(y))
    ks <- stats::ks.test(x, y)
    methode <- "Kolmogorov-Smirnov (comparaison de 2 distributions)"
  }
  list(
    methode = methode,
    statistique_D = unname(ks$statistic),
    p_value = ks$p.value,
    decision = decider_test(ks$p.value, alpha)
  )
}

#' Tests categoriels : Khi-deux (adequation / independance), Fisher exact, McNemar, V de Cramer
#'
#' @param x Vecteur categoriel 1.
#' @param y Vecteur categoriel 2 optionnel.
#' @param p_attendu Vecteur de probabilites theoriques pour l'adequation.
#' @param mcnemar Logique, TRUE pour un tableau 2x2 apparie (test de McNemar).
#' @param alpha Seuil de significativite.
#' @return Liste des resultats.
#' @export
tester_categoriel_complet <- function(x, y = NULL, p_attendu = NULL, mcnemar = FALSE, alpha = 0.05) {
  if (is.null(y)) {
    tab <- table(x)
    chi <- stats::chisq.test(tab, p = p_attendu)
    n <- sum(tab)
    k <- length(tab)
    v_cramer <- if (k > 1) sqrt(unname(chi$statistic) / (n * (k - 1))) else NA_real_
    return(list(
      methode = "Khi-deux d'adequation",
      tableau = tab,
      statistique_chi2 = unname(chi$statistic),
      ddl = unname(chi$parameter),
      p_value = chi$p.value,
      v_cramer = v_cramer,
      decision = decider_test(chi$p.value, alpha)
    ))
  }
  
  tab <- table(x, y)
  if (mcnemar) {
    mc <- stats::mcnemar.test(tab, correct = TRUE)
    return(list(
      methode = "Test de McNemar (donnees binaires appariees)",
      tableau = tab,
      statistique_chi2 = unname(mc$statistic),
      ddl = unname(mc$parameter),
      p_value = mc$p.value,
      decision = decider_test(mc$p.value, alpha)
    ))
  }
  
  attendus <- suppressWarnings(stats::chisq.test(tab)$expected)
  if (any(attendus < 5) && nrow(tab) == 2 && ncol(tab) == 2) {
    ft <- stats::fisher.test(tab)
    return(list(
      methode = "Test exact de Fisher (effectifs theoriques < 5)",
      tableau = tab,
      odds_ratio = unname(ft$estimate),
      p_value = ft$p.value,
      decision = decider_test(ft$p.value, alpha)
    ))
  }
  
  chi <- stats::chisq.test(tab, correct = FALSE)
  n <- sum(tab)
  min_dim <- min(nrow(tab), ncol(tab)) - 1
  v_cramer <- if (min_dim > 0) sqrt(unname(chi$statistic) / (n * min_dim)) else NA_real_
  
  list(
    methode = "Khi-deux d'independance",
    tableau = tab,
    effectifs_attendus_min = min(attendus),
    statistique_chi2 = unname(chi$statistic),
    ddl = unname(chi$parameter),
    p_value = chi$p.value,
    v_cramer = v_cramer,
    decision = decider_test(chi$p.value, alpha)
  )
}

#' Tests de proportions (1 proportion ou comparaison de 2 proportions)
#'
#' @param x Nombre de succes (ou vecteur de 2 succes si 2 groupes).
#' @param n Taille d'echantillon (ou vecteur de 2 effectifs si 2 groupes).
#' @param p0 Proportion theorique sous H0 (pour 1 echantillon).
#' @param exact Logique, TRUE pour test binomial exact sur 1 echantillon.
#' @param alpha Seuil de significativite.
#' @return Liste avec proportions observees, statistique et p-valeur.
#' @export
tester_proportions <- function(x, n, p0 = NULL, exact = FALSE, alpha = 0.05) {
  if (length(x) == 1L && !is.null(p0)) {
    if (exact) {
      bt <- stats::binom.test(x = x, n = n, p = p0, conf.level = 1 - alpha)
      return(list(
        methode = "Test binomial exact (1 proportion)",
        proportion_observee = x / n,
        p0 = p0,
        p_value = bt$p.value,
        intervalle_confiance = as.numeric(bt$conf.int),
        decision = decider_test(bt$p.value, alpha)
      ))
    }
    pt <- stats::prop.test(x = x, n = n, p = p0, conf.level = 1 - alpha, correct = FALSE)
    return(list(
      methode = "Test du Khi-deux de proportion (1 echantillon)",
      proportion_observee = x / n,
      p0 = p0,
      statistique_chi2 = unname(pt$statistic),
      p_value = pt$p.value,
      intervalle_confiance = as.numeric(pt$conf.int),
      decision = decider_test(pt$p.value, alpha)
    ))
  }
  
  pt2 <- stats::prop.test(x = x, n = n, conf.level = 1 - alpha, correct = FALSE)
  list(
    methode = "Comparaison de 2 proportions (Khi-deux)",
    proportions_observees = x / n,
    statistique_chi2 = unname(pt2$statistic),
    p_value = pt2$p.value,
    decision = decider_test(pt2$p.value, alpha)
  )
}

#' Correlation lineaire de Pearson ou de rang de Spearman
#'
#' @param x Vecteur numerique 1.
#' @param y Vecteur numerique 2.
#' @param methode NULL (auto selon normalite), "pearson" ou "spearman".
#' @param alpha Seuil de significativite.
#' @return Liste avec coefficient estime, p-valeur et decision.
#' @export
tester_correlation_complete <- function(x, y, methode = NULL, alpha = 0.05) {
  df <- stats::na.omit(data.frame(x = as.numeric(x), y = as.numeric(y)))
  if (is.null(methode)) {
    nx <- if (nrow(df) >= 3 && nrow(df) <= 5000) stats::shapiro.test(df$x)$p.value else NA_real_
    ny <- if (nrow(df) >= 3 && nrow(df) <= 5000) stats::shapiro.test(df$y)$p.value else NA_real_
    methode <- if (!is.na(nx) && !is.na(ny) && nx > alpha && ny > alpha) "pearson" else "spearman"
  }
  ct <- suppressWarnings(stats::cor.test(df$x, df$y, method = methode, conf.level = 1 - alpha))
  list(
    methode = paste0("Correlation de ", toupper(methode)),
    estimation = unname(ct$estimate),
    statistique = unname(ct$statistic),
    p_value = ct$p.value,
    intervalle_confiance = if (!is.null(ct$conf.int)) as.numeric(ct$conf.int) else NA,
    decision = decider_test(ct$p.value, alpha)
  )
}

#' Calcul de puissance statistique (1 - beta) ou de taille d'echantillon n
#'
#' Couvre les tests t (1 echantillon, 2 echantillons, apparies) et les proportions.
#'
#' @param type_test "t" ou "prop".
#' @param n Taille d'echantillon (ou NULL pour la calculer).
#' @param puissance Puissance souhaitee 1 - beta (ou NULL pour la calculer).
#' @param effet Taille d'effet d (pour "t") ou h de Cohen / difference (pour "prop").
#' @param alpha Risque de premiere espece (defaut 0.05).
#' @param t_type Sous-type pour "t" : "two.sample", "one.sample", "paired".
#' @param p1 Proportion 1 (pour "prop").
#' @param p2 Proportion 2 (pour "prop", optionnel).
#' @return Resultat de power.t.test ou power.prop.test.
#' @export
dimensionner_etude <- function(type_test = c("t", "prop"),
                               n = NULL,
                               puissance = NULL,
                               effet = NULL,
                               alpha = 0.05,
                               t_type = "two.sample",
                               p1 = NULL,
                               p2 = NULL) {
  type_test <- match.arg(type_test)
  stopifnot(xor(is.null(n), is.null(puissance)))
  
  if (type_test == "t") {
    stopifnot(!is.null(effet))
    return(stats::power.t.test(
      n = n,
      delta = effet,
      sd = 1,
      sig.level = alpha,
      power = puissance,
      type = t_type
    ))
  }
  
  stopifnot(!is.null(p1))
  stats::power.prop.test(
    n = n,
    p1 = p1,
    p2 = p2,
    sig.level = alpha,
    power = puissance
  )
}
