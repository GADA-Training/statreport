# statreport

**Version actuelle :** `0.3.0`  
**Depot :** `GADA-Training/statreport`

`statreport` est un package R concu pour automatiser l'audit de donnees, la selection et l'execution de tests statistiques, le calcul des tailles d'effet et de puissance, ainsi que la production de syntheses et rapports reproductibles.

---

## 1. Quel probleme metier sommes-nous reellement en train de resoudre ?

Dans les enquetes, essais agronomiques, etudes environnementales et travaux de recherche appliquee, le passage des donnees brutes aux resultats statistiques finals est souvent lent, repetitif et expose aux erreurs humaines :

- **Copier-coller manuel** des statistiques descriptives, resultats de tests, tableaux et graphiques vers des documents de rapport, source d'oubli ou d'inversion de chiffres.
- **Manque d'harmonisation methodologique** dans le choix des tests et la verification des hypotheses (normalite, egalite des variances, effectifs, appariement, mesures repetees).
- **Information incomplete ou peu tracable** : les *p*-valeurs seules ne suffisent pas toujours sans taille d'effet, puissance / dimensionnement, tests non parametriques ou categoriels adaptes, et trace exacte des operations.

`statreport` standardise ces etapes en regroupant dans un package R documente et teste les fonctions d'analyse, de decision statistique, de taille d'effet et de dimensionnement.

---

## 2. Qui va utiliser ce package / modele ?

- **Analystes de donnees, agronomes, environnementalistes et chercheurs** : pour executer des tests statistiques fiables et reproductibles sur des donnees d'etude ou d'essai.
- **Formateurs et equipes techniques (dont GADA Training / GADA Sol)** : pour disposer d'un outil commun, documente et testable lors des formations, ateliers et projets collaboratifs.
- **Etudiants et juniors en statistique / data science** : pour s'appuyer sur des fonctions claires, des tests unitaires et un guide pas a pas afin de limiter les erreurs de methode.

---

## 3. Quelle decision permet-il de prendre ?

Le package aide a repondre a une question centrale : **« Les groupes, zones, traitements ou modalites compares different-ils de maniere statistiquement significative, et quelle est l'ampleur ou la portee de cet effet ? »**

Concretement, ses sorties aident a :
- **Valider ou rejeter H0 de maniere explicite** (`decider_test()`) selon le seuil alpha fixe avant l'analyse.
- **Comparer des groupes ou modalites** (1 echantillon, 2 echantillons independants ou apparies, ANOVA 1 ou 2 facteurs, Friedman, Kolmogorov-Smirnov, variables categorielles et proportions) et mesurer l'intensite des associations ou differences (d de Cohen, eta2, omega2, V de Cramer, W de Kendall, correlations).
- **Dimensionner ou evaluer une etude** (`dimensionner_etude()`, `analyser_fonction_test()`) pour calibrer les effectifs ou analyser la puissance statistique.
- **Orienter des actions terrain, agronomiques, environnementales ou scientifiques** sur la base de resultats reproductibles.

---

## 4. Comment sera-t-il deploye et surveille ?

- **Deploiement** :
  - Le code source est heberge et versionne sur GitHub dans le depot public `https://github.com/GADA-Training/statreport` (branche `master` et etiquettes de version comme `v0.3.0`).
  - L'installation se fait dans R via `remotes::install_github("GADA-Training/statreport")` ou en ciblant une version / branche precise (`ref = "master"` ou `@v0.3.0`).
  - Les dependances necessaires sont gerees via `DESCRIPTION` (`Imports` et `Suggests`).
- **Surveillance et controle qualite** :
  - **Tests automatises (`testthat`)** : execution de la suite de tests unitaires pour verifier le comportement des fonctions cles.
  - **Verification du package (`devtools::check()`)** : controle de la structure du package, de la documentation `roxygen2` (`man/`), du `NAMESPACE` et des regles d'encodage/portabilite (objectif : `0 errors | 0 warnings | 0 notes`).
  - **Suivi des versions et retours** : journalisation des evolutions (`NEWS.md`, commits Git) et suivi des anomalies ou ameliorations via les *Issues* GitHub.

---

## 5. Que se passe-t-il s'il se trompe ?

Comme tout outil statistique ou logiciel, `statreport` peut rencontrer des limites ou produire une conclusion inadaptee si les entrees sont mal preparees ou si les hypotheses du modele ne sont pas respectees :

- **Donnees mal encodees, manquantes ou hors cadre** : des valeurs aberrantes, des echantillons tres petits, des ex-aequo nombreux ou des donnees non independantes mal specifiees peuvent biaiser un test ou une estimation.
- **Erreur de lecture statistique** : un rejet de H0 (*p* < alpha) ne prouve pas a lui seul un lien de causalite ni une importance pratique majeure ; a l'inverse, un non-rejet peut resulter d'une puissance insuffisante ou d'un effectif trop faible.
- **Erreur d'execution ou bug logiciel** : R renvoie un message d'erreur ou d'avertissement explicite.
- **Conduite a tenir** :
  1. Inspecter les donnees en amont (types, valeurs manquantes, distribution, groupes) et verifier les arguments passes a la fonction.
  2. Croiser la *p*-valeur avec la taille d'effet, la puissance et le contexte metier avant de conclure.
  3. Si un bug est identifie dans le code, reproduire le cas minimal, ouvrir une *Issue* sur GitHub (`GADA-Training/statreport`), corriger dans `R/`, relancer `devtools::document()`, `devtools::test()` et `devtools::check()`, puis publier une mise a jour.

---

## Module `R/tests_complets_fromont_article.R`

### A quoi sert ce script ?
Ce script integre dans `statreport` l'ensemble des outils statistiques, tailles d'effet, calculs de puissance / dimensionnement et concepts theoriques inspires du polycopie *Tests statistiques* (Magalie Fromont) et des bonnes pratiques d'interpretation methodologique.

Il couvre notamment :
- **Decision statistique (`decider_test()`)** : evaluation formelle de la *p*-valeur face au seuil alpha (risque de premiere espece), avec formulation claire du rejet ou non-rejet de H0.
- **Theorie des tests et puissance (`analyser_fonction_test()`)** : evaluation de la fonction de test phi(x) (tests non randomises a valeurs dans {0, 1} ou randomises entre 0 et 1), regions critiques unilaterales/bilaterales, risque de seconde espece beta et simulation Monte Carlo de la courbe de puissance 1 - beta(theta).
- **Tests parametriques** : test *t* de Student sur 1 echantillon (`tester_un_echantillon_t()`), test du Khi-deux sur la variance (`tester_variance_chi2()`), test *F* de Fisher d'egalite des variances (`tester_egalite_variances()`), comparaison de 2 echantillons Student / Welch / apparie (`tester_deux_echantillons_complet()`), ANOVA a 1 facteur avec eta2, omega2 et post-hoc (`tester_un_facteur_complet()`), et ANOVA a 2 facteurs avec eta2 partiel (`tester_anova_deux_facteurs()`).
- **Tests non parametriques** : Mann-Whitney / Wilcoxon sur les rangs avec gestion des ex-aequo (`tester_deux_echantillons_complet()`), test des signes (`tester_signes()`), test de Friedman avec W de Kendall (`tester_friedman()`) et test de Kolmogorov-Smirnov (`tester_kolmogorov_smirnov()`).
- **Variables categorielles et proportions** : Khi-deux d'adequation et d'independance avec V de Cramer, test exact de Fisher, test de McNemar (`tester_categoriel_complet()`) et tests de proportions (`tester_proportions()`).
- **Correlations, tailles d'effet et dimensionnement** : correlations de Pearson et Spearman (`tester_correlation_complete()`), d de Cohen (`cohens_d_effet()`) et calcul de taille d'echantillon / puissance (`dimensionner_etude()`).

---

## Guide d'utilisation etape par etape

### Etape 1 : Installer et charger `statreport`
```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

remotes::install_github("GADA-Training/statreport", ref = "master", upgrade = FALSE)
library(statreport)
packageVersion("statreport")
```

### Etape 2 : Decision statistique et fonction de test phi(x)
```r
decider_test(p_value = 0.018, alpha = 0.05)$conclusion

sim_norm <- function(theta, n_sim) rnorm(n_sim, mean = theta, sd = 1)
res_phi <- analyser_fonction_test(
  stat_obs = c(0.8, 2.1, 1.96),
  theta_grid = seq(0, 3.5, by = 0.5),
  sim_fun = sim_norm,
  seuil = 1.645,
  direction = "greater",
  n_sim = 1000L
)
res_phi$phi_obs
res_phi$courbe_puissance
```

### Etape 3 : Comparer des groupes et calculer les tailles d'effet
```r
set.seed(42)
x <- rnorm(25, mean = 100, sd = 12)
y <- rnorm(25, mean = 108, sd = 12)

res_1e <- tester_un_echantillon_t(x, mu0 = 100)
res_var <- tester_variance_chi2(x, sigma0_sq = 144)
res_fvar <- tester_egalite_variances(x, y)
res_2ech <- tester_deux_echantillons_complet(x, y)
res_2ech$methode
res_2ech$p_value
res_2ech$cohens_d
tester_signes(x, m0 = 100)$p_value
```

### Etape 4 : ANOVA, Friedman, Kolmogorov-Smirnov et correlations
```r
set.seed(123)
val <- c(rnorm(12, 20, 3), rnorm(12, 24, 3), rnorm(12, 28, 3))
grp <- factor(rep(c("T1", "T2", "T3"), each = 12))
bloc <- factor(rep(paste0("B", 1:12), times = 3))
f2 <- factor(rep(c("A", "B"), length.out = 36))

res_a1 <- tester_un_facteur_complet(val, grp)
res_a2 <- tester_anova_deux_facteurs(val, grp, f2, avec_interaction = FALSE)
res_fr <- tester_friedman(val, grp, bloc)
res_ks <- tester_kolmogorov_smirnov(x, y)
res_cor <- tester_correlation_complete(x, y)
```

### Etape 5 : Tableaux categoriels, proportions et dimensionnement d'etude
```r
cat1 <- sample(c("Positif", "Negatif"), 50, replace = TRUE)
cat2 <- sample(c("ZoneA", "ZoneB"), 50, replace = TRUE)
res_cat <- tester_categoriel_complet(cat1, cat2)
res_cat$v_cramer

res_p1 <- tester_proportions(x = 32, n = 50, p0 = 0.5)
res_p2 <- tester_proportions(x = c(32, 20), n = c(50, 50))
dimensionner_etude(type_test = "t", puissance = 0.80, effet = 0.5, alpha = 0.05)
```
