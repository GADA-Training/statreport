<p align="center">
  <img src="man/figures/auteur.jfif" width="150" alt="Ir. Fazili Bagalwa Arsène">
  <br>
  <b>Ir. Fazili Bagalwa Arsène</b>, environmental engineer and spatial/agronomic data analyst, Goma (DRC)
</p>

<p align="center">
  <img src="man/figures/logos_partenaires.png" width="700" alt="Partner institutions">
</p>

> Developed within the training programme *Scientific research, data analysis and artificial intelligence*, second activity of the programme with C-EHMD, GADA Training, ASAFR, GeoMinds AFRICA, Hope Land Congo and FormaSIG.

> Développé dans le cadre de la formation *Recherche scientifique, analyse des données et intelligence artificielle*, deuxième activité du programme avec C-EHMD, GADA Training, ASAFR, GeoMinds AFRICA, Hope Land Congo et FormaSIG.

# statreport

**Version actuelle :** `0.6.0`  
**Dépôt :** `GADA-Training/statreport`

`statreport` est un package R conçu pour automatiser l'audit de données, la sélection et l'exécution de tests statistiques, le calcul des tailles d'effet et de puissance, ainsi que la production de synthèses et rapports reproductibles.

---

## 1. Quel problème métier sommes-nous réellement en train de résoudre ?

Dans les enquêtes, essais agronomiques, études environnementales et travaux de recherche appliquée, le passage des données brutes aux résultats statistiques finals est souvent lent, répétitif et exposé aux erreurs humaines :

- **Copier-coller manuel** des statistiques descriptives, résultats de tests, tableaux et graphiques vers des documents de rapport, source d'oubli ou d'inversion de chiffres.
- **Manque d'harmonisation méthodologique** dans le choix des tests et la vérification des hypothèses (normalité, égalité des variances, effectifs, appariement, mesures répétées).
- **Information incomplète ou peu traçable** : les *p*-valeurs seules ne suffisent pas toujours sans taille d'effet, puissance / dimensionnement, tests non paramétriques ou catégoriels adaptés, et trace exacte des opérations.

`statreport` standardise ces étapes en regroupant dans un package R documenté et testé les fonctions d'analyse, de décision statistique, de taille d'effet et de dimensionnement.

---

## 2. Qui va utiliser ce package / modèle ?

- **Analystes de données, agronomes, environnementalistes et chercheurs** : pour exécuter des tests statistiques fiables et reproductibles sur des données d'étude ou d'essai.
- **Formateurs et équipes techniques (dont GADA Training / GADA Sol)** : pour disposer d'un outil commun, documenté et testable lors des formations, ateliers et projets collaboratifs.
- **Étudiants et juniors en statistique / data science** : pour s'appuyer sur des fonctions claires, des tests unitaires et un guide pas à pas afin de limiter les erreurs de méthode.

---

## 3. Quelle décision permet-il de prendre ?

Le package aide à répondre à une question centrale : **« Les groupes, zones, traitements ou modalités comparés diffèrent-ils de manière statistiquement significative, et quelle est l'ampleur ou la portée de cet effet ? »**

Concrètement, ses sorties aident à :
- **Valider ou rejeter $H_0$ de manière explicite** (`decider_test()`) selon le seuil $\alpha$ fixé avant l'analyse.
- **Comparer des groupes ou modalités** (1 échantillon, 2 échantillons indépendants ou appariés, ANOVA 1 ou 2 facteurs, Friedman, Kolmogorov-Smirnov, variables catégorielles et proportions) et mesurer l'intensité des associations ou différences ($d$ de Cohen, $\eta^2$, $\omega^2$, $V$ de Cramer, $W$ de Kendall, corrélations).
- **Dimensionner ou évaluer une étude** (`dimensionner_etude()`, `analyser_fonction_test()`) pour calibrer les effectifs ou analyser la puissance statistique.
- **Orienter des actions terrain, agronomiques, environnementales ou scientifiques** sur la base de résultats reproductibles.

---

## 4. Comment sera-t-il déployé et surveillé ?

- **Déploiement** :
  - Le code source est hébergé et versionné sur GitHub dans le dépôt public `[https://github.com/GADA-Training/statreport](https://github.com/GADA-Training/statreport)` (branche `master` et étiquettes de version comme `v0.4.0`).
  - L'installation se fait dans R via `remotes::install_github("GADA-Training/statreport", upgrade = "never")` ou en ciblant une version / branche précise (`ref = "master"` ou `@v0.4.0`).
  - Les dépendances nécessaires sont gérées via `DESCRIPTION` (`Imports` et `Suggests`).
- **Surveillance et contrôle qualité** :
  - **Tests automatisés (`testthat`)** : exécution de la suite de tests unitaires pour vérifier le comportement des fonctions clés.
  - **Vérification du package (`devtools::check()`)** : contrôle de la structure du package, de la documentation `roxygen2` (`man/`), du `NAMESPACE` et des règles d'encodage/portabilité (objectif : `0 errors | 0 warnings | 0 notes`).
  - **Suivi des versions et retours** : journalisation des évolutions (`NEWS.md`, commits Git) et suivi des anomalies ou améliorations via les *Issues* GitHub.

---

## 5. Que se passe-t-il s'il se trompe ?

Comme tout outil statistique ou logiciel, `statreport` peut rencontrer des limites ou produire une conclusion inadaptée si les entrées sont mal préparées ou si les hypothèses du modèle ne sont pas respectées :

- **Données mal encodées, manquantes ou hors cadre** : des valeurs aberrantes, des échantillons très petits, des ex-aequo nombreux ou des données non indépendantes mal spécifiées peuvent biaiser un test ou une estimation.
- **Erreur de lecture statistique** : un rejet de $H_0$ ($p < \alpha$) ne prouve pas à lui seul un lien de causalité ni une importance pratique majeure ; à l'inverse, un non-rejet peut résulter d'une puissance insuffisante ou d'un effectif trop faible.
- **Erreur d'exécution ou bug logiciel** : R renvoie un message d'erreur ou d'avertissement explicite.
- **Conduite à tenir** :
  1. Inspecter les données en amont (types, valeurs manquantes, distribution, groupes) et vérifier les arguments passés à la fonction.
  2. Croiser la *p*-valeur avec la taille d'effet, la puissance et le contexte métier avant de conclure.
  3. Si un bug est identifié dans le code, reproduire le cas minimal, ouvrir une *Issue* sur GitHub (`GADA-Training/statreport`), corriger dans `R/`, relancer `devtools::document()`, `devtools::test()` et `devtools::check()`, puis publier une mise à jour.

---

## Updating / Mise à jour

```r
remotes::install_github("GADA-Training/statreport", upgrade = "never")
packageVersion("statreport")
verifier_mise_a_jour()   # indique si une version plus récente est publiée
```

---

## Module `R/tests_complets_fromont_article.R`

### À quoi sert ce script ?
Ce script intègre dans `statreport` l'ensemble des outils statistiques, tailles d'effet, calculs de puissance / dimensionnement et concepts théoriques inspirés du polycopié *Tests statistiques* (Magalie Fromont) et des bonnes pratiques d'interprétation méthodologique.

Il couvre notamment :
- **Décision statistique (`decider_test()`)** : évaluation formelle de la *p*-valeur face au seuil $\alpha$ (risque de première espèce), avec formulation claire du rejet ou non-rejet de $H_0$.
- **Théorie des tests et puissance (`analyser_fonction_test()`)** : évaluation de la fonction de test $\varphi(x)$ (tests non randomisés à valeurs dans $\{0, 1\}$ ou randomisés entre $0$ et $1$), régions critiques unilatérales/bilatérales, risque de seconde espèce $\beta$ et simulation Monte Carlo de la courbe de puissance $1 - \beta(\theta)$.
- **Tests paramétriques** : test *t* de Student sur 1 échantillon (`tester_un_echantillon_t()`), test du Khi-deux sur la variance (`tester_variance_chi2()`), test *F* de Fisher d'égalité des variances (`tester_egalite_variances()`), comparaison de 2 échantillons Student / Welch / apparié (`tester_deux_echantillons_complet()`), ANOVA à 1 facteur avec $\eta^2$, $\omega^2$ et post-hoc (`tester_un_facteur_complet()`), et ANOVA à 2 facteurs avec $\eta^2$ partiel (`tester_anova_deux_facteurs()`).
- **Tests non paramétriques** : Mann-Whitney / Wilcoxon sur les rangs avec gestion des ex-aequo (`tester_deux_echantillons_complet()`), test des signes (`tester_signes()`), test de Friedman avec $W$ de Kendall (`tester_friedman()`) et test de Kolmogorov-Smirnov (`tester_kolmogorov_smirnov()`).
- **Variables catégorielles et proportions** : Khi-deux d'adéquation et d'indépendance avec $V$ de Cramer, test exact de Fisher, test de McNemar (`tester_categoriel_complet()`) et tests de proportions (`tester_proportions()`).
- **Corrélations, tailles d'effet et dimensionnement** : corrélations de Pearson et Spearman (`tester_correlation_complete()`), $d$ de Cohen (`cohens_d_effet()`) et calcul de taille d'échantillon / puissance (`dimensionner_etude()`).

---

## Guide d'utilisation étape par étape

### Étape 1 : installer et charger `statreport`
```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

remotes::install_github("GADA-Training/statreport", ref = "master", upgrade = "never")
library(statreport)
packageVersion("statreport")
```

### Étape 2 : décision statistique et fonction de test $\varphi(x)$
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

### Étape 3 : comparer des groupes et calculer les tailles d'effet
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

### Étape 4 : ANOVA, Friedman, Kolmogorov-Smirnov et corrélations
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

### Étape 5 : tableaux catégoriels, proportions et dimensionnement d'étude
```r
cat1 <- sample(c("Positif", "Negatif"), 50, replace = TRUE)
cat2 <- sample(c("ZoneA", "ZoneB"), 50, replace = TRUE)
res_cat <- tester_categoriel_complet(cat1, cat2)
res_cat$v_cramer

res_p1 <- tester_proportions(x = 32, n = 50, p0 = 0.5)
res_p2 <- tester_proportions(x = c(32, 20), n = c(50, 50))
dimensionner_etude(type_test = "t", puissance = 0.80, effet = 0.5, alpha = 0.05)
```

## Assistant IA (optionnel, depuis la version 0.6.0)

`assistant_ia()` pose une question en français à un modèle de langage gratuit (Groq par défaut, avec chaîne de secours vers d'autres fournisseurs) et renvoie une explication des résultats. Il ne calcule aucun nouveau chiffre.

- Désactivé par défaut : l'envoi exige `accord_envoi = TRUE`.
- Seules des métadonnées sont envoyées (nom du test, noms des variables, p-valeur, effectifs), jamais les données individuelles.
- Nécessite une clé gratuite (variable `GROQ_API_KEY` dans `.Renviron`) et le package `httr2`.
- Les services gratuits peuvent changer leurs modèles, leurs quotas et leurs conditions : vérifiez-les avant usage.

```r
ctx <- ia_contexte_etude("Kruskal-Wallis", c("acces_eau", "site"),
                         p_value = 0.0123, effectifs = c(A = 34, B = 41))
rep <- assistant_ia("Que signifie ce resultat pour mon memoire ?",
                    contexte = ctx, accord_envoi = TRUE)
cat(rep$texte, "\n\nFournisseur :", rep$fournisseur, "\n")
```

