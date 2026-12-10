# statreport 0.3.1

* Test de McNemar (tester_categoriel_complet(..., mcnemar = TRUE)) vérifié contre stats::mcnemar.test() : p-valeurs identiques.
* Khi-deux d'indépendance (sans correction de Yates) vérifié contre stats::chisq.test(correct = FALSE) ; test exact de Fisher vérifié contre stats::fisher.test().
* ω² de l'ANOVA (tester_un_facteur_complet()) vérifié par calcul direct sur un cas simulé.
* Correction : McNemar et ω² étaient déjà inclus dans 0.3.0 ; la mention contraire de la version 0.3.0 était inexacte.
* Documentation : le cadre de Neyman-Pearson est décrit dans l'aide de analyser_fonction_test().

# statreport 0.3.0

* Nouveau module de tests issu du polycopié de Magalie Fromont et de l'article méthodologique (R/tests_complets_fromont_article.R) :
  * décision au seuil α : decider_test() ;
  * fonction de test φ(x), région critique et courbe de puissance 1 - β(θ) : analyser_fonction_test() ;
  * taille d'effet d de Cohen : cohens_d_effet() ;
  * tests sur une moyenne, une variance, deux variances, deux échantillons : tester_un_echantillon_t(), tester_variance_chi2(), tester_egalite_variances(), tester_deux_echantillons_complet() ;
  * plusieurs groupes et deux facteurs : tester_un_facteur_complet(), tester_anova_deux_facteurs() ;
  * tests non paramétriques : tester_signes(), tester_friedman(), tester_kolmogorov_smirnov() ;
  * catégorielles, proportions, corrélation : tester_categoriel_complet(), tester_proportions(), tester_correlation_complete() ;
  * dimensionnement de l'étude : dimensionner_etude().
* Correction : decider_test() lit désormais le champ $p.value des objets de test (et non $p_value).
* Tests testthat ajoutés (tests_complets, 21 tests). Suite de tests : PASS 38.
* Limite connue : pas de fonction dédiée à Neyman-Pearson / UMP ; le cadre théorique est dans analyser_fonction_test().

# statreport 0.2.0

* Audit de qualité des données (audit_donnees()), score sur 100.
* Tailles d'effet avec intervalles de confiance bootstrap (taille_effet()).
* Comparaisons deux à deux avec lettres de significativité (posthoc_quanti()).
* Modèles de régression, mixtes et diagnostics (modele_regression(), modele_mixte()).
* Données manquantes et analyse de sensibilité par imputation multiple.
* Estimations pondérées pour plans d'enquête (estimer_pondere()).
* Fiabilité des échelles et analyse factorielle.
* Puissance et taille d'échantillon.
* Cartes choroplèthes et graphiques professionnels (palette Okabe-Ito).
* Tableau 1 au format publication (table1_pro()).
* Plan d'analyses YAML (lire_plan(), plan_analyses()).
* Journal de reproductibilité JSON (creer_journal()).
* Rapport Word professionnel (generer_rapport_pro()).
* Tableau de bord Quarto (creer_tableau_de_bord()).
