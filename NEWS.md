# statreport 0.6.0

* Ajout de `assistant_ia()` : assistant optionnel utilisant des API de modeles de langage gratuites, avec chaine de secours (Groq en premier). Desactive par defaut : seules des metadonnees sont envoyees, et l'envoi exige `accord_envoi = TRUE`.
* Ajout de `ia_contexte_etude()` pour construire ce resume sans donnees individuelles.
* Les messages d'erreur indiquent desormais la raison de l'echec de chaque fournisseur.
* Les reponses de l'assistant sont completes (limite de 1500 tokens) et concises (200 mots maximum).
* La consigne interdit les conclusions causales et rappelle que la p-valeur ne mesure pas l'ampleur de l'effet.

# statreport 0.5.0

* Choix de style pour les tableaux (6 styles) et les figures (4 styles) : `styles_tableaux()`, `styles_figures()`, `definir_style()`, `obtenir_style()`.
* Apercu Word de tous les styles pour comparer : `apercu_styles()`.
* Menu interactif et memorisation du choix : `choisir_style()` (persistant = TRUE).
* `construire_ft()` et `style_ft()` acceptent `style` ; `theme_rapport()` et `definir_palette()` suivent le style de figure courant.
* Style par defaut inchange (`booktabs` et `couleur_sobre`).

# statreport 0.4.0

* Tableau de bord d'étude (tableau_de_bord_etude()) en HTML et en Word, au style d'un mémoire : interprétations en français, numérotation des sections, analyse de sensibilité quand un groupe compte moins de 5 répondants.
* Rapport Word construit sur un modèle de styles (modele_word).

- Assistant d'étude pas à pas : `assistant_etude()` (import, contrôle qualité, objectifs, choix du test).
- Reconnaissance des objectifs en français : `classer_objectif()`.
- Import des exports KoboToolbox : `importer_kobo()` (doublons, refus de consentement, colonnes techniques et champs libres retirés, noms courts).
- Typage des variables : `typer_variables()`.
- Vérification de mise à jour : `verifier_mise_a_jour()`.
- Limites : les objectifs d'association, de proportion, de modélisation et de comparaison appariée ne sont pas encore calculés par l'assistant.

# statreport 0.3.1

- Test de McNemar (`tester_categoriel_complet(..., mcnemar = TRUE)`) vérifié contre `stats::mcnemar.test()` : *p*-valeurs identiques.
- Khi-deux d'indépendance (sans correction de Yates) vérifié contre `stats::chisq.test(correct = FALSE)` ; test exact de Fisher vérifié contre `stats::fisher.test()`.
- $\omega^2$ de l'ANOVA (`tester_un_facteur_complet()`) vérifié par calcul direct sur un cas simulé.
- Correction : McNemar et $\omega^2$ étaient déjà inclus dans `0.3.0` ; la mention contraire de la version `0.3.0` était inexacte.
- Documentation : le cadre de Neyman-Pearson est décrit dans l'aide de `analyser_fonction_test()`.

# statreport 0.3.0

- Nouveau module de tests issu du polycopié de Magalie Fromont et de l'article méthodologique (`R/tests_complets_fromont_article.R`) :
  - décision au seuil $\alpha$ : `decider_test()` ;
  - fonction de test $\varphi(x)$, région critique et courbe de puissance $1 - \beta(\theta)$ : `analyser_fonction_test()` ;
  - taille d'effet $d$ de Cohen : `cohens_d_effet()` ;
  - tests sur une moyenne, une variance, deux variances, deux échantillons : `tester_un_echantillon_t()`, `tester_variance_chi2()`, `tester_egalite_variances()`, `tester_deux_echantillons_complet()` ;
  - plusieurs groupes et deux facteurs : `tester_un_facteur_complet()`, `tester_anova_deux_facteurs()` ;
  - tests non paramétriques : `tester_signes()`, `tester_friedman()`, `tester_kolmogorov_smirnov()` ;
  - variables catégorielles, proportions, corrélation : `tester_categoriel_complet()`, `tester_proportions()`, `tester_correlation_complete()` ;
  - dimensionnement de l'étude : `dimensionner_etude()`.
- Correction : `decider_test()` lit désormais le champ `$p.value` des objets de test (et non `$p_value`).
- Tests `testthat` ajoutés (`tests_complets`, 21 tests). Suite de tests : `PASS 38`.
- Limite connue : pas de fonction dédiée à Neyman-Pearson / UMP ; le cadre théorique est dans `analyser_fonction_test()`.

# statreport 0.2.0

- Audit de qualité des données (`audit_donnees()`), score sur 100.
- Tailles d'effet avec intervalles de confiance bootstrap (`taille_effet()`).
- Comparaisons deux à deux avec lettres de significativité (`posthoc_quanti()`).
- Modèles de régression, mixtes et diagnostics (`modele_regression()`, `modele_mixte()`).
- Données manquantes et analyse de sensibilité par imputation multiple.
- Estimations pondérées pour plans d'enquête (`estimer_pondere()`).
- Fiabilité des échelles et analyse factorielle.
- Puissance et taille d'échantillon.
- Cartes choroplèthes et graphiques professionnels (palette Okabe-Ito).
- Tableau 1 au format publication (`table1_pro()`).
- Plan d'analyses YAML (`lire_plan()`, `plan_analyses()`).
- Journal de reproductibilité JSON (`creer_journal()`).
- Rapport Word professionnel (`generer_rapport_pro()`).
- Tableau de bord Quarto (`creer_tableau_de_bord()`).
