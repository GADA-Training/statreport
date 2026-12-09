
# statreport

Analyses statistiques reproductibles et rapports professionnels.

## Installation

```r
install.packages("remotes")
remotes::install_github("GADA-Training/statreport")
```

## Exemple

```r
library(statreport)

audit_donnees(donnees_exemple(), "region")$score_qualite

generer_rapport_pro(
  donnees          = donnees_exemple(),
  variable_groupe  = "region",
  variables_cat    = c("sexe", "niveau", "satisfaction"),
  variables_quanti = c("age", "revenu", "score"),
  titre            = "Etude exemple",
  fichier          = "Rapport_Exemple.docx",
  dossier          = "."
)
```

Plan d'analyses depuis un fichier YAML :

```r
plan <- lire_plan(system.file("extdata", "objectifs_exemple.yaml", package = "statreport"))
plan_analyses(plan, donnees_exemple())
```

