
# statreport

Analyses statistiques automatisees et rapports Word pour n'importe quelle etude.

- Choix **et verification** automatiques des tests (normalite, homogeneite des variances)
- Tableaux (flextable) et figures (ggplot2)
- Rapport Word complet en une seule fonction

## Installation

```r
# install.packages("remotes")
remotes::install_github("GADA-Training/statreport")
```

## Exemple

```r
library(statreport)

generer_rapport(
  donnees          = donnees_exemple(),
  variable_groupe  = "region",
  variables_cat    = c("sexe", "niveau", "satisfaction"),
  variables_quanti = c("age", "revenu", "score"),
  fichier_sortie   = "Rapport_Exemple.docx",
  titre_rapport    = "Etude exemple"
)

# Avec un fichier Excel :
# generer_rapport(chemin_donnees = "enquete.xlsx", nom_feuille = "Donnees",
#                 variable_groupe = "commune", variables_cat = c("sexe"),
#                 variables_quanti = c("revenu"))

# Analyses ponctuelles
verifier_conditions(mtcars$mpg, mtcars$cyl)
executer_test(mtcars$mpg, mtcars$cyl)
```

