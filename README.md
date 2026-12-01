# SMART-SCORE — Scoring par questionnaire adaptatif

> Projet de Master 2 Statistique et Science des Données (parcours MIND-SIAD, Université de Montpellier)
> **Auteur :** Akram El Mahzoum — **Encadrant :** Maximilien Dossa

## Le problème métier

Pour évaluer un risque (crédit, maladie, départ d'un client…), on demande souvent **toutes** les
informations à chaque personne, même celles qui ne changeront rien à sa décision. Résultat : des
formulaires longs, des abandons et des données de moins bonne qualité.

**Question :** peut-on poser *moins de questions* sans dégrader la qualité de la prédiction ?

## Le principe

SMART-SCORE apprend un **arbre de décision** à partir d'un historique de cas connus, puis l'utilise comme
un **questionnaire qui s'adapte aux réponses** :

```
                 Incidents de paiement ?
                 /                     \
              non                       oui
         Risque faible            Taux d'endettement ≥ 41,7 % ?
         (1 question)              /                     \
                                 non                     oui
                           Risque modéré            Risque élevé (86 %)
```

Chaque personne ne répond qu'aux questions de **son** chemin. À la fin, l'outil affiche la décision, un
score (probabilité), le nombre de cas historiques similaires (fiabilité) et les règles qui expliquent le
résultat.

Points clés :

- **Générique** : fonctionne sur n'importe quelle base à cible binaire (oui/non), sans modifier le code.
- **Arbre « juste assez grand »** : élagage par la *règle du 1-SE* (on garde l'arbre le plus simple dont
  la performance est statistiquement équivalente au meilleur).
- **Réponses manquantes** : si la personne ne sait pas répondre, l'outil utilise des questions de
  substitution (splits suppléants), comme le fait `rpart`.
- **Confort d'usage** : informations déjà connues préremplies, indicateur de progression, limite du
  nombre de questions, retour arrière (`R`), surlignage du chemin sur le graphique de l'arbre.

## Arborescence

```
smart-score/
├── smart_score.R            # fonction clé en main smart_score()
├── navigation.R             # questionnaire : est_feuille(), naviguer_arbre()
├── R/
│   ├── import_audit.R       # import CSV/data.frame, audit, préparation (dplyr)
│   └── modele_arbre.R       # arbre rpart (cp = 0) + élagage 1-SE
├── tests/
│   └── test_genericite.R    # tests sur 3 domaines (crédit, médical, Titanic)
├── notice_utilisateur.Rmd   # notice / rapport (source)
├── notice_utilisateur.html  # notice compilée
├── BDD/                     # base de crédit (apprentissage + client test)
└── Projet_M2_SIAD_SmartScore copie.pdf   # cahier des charges
```

## Installation

R ≥ 4.0, puis :

```r
install.packages(c("rpart", "rpart.plot", "dplyr", "rmarkdown"))
```

## Exemple en 5 lignes

```r
source("smart_score.R")
res = smart_score("BDD/App Credit_scoring_SMART_SCORE copie.csv", cible = "Risque",
                  client_data = list(Incidents_paiement = "oui"),  # infos déjà connues
                  max_questions = 3)                               # au plus 3 questions
res$classe; res$score; res$regles
```

Les questions restantes sont posées dans la console (`1` = Oui, `0` = Non, `NA` = Ne sait pas,
`R` = Retour). Dans RStudio, l'arbre se met à jour à chaque réponse dans l'onglet *Plots*.

## Vérifier et documenter

```bash
Rscript tests/test_genericite.R                       # 17 vérifications sur 3 domaines
Rscript -e 'rmarkdown::render("notice_utilisateur.Rmd")'
```

Les tests vérifient notamment que le parcours du questionnaire donne **exactement** les mêmes
probabilités que `predict()` de `rpart`, y compris avec 30 % de réponses manquantes.
