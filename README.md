# SMART-SCORE — Scoring par questionnaire adaptatif

> Projet de Master 2 Statistique et Science des Données (parcours MIND-SIAD, Université de Montpellier)
> **Auteur :** Akram El Mahzoum — **Encadrant :** Maximilien Dossa

Pour évaluer un risque (crédit, maladie, départ d'un client…), on demande souvent **toutes** les
informations à chaque personne, même celles qui ne changeront rien à la décision.
SMART-SCORE apprend un **arbre de décision** sur un historique de cas connus, puis le transforme en
**questionnaire** : chacun ne répond qu'aux questions de son propre chemin.

![Aperçu de l'application](apercu.jpg)

## Lancer l'application

```r
install.packages(c("shiny", "rpart", "rpart.plot", "dplyr"))   # une seule fois

source("smart_score.R")
smart_score()                  # puis importer un CSV dans l'interface
smart_score("ma_base.csv")     # ou ouvrir directement un CSV ou un data.frame
```

Pour la démonstration sur la base de crédit : ouvrir `app.R` dans RStudio et cliquer sur **Run App**.

## Points clés

- **Générique** : toute base CSV contenant une cible à deux classes, sans modifier le code. Séparateur,
  décimale et encodage sont détectés ; identifiants, textes libres et colonnes vides sont écartés.
- **Arbre « juste assez grand »** : élagage par la *règle du 1-SE* (l'arbre le plus simple dont l'erreur
  est équivalente à la meilleure), donc peu de questions.
- **Cible déséquilibrée** : les deux classes ont le même poids à l'apprentissage. Une feuille est donc
  classée « Oui » dès que les « Oui » y sont plus fréquents que dans la base. Exemple ci-dessus : 37 % de
  risque, contre 21 % en moyenne. La moyenne est affichée à côté du score.
- **« Ne sait pas »** : la réponse est estimée à partir de ce qui est déjà connu (splits suppléants de
  `rpart`), sinon on suit la branche la plus fréquente.
- **Pas de question redondante**, retour en arrière, chemin surligné sur l'arbre.

## Organisation

```
smart_score.R      fonction smart_score() : lance l'application
app.R              démonstration sur la base de crédit
R/donnees.R        import, préparation et audit
R/arbre.R          apprentissage, élagage 1-SE, dessin de l'arbre
R/navigation.R     parcours de l'arbre à partir des réponses
R/interface.R      interface Shiny
tests/             tests sur 3 domaines et bases difficiles
notice_utilisateur.Rmd / .html   méthode et mode d'emploi
BDD/               base de crédit
```

## Tests

```bash
Rscript tests/test_genericite.R
```

Ils vérifient notamment que le questionnaire aboutit **exactement** aux mêmes probabilités que
`predict()` de `rpart` quand toutes les réponses sont connues.
