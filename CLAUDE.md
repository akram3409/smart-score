# CLAUDE.md — Projet SMART-SCORE

Projet universitaire individuel de **Master 2 Statistique et Science des Données (parcours MIND-SIAD, Université de Montpellier)**.
Auteur : **Akram El Mahzoum** — Encadrant : **Maximilien Dossa**.

Objectif : une fonction R **générique** qui, à partir d'une base d'apprentissage à cible binaire, entraîne un arbre de
classification (`rpart`), l'élague par la règle du 1-SE, puis le transforme en **questionnaire adaptatif** : seules les
variables rencontrées sur le chemin de l'individu sont demandées. Référence fonctionnelle : `Projet_M2_SIAD_SmartScore copie.pdf`.

## Style de code R (obligatoire)

- Utiliser **systématiquement `=`** pour toutes les affectations (jamais `<-`).
- Utiliser **`dplyr`** pour la préparation, le nettoyage et la manipulation des données.
- Code naturel, clair, modulaire et commenté en français, niveau étudiant M2 rigoureux.
  Pas de sur-ingénierie : pas de classes R6/S4, pas de méta-programmation inutile.
- **Généricité** : aucune variable, modalité ou règle codée en dur pour un jeu de données particulier.

## Architecture

Application **Shiny** uniquement (plus de questionnaire en console). Projet de portfolio, pour des entretiens :
privilégier la simplicité.

- `smart_score.R` : `smart_score(data = NULL)` charge les modules et lance l'application. `app.R` : démonstration crédit.
- `R/donnees.R` : import CSV / data.frame, préparation `dplyr`, audit.
- `R/arbre.R` : arbre `cp = 0` à classes équilibrées (`prior` 0.5 / 0.5), élagage 1-SE, dessin du chemin.
- `R/navigation.R` : `est_feuille()`, `naviguer_arbre(arbre, reponses)`, fonctions pures. Conserver la logique de
  l'auteur (`ncat`, `csplit`, suppléants, repli sur la branche majoritaire).
- `R/interface.R` : interface et serveur Shiny ; seul fichier qui dépend de Shiny.
- `tests/test_genericite.R` : à relancer après chaque modification.
- `notice_utilisateur.Rmd` → `.html` : notice, tricotage non interactif.
- Maquette de référence : `Template_shiny/` (couleur principale `#5B2A86`, chemin `#D7C6E6`).
- Questions toujours en Oui / Non / Ne sait pas ; le score est la proportion observée dans la feuille, affichée
  avec la moyenne de la base.
- Compilation HTML hors RStudio : `RSTUDIO_PANDOC=/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64`.

## Git

- Ne **jamais** ajouter de mention d'assistant IA (`Co-Authored-By`, « Generated with … ») dans les messages de commit.
- Remote : `https://github.com/akram3409/smart-score.git`, branche `main`.
