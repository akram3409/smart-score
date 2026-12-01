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

## Protection de `navigation.R`

- `navigation.R` a été écrit par l'auteur. Conserver **au maximum à l'identique** la logique et la structure de
  `est_feuille()` et `naviguer_arbre()` (navigation quanti `ncat == -1` / `1`, quali via `csplit`, préremplissage
  `client_data`, gestion du refus `NA` par splits suppléants `nsurrogate`, repli sur la branche majoritaire).
- N'y faire que des **ajouts ciblés et indispensables** (compteur de questions, arrêt anticipé `max_questions`,
  retour arrière `R`, visualisation progressive, restitution enrichie).

## Architecture

- Moteur R exécutable (fichiers `.R` chargés par `source()`), strictement séparé de la documentation (`.Rmd`) :
  - `R/import_audit.R` : import CSV / data.frame, audit console, préparation `dplyr`.
  - `R/modele_arbre.R` : arbre maximal `cp = 0` + élagage par la règle du 1-SE.
  - `navigation.R` : questionnaire adaptatif (`est_feuille()`, `naviguer_arbre()`).
  - `smart_score.R` : fonction chapeau `smart_score()` (charge les trois fichiers ci-dessus).
  - `tests/test_genericite.R` : tests sur 3 domaines (crédit, médical, autre).
  - `notice_utilisateur.Rmd` → `notice_utilisateur.html` : notice / rapport.
- Les fonctions doivent rester réutilisables par une future **interface R Shiny** (fonctions pures qui renvoient des
  listes ; l'interaction console est isolée dans `naviguer_arbre()`).
- Le tricotage du `.Rmd` doit rester 100 % non interactif (profils `client_data` préremplis).
- Compilation HTML hors RStudio : `RSTUDIO_PANDOC=/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64`.

## Git

- Ne **jamais** ajouter de mention d'assistant IA (`Co-Authored-By`, « Generated with … ») dans les messages de commit.
- Remote : `https://github.com/akram3409/smart-score.git`, branche `main`.
