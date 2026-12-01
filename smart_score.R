# =============================================================================
# SMART-SCORE — Fonction chapeau clé en main
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# Encadrant : Maximilien Dossa
# =============================================================================
# Utilisation :
#   source("smart_score.R")
#   res = smart_score("BDD/App Credit_scoring_SMART_SCORE copie.csv", cible = "Risque")
# =============================================================================

library(dplyr)
library(rpart)
library(rpart.plot)

# Chargement des modules (chemins relatifs au dossier de ce fichier)
dossier_smart_score = tryCatch(dirname(sys.frame(1)$ofile), error = function(e) ".")
if (is.null(dossier_smart_score) || !file.exists(file.path(dossier_smart_score, "navigation.R"))) dossier_smart_score = "."
source(file.path(dossier_smart_score, "R", "import_audit.R"), encoding = "UTF-8")
source(file.path(dossier_smart_score, "R", "modele_arbre.R"), encoding = "UTF-8")
source(file.path(dossier_smart_score, "navigation.R"), encoding = "UTF-8")


# -----------------------------------------------------------------------------
# smart_score()
# -----------------------------------------------------------------------------
# data          : chemin CSV ou data.frame d'apprentissage
# cible         : nom de la variable cible binaire
# client_data   : profil à scorer (chemin CSV, data.frame ou liste) ; NULL = tout demander
# max_questions : nombre maximal de questions posées (NULL = jusqu'à la feuille)
# afficher_arbre: dessine l'arbre élagué avant le questionnaire
# visualiser    : surligne le chemin parcouru à chaque étape (onglet Plots)
# audit         : affiche l'audit des données
# seed          : graine de la validation croisée
# ...           : paramètres de l'arbre (minsplit, minbucket, maxdepth, xval...)
smart_score = function(data, cible, client_data = NULL, max_questions = NULL,
                       afficher_arbre = TRUE, visualiser = interactive(),
                       audit = TRUE, seed = 123, ...) {

  # 1. Import + audit + préparation
  brutes = importer_donnees(data)
  rapport_audit = auditer_donnees(brutes, cible, afficher = audit)
  donnees = preparer_donnees(brutes, cible)

  # 2. Arbre maximal (cp = 0) puis élagage 1-SE
  modele = construire_modele(donnees, cible, seed = seed, ...)
  arbre = modele$arbre

  # 3. Affichage de l'arbre retenu
  if (afficher_arbre) {
    rpart.plot(arbre, extra = 104, roundint = FALSE, box.palette = "BuOr",
               main = paste("SMART-SCORE : arbre élagué (1-SE) — cible", cible))
  }

  # 4. Questionnaire adaptatif
  client = preparer_client(client_data, donnees, cible)
  if (!is.null(client)) {
    connues = names(client)[!is.na(unlist(client[1, ]))]
    cat("Variables préremplies :", if (length(connues) > 0) paste(connues, collapse = ", ") else "aucune", "\n\n")
  }
  resultat = naviguer_arbre(arbre, client_data = client,
                            max_questions = max_questions, visualiser = visualiser)

  # 5. Sortie structurée (réutilisable par une interface Shiny)
  invisible(list(
    modele = arbre,
    arbre_complet = modele$arbre_complet,
    cp_retenu = modele$cp_retenu,
    regle_elagage = modele$regle,
    audit = rapport_audit,
    donnees = donnees,
    client = client,
    chemin = resultat$chemin,
    regles = resultat$regles,
    classe = resultat$classe,
    score = resultat$score,
    probabilites = resultat$probabilites,
    effectif = resultat$n,
    nb_questions = resultat$nb_questions,
    arret_anticipe = resultat$arret_anticipe
  ))
}
