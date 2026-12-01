# =============================================================================
# SMART-SCORE — Tests de généricité (3 domaines, sans modifier le code source)
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
# Exécution depuis la racine du projet :  Rscript tests/test_genericite.R
# Les profils clients sont préremplis : aucun appel bloquant à readline().
# =============================================================================

if (!file.exists("smart_score.R")) setwd("..")
suppressPackageStartupMessages(source("smart_score.R", encoding = "UTF-8"))
pdf(NULL) # pas de fenêtre graphique pendant les tests

nb_ok = 0
verifier = function(condition, message) {
  if (!isTRUE(condition)) stop("ÉCHEC : ", message)
  nb_ok <<- nb_ok + 1
  cat("  [OK]", message, "\n")
}

# Exécute smart_score() en silence (la sortie console est capturée)
smart_score_silencieux = function(...) {
  res = NULL
  sortie = capture.output(res <- smart_score(..., afficher_arbre = FALSE, visualiser = FALSE))
  res$sortie = sortie
  res
}

# Cohérence de la navigation avec predict() de rpart sur une base de test :
# chaque individu est passé comme profil prérempli à naviguer_arbre().
coherence_predict = function(arbre, test) {
  proba_rpart = predict(arbre, newdata = test, type = "prob")
  proba_nav = t(sapply(seq_len(nrow(test)), function(i) {
    capture.output(r <- naviguer_arbre(arbre, client_data = test[i, , drop = FALSE], visualiser = FALSE))
    r$probabilites
  }))
  rowSums(abs(proba_nav - proba_rpart)) < 1e-8
}


# -----------------------------------------------------------------------------
# 1. CRÉDIT : fichiers du dossier BDD/
# -----------------------------------------------------------------------------
cat("\n### 1. Domaine CRÉDIT (BDD/) ###\n")
fichier_app = "BDD/App Credit_scoring_SMART_SCORE copie.csv"
fichier_test = "BDD/Test Credit_scoring_SMART_SCORE copie.csv"

credit = smart_score_silencieux(fichier_app, cible = "Risque", client_data = fichier_test)
verifier(nrow(credit$donnees) == 500, "import CSV ';' + décimale ',' : 500 individus")
verifier(is.numeric(credit$donnees$Taux_endettement), "Taux_endettement lu en numérique (décimale ',')")
verifier(credit$classe %in% c("Non", "Oui"), paste("classe prédite pour le client test :", credit$classe))
verifier(abs(sum(credit$probabilites) - 1) < 1e-8, "les probabilités somment à 1")
verifier(length(credit$regles) == length(credit$chemin) - 1, "une règle activée par nœud franchi")
cat("  Règles activées :", paste(credit$regles, collapse = " ; "), "\n")

# Arrêt anticipé dès la première question
credit_stop = smart_score_silencieux(fichier_app, cible = "Risque", max_questions = 0)
verifier(credit_stop$arret_anticipe && credit_stop$effectif == 500,
         "max_questions = 0 : arrêt à la racine (classe majoritaire)")

# Cohérence navigation / predict() sur toute la base d'apprentissage
ok = coherence_predict(credit$modele, credit$donnees)
verifier(all(ok), sprintf("navigation identique à predict() sur %d individus", length(ok)))

# Base dégradée : 10 % de valeurs manquantes injectées avec dplyr
set.seed(1)
credit_na = importer_donnees(fichier_app) %>%
  mutate(across(-Risque, ~ ifelse(runif(n()) < 0.10, NA, .x)))
credit_na = credit_na %>% mutate(across(where(is.character), as.factor))
res_na = smart_score_silencieux(credit_na, cible = "Risque")
verifier(!is.null(res_na$classe), "pipeline robuste à 10 % de valeurs manquantes")

# Profil client avec saisies erronées : texte dans une variable numérique, modalité inconnue
res_err = smart_score_silencieux(fichier_app, cible = "Risque",
                                 client_data = list(Taux_endettement = "beaucoup",
                                                    Incidents_paiement = "peut-etre",
                                                    Duree_mois = "36"))
verifier(any(grepl("Modalité inconnue", res_err$sortie)) && any(grepl("non numérique", res_err$sortie)),
         "valeurs erronées et modalités nouvelles converties en NA (sans arrêt brutal)")


# -----------------------------------------------------------------------------
# 2. MÉDICAL : diabète des Indiennes Pima (MASS::Pima.tr / Pima.te)
# -----------------------------------------------------------------------------
cat("\n### 2. Domaine MÉDICAL (MASS::Pima.tr / Pima.te) ###\n")
pima_te = MASS::Pima.te

# Patiente de test dont on ne connaît que certaines mesures
patiente = pima_te[1, ] %>% mutate(bmi = NA, ped = NA)
pima = smart_score_silencieux(MASS::Pima.tr, cible = "type", client_data = patiente)
verifier(pima$classe %in% levels(MASS::Pima.tr$type), paste("classe prédite pour la patiente :", pima$classe))

ok = coherence_predict(pima$modele, pima_te)
verifier(all(ok), sprintf("navigation identique à predict() sur Pima.te (%d individus)", length(ok)))

# Même contrôle avec 30 % de réponses manquantes : valide la logique des splits suppléants
set.seed(2)
pima_te_na = pima_te %>% mutate(across(-type, ~ ifelse(runif(n()) < 0.30, NA, .x)))
ok = coherence_predict(pima$modele, pima_te_na)
verifier(all(ok), "suppléants / branche majoritaire identiques à predict() avec 30 % de NA")

pred = predict(pima$modele, pima_te, type = "class")
taux = mean(pred == pima_te$type)
cat(sprintf("  Taux de bonnes prédictions sur Pima.te : %.1f %%\n", 100 * taux))
verifier(taux > 0.65, "performance sur données de test supérieure à 65 %")


# -----------------------------------------------------------------------------
# 3. AUTRE CLASSIFICATION BINAIRE : survie des passagers du Titanic (datasets)
#    Variables uniquement catégorielles : teste les splits qualitatifs (csplit)
# -----------------------------------------------------------------------------
cat("\n### 3. Domaine SURVIE / ATTRITION (datasets::Titanic) ###\n")
titanic = as.data.frame(Titanic) %>%
  filter(Freq > 0) %>%
  slice(rep(row_number(), Freq)) %>%   # une ligne par passager
  select(-Freq)

passager = list(Class = "3rd", Sex = "Female", Age = NA)
tita = smart_score_silencieux(titanic, cible = "Survived", client_data = passager)
verifier(nrow(tita$donnees) == 2201, "table de contingence dépliée : 2201 passagers")
verifier(tita$classe %in% c("No", "Yes"), paste("classe prédite pour le passager :", tita$classe))
cat("  Règles activées :", paste(tita$regles, collapse = " ; "), "\n")

ok = coherence_predict(tita$modele, titanic %>% distinct())
verifier(all(ok), "navigation identique à predict() sur tous les profils distincts")

# Modalité nouvelle ("Crew2") : traitée comme manquante -> suppléants / branche majoritaire
tita_new = smart_score_silencieux(titanic, cible = "Survived",
                                  client_data = list(Class = "Crew2", Sex = "Male", Age = "Adult"))
verifier(any(grepl("Modalité inconnue", tita_new$sortie)), "modalité nouvelle détectée")


cat(sprintf("\n=== %d vérifications réussies sur 3 domaines ===\n", nb_ok))
