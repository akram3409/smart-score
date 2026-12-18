# =============================================================================
# SMART-SCORE — Tests de généricité (3 domaines, sans modifier le code source)
# Exécution depuis la racine du projet :  Rscript tests/test_genericite.R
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
echoue = function(expression) inherits(try(expression, silent = TRUE), "try-error")

# Vraie réponse d'un individu à la question d'un nœud (NA si valeur manquante)
vraie_reponse = function(arbre, id_noeud, individu) {
  split = lire_split(arbre, ligne_split(arbre, id_noeud))
  x = individu[[split$variable]]
  if (is.na(x)) return(NA_integer_)
  if (split$ncat == -1) as.integer(x < split$seuil)
  else if (split$ncat == 1) as.integer(x >= split$seuil)
  else as.integer(as.character(x) %in% split$gauche)
}

# Simule un individu qui répond au questionnaire jusqu'à la feuille
simuler = function(arbre, individu) {
  reponses = integer(0)
  repeat {
    p = naviguer_arbre(arbre, reponses)
    if (is.null(p$question)) return(p)
    reponses = c(reponses, vraie_reponse(arbre, p$noeud, individu))
  }
}

# Contrôles communs à toutes les bases
tester_base = function(data, cible) {
  donnees = preparer_donnees(importer_donnees(data), cible)$donnees
  m = construire_modele(donnees, cible)
  arbre = m$arbre
  verifier(!est_feuille(arbre, 1), sprintf("arbre avec questions (%d feuilles, règle %s)", sum(arbre$frame$var == "<leaf>"), m$regle))

  # L'arbre maximal, plus profond, met la navigation davantage à l'épreuve
  for (a in list(arbre, m$arbre_complet)) {
    individus = donnees %>% filter(if_all(everything(), ~ !is.na(.x))) %>% distinct() %>% slice_head(n = 300)
    noeuds = sapply(seq_len(nrow(individus)), function(i) simuler(a, individus[i, ])$noeud)
    proba_nav = a$frame$yval2[match(noeuds, rownames(a$frame)), 4:5]
    verifier(all(abs(proba_nav - predict(a, individus)) < 1e-8),
             sprintf("navigation identique à predict() (%d individus, %d questions max)", nrow(individus), questions_restantes(a)))
  }

  set.seed(1)
  troues = individus %>% mutate(across(-all_of(cible), ~ replace(.x, runif(n()) < 0.4, NA)))
  fins = sapply(seq_len(nrow(troues)), function(i) est_feuille(a, simuler(a, troues[i, ])$noeud))
  verifier(all(fins), "40 % de « Ne sait pas » : le questionnaire aboutit toujours")

  resume = resumer_noeuds(arbre, levels(donnees[[cible]])[2])
  verifier(abs(resume$score[1] - mean(donnees[[cible]] == levels(donnees[[cible]])[2])) < 1e-8,
           "le score de la racine est la proportion de la base")
  dessiner_arbre(arbre, levels(donnees[[cible]])[2], c(1, 2))
  verifier(questions_restantes(construire_modele(donnees, cible, max_questions = 1)$arbre) <= 1,
           "limite du nombre de questions respectée")
  invisible(arbre)
}


cat("\n### 1. CRÉDIT (BDD/) ###\n")
fichier_app = "BDD/App Credit_scoring_SMART_SCORE copie.csv"
credit = importer_donnees(fichier_app)
verifier(nrow(credit) == 500 && is.numeric(credit$Taux_endettement), "import CSV ';' + décimale ','")
arbre = tester_base(fichier_app, "Risque")
feuille = resumer_noeuds(arbre, "Oui") %>% filter(noeud == naviguer_arbre(arbre, c(1, 0))$noeud)
verifier(feuille$classe == "Oui" && feuille$n == 73 && round(feuille$score, 2) == 0.37, "exemple de la maquette : 37 %, 73 individus")

cat("\n### 2. MÉDICAL (MASS::Pima.tr) ###\n")
pima = tester_base(MASS::Pima.tr, "type")
rappels = prop.table(table(MASS::Pima.te$type, predict(pima, MASS::Pima.te, type = "class")), 1)
cat(sprintf("  Échantillon test : %.0f %% des « No » et %.0f %% des « Yes » bien classés\n", 100 * rappels[1, 1], 100 * rappels[2, 2]))

cat("\n### 3. SURVIE (datasets::Titanic, variables qualitatives) ###\n")
titanic = as.data.frame(Titanic) %>% slice(rep(row_number(), Freq)) %>% select(-Freq)
tester_base(titanic, "Survived")


cat("\n### 4. Bases difficiles ###\n")
fichier = tempfile(fileext = ".csv")
set.seed(1)
piege = data.frame(id = 1:200, nom = paste0("client", 1:200), vide = NA, `Âge du client` = round(runif(200, 18, 80), 1),
                   actif = rep(0:1, 100), check.names = FALSE)
piege$`Résilié` = ifelse(piege$`Âge du client` + rnorm(200, sd = 8) > 50, "Décidé", "Fidèle")
piege$`Résilié`[1:3] = NA
write.csv2(piege, fichier, row.names = FALSE, fileEncoding = "latin1", na = "")
lu = importer_donnees(fichier)
prepa = preparer_donnees(lu, "Résilié")
verifier(setequal(names(prepa$retirees), c("id", "nom", "vide")), "identifiant, texte libre et colonne vide retirés")
verifier(nrow(prepa$donnees) == 197 && is.numeric(prepa$donnees[[1]]), "encodage latin1, accents et cible manquante gérés")
verifier(is.factor(prepa$donnees$actif), "variable 0/1 traitée comme qualitative")
tester_base(fichier, "Résilié")
write.table(titanic, fichier, sep = "\t", row.names = FALSE)
verifier(identical(dim(importer_donnees(fichier)), dim(titanic)), "fichier tabulé")
verifier(echoue(preparer_donnees(iris, "Species")), "cible à 3 classes refusée")
writeLines("bonjour", fichier)
verifier(echoue(importer_donnees(fichier)), "fichier non CSV refusé")


cat("\n### 5. Interface (serveur Shiny simulé) ###\n")
testServer(serveur_smart_score(credit), {
  session$setInputs(cible = "Risque", classe = "Oui", limiter = FALSE, fixer_effectif = FALSE)
  session$setInputs(creer = 1)
  session$setInputs(oui = 1)
  session$setInputs(non = 1)
  verifier(is.null(parcours()$question) && grepl("37 %", output$chat$html), "questionnaire complet : score affiché")
  session$setInputs(retour = 1)
  verifier(length(reponses()) == 1 && !is.null(parcours()$question), "retour à la question précédente")
  session$setInputs(nsp = 1)
  verifier(is.null(parcours()$question), "« Ne sait pas » géré")
  session$setInputs(recommencer = 1)
  verifier(length(reponses()) == 0, "recommencer")
})

cat(sprintf("\n=== %d vérifications réussies ===\n", nb_ok))
