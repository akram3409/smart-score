# =============================================================================
# SMART-SCORE — Navigation dans l'arbre (questionnaire adaptatif)
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
# Cœur écrit par l'auteur : est_feuille() et naviguer_arbre().
# Ajouts ciblés : compteur de questions, arrêt anticipé (max_questions),
# retour arrière (touche R), visualisation progressive du chemin,
# restitution finale enrichie (libellé de classe, probabilités, règles).
# =============================================================================


est_feuille = function(arbre, id_noeud){
  id_str = as.character(id_noeud)
  if (id_noeud %in% rownames(arbre$frame)){
    vars = as.character(arbre$frame[id_str,"var"])
    return(vars=="<leaf>")}
  else{stop("l'identifiant n'est pas conforme à l'arbre")}
}


# -----------------------------------------------------------------------------
# Fonctions utilitaires (ajouts)
# -----------------------------------------------------------------------------

# Lecture clavier : en session non interactive (Rscript, tricotage .Rmd),
# readline() renvoie "" immédiatement ; on répond alors "NA" pour ne jamais bloquer.
lire_saisie = function(message) {
  if (interactive()) {
    readline(message)
  } else {
    cat(message, "NA (session non interactive)\n")
    "NA"
  }
}

# Libellé lisible de la règle activée au nœud, selon la branche suivie
libelle_regle = function(arbre, var_noeud, ncat, index, gauche) {
  seuil = format(signif(index, 6))
  if (ncat == -1) {
    if (gauche) paste(var_noeud, "<", seuil) else paste(var_noeud, ">=", seuil)
  } else if (ncat == 1) {
    if (gauche) paste(var_noeud, ">=", seuil) else paste(var_noeud, "<", seuil)
  } else {
    ligne_csplit = arbre$csplit[index, ]
    niveaux = attr(arbre, "xlevels")[[var_noeud]]
    modalites = niveaux[ligne_csplit == if (gauche) 1 else 3]
    paste0(var_noeud, " dans {", paste(modalites, collapse = ", "), "}")
  }
}

# Dessin de l'arbre en surlignant les nœuds déjà parcourus (onglet Plots de RStudio)
afficher_chemin = function(arbre, chemin, titre = "SMART-SCORE : chemin parcouru") {
  if (!requireNamespace("rpart.plot", quietly = TRUE)) return(invisible(NULL))
  noeuds = as.numeric(rownames(arbre$frame))
  couleurs = ifelse(noeuds %in% chemin, "#9ecae1", "white")   # bleu : nœuds visités
  couleurs[noeuds == tail(chemin, 1)] = "#fdae6b"                # orange : nœud courant
  tryCatch(
    rpart.plot::rpart.plot(arbre, box.col = couleurs, extra = 104, roundint = FALSE,
                           shadow.col = 0, main = titre),
    error = function(e) cat("(Graphique non affiché :", conditionMessage(e), ")\n")
  )
  invisible(NULL)
}


# -----------------------------------------------------------------------------
# Questionnaire adaptatif
# -----------------------------------------------------------------------------
# arbre         : objet rpart (method = "class")
# client_data   : data.frame / liste des valeurs déjà connues (préremplissage)
# max_questions : nombre maximal de questions posées au clavier (NULL = illimité)
# visualiser    : mise à jour du graphique rpart.plot à chaque étape
naviguer_arbre = function(arbre, client_data = NULL, max_questions = NULL, visualiser = interactive()) {
  id_courant = 1 # Nœud racine
  nb_questions = 0        # compteur de questions posées au clavier
  historique = list()     # nœuds franchis : noeud, règle, source de la réponse, question posée ?
  arret_anticipe = FALSE
  if (visualiser) afficher_chemin(arbre, id_courant)

  while (!est_feuille(arbre, id_courant)) {

    var_noeud = as.character(arbre$frame[as.character(id_courant), "var"]) # nom de la variable du noeud
    n_noeud = arbre$frame[as.character(id_courant), "n"] # nombre d'observations qui rentrent dans le noeud
    # numero de la ligne dans arbre$splits.
    # Correctif : la recherche initiale (variable + count == n_noeud) échoue dès que la base
    # d'apprentissage contient des NA (count = nb d'observations NON manquantes < n).
    # On reprend l'indexation de rpart (labels.rpart) : chaque nœud interne occupe
    # 1 ligne (split principal) + ncompete + nsurrogate lignes, dans l'ordre de frame.
    debut_splits = cumsum(c(1, arbre$frame$ncompete + arbre$frame$nsurrogate + (arbre$frame$var != "<leaf>")))
    idx_split = debut_splits[match(as.character(id_courant), rownames(arbre$frame))]
    ncat = arbre$splits[idx_split, "ncat"] # type de la variable (quanti à droite, gauche, quali)
    index = arbre$splits[idx_split, "index"] # seuil

    # Variable qui stockera 1 (gauche), 0 (droite) ou NA (refus de répondre)
    valeur = NA_integer_
    retour = FALSE              # TRUE si l'utilisateur tape R
    question_posee = FALSE      # TRUE si la question a été posée au clavier
    source_reponse = "profil"   # origine de la réponse (pour les règles activées)

    # ================================================
    # Partie où la banque de données renseigne la valeur
    # ================================================
    if (!is.null(client_data[[var_noeud]]) && var_noeud %in% names(client_data) && !is.na(client_data[[var_noeud]][1]) && client_data[[var_noeud]][1] != "") {
      if (ncat == -1) {
        # On stocke 1 ou 0 dans 'valeur' au lieu de modifier id_courant tout de suite
        valeur = as.integer(client_data[[var_noeud]][1] < index)
      }
      else if (ncat == 1) {
        # Idem
        valeur = as.integer(client_data[[var_noeud]][1] >= index)
      }
      else {
        ligne_csplit = arbre$csplit[index, ]
        niveaux = attr(arbre, "xlevels")[[var_noeud]]
        modalites_gauche = niveaux[ligne_csplit == 1]
        # Idem
        valeur = as.integer(client_data[[var_noeud]][1] %in% modalites_gauche)
      }
    }

    # ================================================
    # Partie où on doit renseigner la valeur du client
    # ================================================
    else {
      # Arrêt anticipé : quota de questions atteint -> on s'arrête sur le nœud courant
      if (!is.null(max_questions) && nb_questions >= max_questions) {
        arret_anticipe = TRUE
        break
      }
      nb_questions = nb_questions + 1
      question_posee = TRUE
      source_reponse = "réponse"
      # Indicateur de progression
      prefixe = if (is.null(max_questions)) sprintf("[Question %d] ", nb_questions) else sprintf("[Question %d / max %d] ", nb_questions, max_questions)

      repeat {
        if (ncat == -1) {

          saisie = trimws(lire_saisie(paste0(prefixe, sprintf("Est-ce que %s < %s ? (1: Oui, 0: Non, NA: Ne sait pas, R: Retour) : ", var_noeud, index))))
        }
        else if (ncat == 1) {

          saisie = trimws(lire_saisie(paste0(prefixe, sprintf("Est-ce que %s >= %s ? (1: Oui, 0: Non, NA: Ne sait pas, R: Retour) : ", var_noeud, index))))
        }
        else {
          ligne_csplit = arbre$csplit[index, ]
          niveaux = attr(arbre, "xlevels")[[var_noeud]]
          modalites_gauche = paste(niveaux[ligne_csplit == 1], collapse = ", ")

          saisie = trimws(lire_saisie(paste0(prefixe, sprintf("Est-ce que %s est dans (%s) ? (1: Oui, 0: Non, NA: Ne sait pas, R: Retour) : ", var_noeud, modalites_gauche))))
        }

        # Retour en arrière demandé
        if (toupper(saisie) == "R") {
          retour = TRUE
          break
        }

        # Si le client répond NA (peu importe la casse), on sort du repeat avec valeur = NA
        if (toupper(saisie) == "NA") {
          valeur = NA_integer_
          break
        }

        valeur = suppressWarnings(as.integer(saisie))
        if (!(valeur %in% c(0, 1))) {

          cat("Erreur, veuillez entrer une valeur numérique valide (1, 0, NA ou R)\n")
        }
        else {
          break # On garde 'valeur' (0 ou 1) et on sort simplement du repeat
        }
      }
    }

    # ================================================
    # Retour en arrière : on revient à la dernière question posée au clavier
    # (les nœuds préremplis entre-temps sont recalculés automatiquement)
    # ================================================
    if (retour) {
      nb_questions = nb_questions - 1 # la question courante est annulée
      idx_questions = which(vapply(historique, function(h) h$question, logical(1)))
      if (length(idx_questions) == 0) {
        cat("-> Aucune question précédente : retour impossible.\n")
        next
      }
      derniere = max(idx_questions)
      id_courant = historique[[derniere]]$noeud
      historique = historique[seq_len(derniere - 1)]
      nb_questions = nb_questions - 1 # cette question va être reposée
      cat("-> Retour à la question précédente.\n")
      if (visualiser) afficher_chemin(arbre, c(vapply(historique, function(h) h$noeud, numeric(1)), id_courant))
      next
    }

    # ================================================
    # Gestion des splits suppléants si valeur est NA
    # ================================================
    if (is.na(valeur)) {
      ncompete = arbre$frame[as.character(id_courant), "ncompete"]
      nsurrogate = arbre$frame[as.character(id_courant), "nsurrogate"]

      if (nsurrogate > 0) {
        cat("-> Donnée manquante, recherche via les splits suppléants...\n")

        for (k in 1:nsurrogate) {
          # Les suppléants sont situés juste après le split principal et les ncompete concurrents
          idx_surr = idx_split + ncompete + k
          var_surr = rownames(arbre$splits)[idx_surr]
          ncat_surr = arbre$splits[idx_surr, "ncat"]
          index_surr = arbre$splits[idx_surr, "index"]

          # 1. On regarde d'abord si le suppléant est dans client_data
          if (!is.null(client_data[[var_surr]]) && var_surr %in% names(client_data) && !is.na(client_data[[var_surr]][1])) {
            if (ncat_surr == -1) {
              valeur = as.integer(client_data[[var_surr]][1] < index_surr)
            } else if (ncat_surr == 1) {
              valeur = as.integer(client_data[[var_surr]][1] >= index_surr)
            } else {
              ligne_csplit = arbre$csplit[index_surr, ]
              niveaux = attr(arbre, "xlevels")[[var_surr]]
              modalites_gauche = niveaux[ligne_csplit == 1]
              valeur = as.integer(client_data[[var_surr]][1] %in% modalites_gauche)
            }
          }
          # 2. Sinon on pose la question du suppléant en console
          else {
            repeat {
              if (ncat_surr == -1) {
                saisie = trimws(lire_saisie(sprintf("[Suppléant %d/%d] Est-ce que %s < %s ? (1: Oui, 0: Non, NA: Ne sait pas) : ", k, nsurrogate, var_surr, index_surr)))
              } else if (ncat_surr == 1) {
                saisie = trimws(lire_saisie(sprintf("[Suppléant %d/%d] Est-ce que %s >= %s ? (1: Oui, 0: Non, NA: Ne sait pas) : ", k, nsurrogate, var_surr, index_surr)))
              } else {
                ligne_csplit = arbre$csplit[index_surr, ]
                niveaux = attr(arbre, "xlevels")[[var_surr]]
                modalites_gauche = paste(niveaux[ligne_csplit == 1], collapse = ", ")
                saisie = trimws(lire_saisie(sprintf("[Suppléant %d/%d] Est-ce que %s est dans (%s) ? (1: Oui, 0: Non, NA: Ne sait pas) : ", k, nsurrogate, var_surr, modalites_gauche)))
              }

              if (toupper(saisie) == "NA") {
                valeur = NA_integer_
                break
              }

              valeur = suppressWarnings(as.integer(saisie))
              if (!(valeur %in% c(0, 1))) {
                cat("Erreur, veuillez entrer une valeur numérique valide (1, 0 ou NA)\n")
              } else {
                break
              }
            }
          }

          # Si ce suppléant a donné 0 ou 1, on arrête de chercher
          if (!is.na(valeur)) {
            cat("-> Split résolu grâce au suppléant :", var_surr, "\n")
            source_reponse = paste("suppléant", var_surr)
            break
          }
        }
      }

      # Règle de repli rpart si tous les suppléants sont NA (branche majoritaire)
      if (is.na(valeur)) {
        n_gauche = arbre$frame[as.character(2 * id_courant), "n"]
        n_droite = arbre$frame[as.character(2 * id_courant + 1), "n"]
        valeur = as.integer(n_gauche >= n_droite)
        cat("-> Aucun suppléant disponible, orientation vers la branche majoritaire.\n")
        source_reponse = "branche majoritaire"
      }
    }

    # Mémorisation de l'étape (règle activée) avant le déplacement
    historique[[length(historique) + 1]] = list(
      noeud = id_courant,
      regle = libelle_regle(arbre, var_noeud, ncat, index, gauche = (valeur == 1)),
      source = source_reponse,
      question = question_posee
    )

    # Déplacement unique dans l'arbre une fois 'valeur' (0 ou 1) connue
    if (valeur == 1) {
      id_courant = 2 * id_courant
    } else {
      id_courant = 2 * id_courant + 1
    }
    if (visualiser) afficher_chemin(arbre, c(vapply(historique, function(h) h$noeud, numeric(1)), id_courant))
  }

  # Restitution au niveau du nœud final (feuille terminale ou nœud d'arrêt anticipé) :
  ligne_feuille = arbre$frame[as.character(id_courant), ]
  niveaux_cible = attr(arbre, "ylevels")
  k = length(niveaux_cible)
  classe_predite = niveaux_cible[ligne_feuille$yval]
  # yval2 = [classe, effectifs par classe, probabilités par classe, part du nœud]
  probabilites = arbre$frame$yval2[match(as.character(id_courant), rownames(arbre$frame)), (k + 2):(2 * k + 1)]
  names(probabilites) = niveaux_cible
  score = unname(probabilites[classe_predite])
  effectif_feuille = ligne_feuille$n
  chemin = c(vapply(historique, function(h) h$noeud, numeric(1)), id_courant)
  regles = vapply(historique, function(h) sprintf("%s  [%s]", h$regle, h$source), character(1))

  cat("\n=========================================\n")
  cat("RÉSULTAT DU SMART-SCORE\n")
  if (arret_anticipe) cat(sprintf("(Arrêt anticipé : %d question(s) maximum atteint, nœud interne %d)\n", max_questions, id_courant))
  cat("Classe prédite :", classe_predite, "\n")
  cat(sprintf("Score (probabilité de la classe prédite) : %.1f %%\n", 100 * score))
  cat("Probabilités :", paste(sprintf("%s = %.1f %%", niveaux_cible, 100 * probabilites), collapse = " | "), "\n")
  cat("Effectif du nœud (indice de fiabilité) :", effectif_feuille, "individus\n")
  cat("Questions posées au clavier :", nb_questions, "\n")
  cat("Règles activées :\n")
  if (length(regles) == 0) cat("  (aucune : l'arbre est réduit à sa racine)\n") else cat(paste0("  ", seq_along(regles), ". ", regles), sep = "\n")
  cat("=========================================\n")
  if (visualiser) afficher_chemin(arbre, chemin, titre = paste("SMART-SCORE : classe prédite =", classe_predite))

  return(list(noeud = id_courant, classe = classe_predite, score = score,
              probabilites = probabilites, n = effectif_feuille,
              chemin = chemin, regles = regles, nb_questions = nb_questions,
              arret_anticipe = arret_anticipe))
}
