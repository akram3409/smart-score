# =============================================================================
# SMART-SCORE — Navigation dans l'arbre (questionnaire adaptatif)
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
#   - est_feuille()    : le nœud est-il terminal ?
#   - lire_split()     : variable, sens et seuil (ou modalités) d'une coupure
#   - libelle_question(): question Oui / Non associée à une coupure
#   - naviguer_arbre() : rejoue les réponses et renvoie le nœud atteint
#
# naviguer_arbre() ne dialogue pas avec l'utilisateur : elle reçoit la liste des
# réponses déjà données et renvoie la question suivante. Le retour en arrière
# consiste donc simplement à retirer la dernière réponse.
# =============================================================================


est_feuille = function(arbre, id_noeud){
  id_str = as.character(id_noeud)
  if (id_str %in% rownames(arbre$frame)){
    vars = as.character(arbre$frame[id_str,"var"])
    return(vars=="<leaf>")}
  else{stop("l'identifiant n'est pas conforme à l'arbre")}
}


# -----------------------------------------------------------------------------
# Lecture d'une ligne de arbre$splits
# -----------------------------------------------------------------------------
# ncat = -1 : « variable < seuil » mène à gauche
# ncat =  1 : « variable >= seuil » mène à gauche
# ncat >= 2 : variable qualitative, modalités lues dans csplit (1 = gauche, 3 = droite)
lire_split = function(arbre, idx_split) {
  variable = rownames(arbre$splits)[idx_split]
  ncat = arbre$splits[idx_split, "ncat"]
  index = arbre$splits[idx_split, "index"]
  split = list(variable = variable, ncat = ncat, seuil = index)
  if (abs(ncat) != 1) {
    niveaux = attr(arbre, "xlevels")[[variable]]
    ligne_csplit = arbre$csplit[index, seq_along(niveaux)]
    split$gauche = niveaux[ligne_csplit == 1]
    split$droite = niveaux[ligne_csplit == 3]
  }
  split
}

# Numéro de la ligne de arbre$splits du split principal d'un nœud. Chaque nœud interne
# occupe 1 + ncompete + nsurrogate lignes, dans l'ordre de frame (cf. labels.rpart).
ligne_split = function(arbre, id_noeud) {
  debut_splits = cumsum(c(1, arbre$frame$ncompete + arbre$frame$nsurrogate + (arbre$frame$var != "<leaf>")))
  debut_splits[match(as.character(id_noeud), rownames(arbre$frame))]
}

# Question posée à l'utilisateur : « Oui » mène toujours à gauche
libelle_question = function(split) {
  seuil = format(signif(split$seuil, 6), scientific = FALSE)
  if (split$ncat == -1) {
    sprintf("Est-ce que %s < %s ?", split$variable, seuil)
  } else if (split$ncat == 1) {
    sprintf("Est-ce que %s >= %s ?", split$variable, seuil)
  } else if (length(split$gauche) == 1) {
    sprintf("Est-ce que %s = %s ?", split$variable, split$gauche)
  } else {
    sprintf("Est-ce que %s est parmi : %s ?", split$variable, paste(split$gauche, collapse = ", "))
  }
}


# -----------------------------------------------------------------------------
# Mémoire des réponses
# -----------------------------------------------------------------------------
# Une réponse Oui / Non ne donne pas la valeur exacte, mais la restreint :
#   - quantitative : intervalle [min, max[ ; qualitative : modalités encore possibles.
memoriser = function(connu, split, valeur, arbre) {
  v = split$variable
  if (abs(split$ncat) == 1) {
    if (is.null(connu[[v]])) connu[[v]] = c(-Inf, Inf)
    inferieur = (split$ncat == -1) == (valeur == 1)
    if (inferieur) connu[[v]][2] = min(connu[[v]][2], split$seuil)
    else connu[[v]][1] = max(connu[[v]][1], split$seuil)
  } else {
    if (is.null(connu[[v]])) connu[[v]] = attr(arbre, "xlevels")[[v]]
    connu[[v]] = if (valeur == 1) intersect(connu[[v]], split$gauche) else setdiff(connu[[v]], split$gauche)
  }
  connu
}

# Réponse à une coupure si elle se déduit de ce qui est déjà connu :
# 1 (gauche), 0 (droite) ou NA (on ne peut pas conclure)
deduire = function(connu, split) {
  possible = connu[[split$variable]]
  if (is.null(possible)) return(NA_integer_)
  if (abs(split$ncat) == 1) {
    if (possible[2] <= split$seuil) return(as.integer(split$ncat == -1))
    if (possible[1] >= split$seuil) return(as.integer(split$ncat == 1))
  } else {
    if (all(possible %in% split$gauche)) return(1L)
    if (all(possible %in% split$droite)) return(0L)
  }
  NA_integer_
}


# -----------------------------------------------------------------------------
# Questionnaire adaptatif
# -----------------------------------------------------------------------------
# arbre    : objet rpart (method = "class")
# reponses : réponses déjà données, dans l'ordre : 1 (Oui), 0 (Non) ou NA (Ne sait pas)
# Renvoie  : nœud atteint, chemin, échanges passés et question suivante (NULL si feuille)
naviguer_arbre = function(arbre, reponses = integer(0)) {
  id_courant = 1 # Nœud racine
  chemin = 1
  echanges = list()         # questions posées, réponse et remarque éventuelle
  connu = list()            # ce que les réponses apprennent sur chaque variable
  ne_sait_pas = character(0)

  while (!est_feuille(arbre, id_courant)) {
    idx_split = ligne_split(arbre, id_courant)
    split = lire_split(arbre, idx_split)
    remarque = NULL
    nouvelle_question = FALSE

    # 1. La réponse se déduit peut-être des précédentes : ne pas reposer la question
    valeur = deduire(connu, split)

    # 2. Sinon on lit la réponse suivante, sauf si la variable est déjà déclarée inconnue
    if (is.na(valeur) && !split$variable %in% ne_sait_pas) {
      if (length(echanges) == length(reponses)) {
        return(list(noeud = id_courant, chemin = chemin, echanges = echanges,
                    question = libelle_question(split)))
      }
      nouvelle_question = TRUE
      valeur = reponses[length(echanges) + 1]
      if (is.na(valeur)) ne_sait_pas = c(ne_sait_pas, split$variable)
      else connu = memoriser(connu, split, valeur, arbre)
    }
    reponse = valeur

    # 3. « Ne sait pas » : splits suppléants, seulement avec ce qui est déjà connu
    if (is.na(valeur)) {
      ncompete = arbre$frame[as.character(id_courant), "ncompete"]
      nsurrogate = arbre$frame[as.character(id_courant), "nsurrogate"]
      for (k in seq_len(nsurrogate)) {
        # Les suppléants sont situés juste après le split principal et les ncompete concurrents
        suppleant = lire_split(arbre, idx_split + ncompete + k)
        valeur = deduire(connu, suppleant)
        if (!is.na(valeur)) {
          remarque = paste("Réponse estimée à partir de", suppleant$variable)
          break
        }
      }
    }

    # 4. Règle de repli : branche majoritaire
    if (is.na(valeur)) {
      n_gauche = arbre$frame[as.character(2 * id_courant), "n"]
      n_droite = arbre$frame[as.character(2 * id_courant + 1), "n"]
      valeur = as.integer(n_gauche >= n_droite)
      remarque = "Je suis la branche la plus fréquente"
    }

    if (nouvelle_question) {
      echanges[[length(echanges) + 1]] = list(question = libelle_question(split),
                                              reponse = reponse, remarque = remarque)
    }

    # Déplacement unique dans l'arbre une fois 'valeur' (0 ou 1) connue
    id_courant = if (valeur == 1) 2 * id_courant else 2 * id_courant + 1
    chemin = c(chemin, id_courant)
  }

  list(noeud = id_courant, chemin = chemin, echanges = echanges, question = NULL)
}
