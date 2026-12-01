# =============================================================================
# SMART-SCORE — Apprentissage de l'arbre et élagage par la règle du 1-SE
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
#   - entrainer_arbre() : arbre maximal rpart (cp = 0) avec validation croisée
#   - elaguer_1se()     : sélection du sous-arbre par la règle du 1-SE + prune()
#                         (repli sur le xerror minimal si le 1-SE ne garde que la racine)
#   - construire_modele(): enchaîne les deux étapes
# =============================================================================

library(rpart)


# -----------------------------------------------------------------------------
# Arbre maximal (cp = 0)
# -----------------------------------------------------------------------------
entrainer_arbre = function(donnees, cible,
                           minsplit = 20, minbucket = round(minsplit / 3),
                           maxdepth = 30, xval = 10, seed = 123, ...) {
  formule = as.formula(paste0("`", cible, "` ~ ."))

  # La graine fixe les plis de la validation croisée (xerror / xstd reproductibles)
  set.seed(seed)
  arbre_complet = rpart(formule, data = donnees, method = "class",
                        control = rpart.control(cp = 0, minsplit = minsplit,
                                                minbucket = minbucket,
                                                maxdepth = maxdepth,
                                                xval = xval, ...))
  arbre_complet
}


# -----------------------------------------------------------------------------
# Élagage par la règle du 1-SE (One Standard Error Rule)
# -----------------------------------------------------------------------------
# On retient l'arbre le plus simple dont l'erreur de validation croisée ne
# dépasse pas l'erreur minimale + un écart-type de cette erreur minimale.
elaguer_1se = function(arbre_complet, repli_si_racine = TRUE) {
  cp_tab = arbre_complet$cptable

  # Pas de validation croisée possible (arbre réduit à la racine) : rien à élaguer
  if (!"xerror" %in% colnames(cp_tab)) {
    return(list(arbre = arbre_complet, cp_1se = cp_tab[1, "CP"], seuil_1se = NA,
                regle = "aucune (pas de validation croisée)", cptable = cp_tab))
  }

  idx_min = which.min(cp_tab[, "xerror"])
  seuil_1se = cp_tab[idx_min, "xerror"] + cp_tab[idx_min, "xstd"]

  # Premier arbre (le plus simple, en haut de la table) sous le seuil
  idx_1se = which(cp_tab[, "xerror"] <= seuil_1se)[1]
  regle = "1-SE"

  # Garde-fou : si la règle du 1-SE ne garde que la racine (aucune question
  # possible) alors qu'un arbre plus grand a une erreur de validation croisée
  # plus faible, on retient l'arbre de xerror minimal (règle du minimum).
  if (repli_si_racine && cp_tab[idx_1se, "nsplit"] == 0 && cp_tab[idx_min, "nsplit"] > 0) {
    idx_1se = idx_min
    regle = "xerror minimal (repli : le 1-SE ne garde que la racine)"
  }
  cp_1se = cp_tab[idx_1se, "CP"]

  arbre_elague = prune(arbre_complet, cp = cp_1se)

  list(arbre = arbre_elague, cp_1se = cp_1se, seuil_1se = seuil_1se,
       idx_min = idx_min, idx_1se = idx_1se, regle = regle, cptable = cp_tab)
}


# -----------------------------------------------------------------------------
# Enchaînement : arbre maximal -> élagage 1-SE -> résumé console
# -----------------------------------------------------------------------------
construire_modele = function(donnees, cible, afficher = TRUE, repli_si_racine = TRUE, ...) {
  arbre_complet = entrainer_arbre(donnees, cible, ...)
  elagage = elaguer_1se(arbre_complet, repli_si_racine = repli_si_racine)
  arbre = elagage$arbre

  nb_feuilles = function(a) sum(a$frame$var == "<leaf>")
  profondeur = function(a) {
    noeuds = as.numeric(rownames(a$frame))
    max(floor(log2(noeuds)))
  }

  if (afficher) {
    cat("================ MODÈLE (rpart + 1-SE) ================\n")
    cat(sprintf("Arbre maximal (cp = 0) : %d feuilles\n", nb_feuilles(arbre_complet)))
    if (!is.na(elagage$seuil_1se)) {
      cat(sprintf("xerror minimal = %.4f (ligne %d) ; seuil 1-SE = %.4f\n",
                  elagage$cptable[elagage$idx_min, "xerror"], elagage$idx_min, elagage$seuil_1se))
      cat(sprintf("cp retenu = %.5f (ligne %d de cptable) — règle : %s\n",
                  elagage$cp_1se, elagage$idx_1se, elagage$regle))
    }
    cat(sprintf("Arbre élagué : %d feuilles, profondeur %d (= nombre maximal de questions)\n",
                nb_feuilles(arbre), profondeur(arbre)))
    cat(sprintf("Variables utilisées : %s\n",
                paste(unique(setdiff(as.character(arbre$frame$var), "<leaf>")), collapse = ", ")))
    cat("=======================================================\n\n")
  }

  list(arbre = arbre, arbre_complet = arbre_complet, cp_1se = elagage$cp_1se,
       regle = elagage$regle, seuil_1se = elagage$seuil_1se, cptable = elagage$cptable)
}
