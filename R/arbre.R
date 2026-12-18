# =============================================================================
# SMART-SCORE — Apprentissage, élagage 1-SE et dessin de l'arbre
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
#   - entrainer_arbre()  : arbre maximal rpart (cp = 0) avec validation croisée
#   - elaguer_1se()      : sélection du sous-arbre par la règle du 1-SE + prune()
#   - construire_modele(): enchaîne les deux étapes
#   - resumer_noeuds()   : classe, score et effectif de chaque nœud
#   - dessiner_arbre()   : arbre avec le chemin parcouru surligné
# =============================================================================


# -----------------------------------------------------------------------------
# Arbre maximal (cp = 0)
# -----------------------------------------------------------------------------
# Les deux classes reçoivent le même poids (prior = 0.5 / 0.5). Sans cela, sur une
# cible déséquilibrée, l'arbre a intérêt à prédire toujours la classe majoritaire.
# Conséquence : une feuille est affectée à une classe dès que cette classe y est
# plus fréquente que dans l'ensemble de la base (et non dès qu'elle dépasse 50 %).
#
# max_questions : profondeur maximale de l'arbre, donc nombre maximal de questions
# min_feuille   : effectif minimum par feuille
entrainer_arbre = function(donnees, cible, max_questions = 30, min_feuille = 7, seed = 123) {
  formule = as.formula(paste0("`", cible, "` ~ ."))

  # La graine fixe les plis de la validation croisée (xerror / xstd reproductibles)
  set.seed(seed)
  rpart(formule, data = donnees, method = "class",
        parms = list(prior = c(0.5, 0.5)),
        control = rpart.control(cp = 0, minsplit = max(20, 2 * min_feuille),
                                minbucket = min_feuille, maxdepth = max_questions,
                                xval = 10))
}


# -----------------------------------------------------------------------------
# Élagage par la règle du 1-SE (One Standard Error Rule)
# -----------------------------------------------------------------------------
# On retient l'arbre le plus simple dont l'erreur de validation croisée ne
# dépasse pas l'erreur minimale + un écart-type de cette erreur minimale.
elaguer_1se = function(arbre_complet) {
  cp_tab = arbre_complet$cptable

  # Pas de validation croisée possible (arbre réduit à la racine) : rien à élaguer
  if (!"xerror" %in% colnames(cp_tab)) {
    return(list(arbre = arbre_complet, regle = "aucune (pas de validation croisée)"))
  }

  # ================================================
  # Étape 1 : règle du 1-SE (choix standard)
  # ================================================
  idx_min = which.min(cp_tab[, "xerror"])
  seuil_1se = cp_tab[idx_min, "xerror"] + cp_tab[idx_min, "xstd"]

  # Premier arbre (le plus simple, en haut de la table) sous le seuil
  idx_1se = which(cp_tab[, "xerror"] <= seuil_1se)[1]

  # Par défaut, c'est l'arbre du 1-SE qui est retenu
  idx_retenu = idx_1se
  regle = "1-SE"

  # ================================================
  # Étape 2 : GARDE-FOU — repli sur l'arbre de xerror minimal
  # ================================================
  # Problème : sur une base peu discriminante, le 1-SE peut ne garder que la
  # racine (nsplit = 0). L'arbre ne pose alors AUCUNE question et prédit la
  # même classe pour tout le monde : le questionnaire n'a plus de sens.
  # Solution : si un arbre plus grand a une erreur de validation croisée plus
  # faible (idx_min, avec nsplit > 0), on retient cet arbre-là à la place.
  le_1se_garde_la_racine = cp_tab[idx_1se, "nsplit"] == 0
  un_arbre_plus_grand_est_meilleur = cp_tab[idx_min, "nsplit"] > 0

  if (le_1se_garde_la_racine && un_arbre_plus_grand_est_meilleur) {
    idx_retenu = idx_min
    regle = "xerror minimal (repli : le 1-SE ne garde que la racine)"
  }

  # ================================================
  # Étape 3 : élagage de l'arbre maximal avec le cp retenu
  # ================================================
  list(arbre = prune(arbre_complet, cp = cp_tab[idx_retenu, "CP"]), regle = regle)
}


# Enchaînement : arbre maximal -> élagage 1-SE
construire_modele = function(donnees, cible, ...) {
  arbre_complet = entrainer_arbre(donnees, cible, ...)
  elagage = elaguer_1se(arbre_complet)
  elagage$arbre_complet = arbre_complet
  elagage
}


# Nombre maximal de questions encore possibles sous un nœud (1 = racine)
questions_restantes = function(arbre, id_noeud = 1) {
  if (est_feuille(arbre, id_noeud)) return(0)
  1 + max(questions_restantes(arbre, 2 * id_noeud), questions_restantes(arbre, 2 * id_noeud + 1))
}


# -----------------------------------------------------------------------------
# Classe, score et effectif de chaque nœud
# -----------------------------------------------------------------------------
# Le score est la proportion observée de la classe à scorer dans le nœud. On repart
# des effectifs de yval2 car les probabilités de rpart sont pondérées par le prior.
resumer_noeuds = function(arbre, classe_scoree) {
  niveaux = attr(arbre, "ylevels")
  effectifs = arbre$frame$yval2[, 1 + seq_along(niveaux), drop = FALSE]
  data.frame(
    noeud = as.numeric(rownames(arbre$frame)),
    classe = niveaux[arbre$frame$yval],
    score = effectifs[, match(classe_scoree, niveaux)] / rowSums(effectifs),
    n = arbre$frame$n
  )
}


# -----------------------------------------------------------------------------
# Dessin de l'arbre, chemin parcouru surligné
# -----------------------------------------------------------------------------
dessiner_arbre = function(arbre, classe_scoree, chemin = 1,
                          couleur = "#5B2A86", couleur_chemin = "#D7C6E6", couleur_feuille = "#F5F0FA") {
  resume = resumer_noeuds(arbre, classe_scoree)
  feuille = arbre$frame$var == "<leaf>"
  courant = resume$noeud == tail(chemin, 1)
  visite = resume$noeud %in% chemin

  etiquettes = ifelse(feuille,
                      sprintf("%s\nscore : %.0f %%\nn = %d", resume$classe, 100 * resume$score, as.integer(resume$n)),
                      paste(arbre$frame$var, "?"))
  fonds = case_when(courant ~ couleur, visite ~ couleur_chemin, feuille ~ couleur_feuille, TRUE ~ "white")

  rpart.plot(arbre, type = 4, roundint = FALSE, digits = -6, faclen = 0, varlen = 0,
             node.fun = function(x, labs, digits, varlen) etiquettes,
             # Longues listes de modalités abrégées (la question du chat les donne toutes)
             split.fun = function(x, labs, digits, varlen, faclen) {
               ifelse(nchar(labs) > 35, paste0(substr(labs, 1, 32), "..."), labs)
             },
             box.col = fonds, col = ifelse(courant, "white", "#222222"),
             border.col = "#777777", split.col = "#222222", shadow.col = 0,
             branch.col = ifelse(visite, couleur, "#BBBBBB"),
             branch.lwd = ifelse(visite, 4, 1.5), branch.lty = 1)
}
