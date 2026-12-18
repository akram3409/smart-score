# =============================================================================
# SMART-SCORE — Importation, audit et préparation des données
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
# Fonctions génériques : aucune variable ni modalité n'est codée en dur.
#   - importer_donnees()  : CSV (séparateur, décimale et encodage détectés) ou data.frame
#   - cibles_possibles()  : variables à deux classes, utilisables comme cible
#   - preparer_donnees()  : nettoyage dplyr, renvoie la base et les variables retirées
#   - auditer_donnees()   : diagnostic de la base (renvoyé en liste)
# =============================================================================


# Détection du séparateur, de la décimale et de l'encodage d'un CSV
detecter_format_csv = function(chemin) {
  lignes = readLines(chemin, n = 200, warn = FALSE)
  encodage = if (all(validUTF8(lignes))) "UTF-8-BOM" else "latin1"
  lignes = lignes[lignes != ""]
  if (length(lignes) == 0) stop("Le fichier est vide.")

  # Le séparateur est le candidat le plus fréquent dans la ligne d'en-tête
  candidats = c(";", ",", "\t")
  frequences = sapply(candidats, function(s) lengths(regmatches(lignes[1], gregexpr(s, lignes[1], fixed = TRUE, useBytes = TRUE))))
  if (max(frequences) == 0) stop("Séparateur non reconnu : le fichier doit être un CSV d'au moins deux colonnes.")
  sep = candidats[which.max(frequences)]

  # Nombres de la forme "12,5" (format français)
  decimale_virgule = sep != "," && any(grepl("(^|[;\t])\\s*\"?-?[0-9]+,[0-9]+\"?\\s*([;\t]|$)", lignes, useBytes = TRUE))
  list(sep = sep, dec = if (decimale_virgule) "," else ".", encodage = encodage)
}


# Importation : chemin CSV ou data.frame déjà chargé
importer_donnees = function(source) {
  if (is.data.frame(source)) {
    donnees = as.data.frame(source)
    names(donnees) = make.names(names(donnees), unique = TRUE) # comme read.csv()
  } else {
    if (!file.exists(source)) stop("Fichier introuvable : ", source)
    format = detecter_format_csv(source)
    donnees = read.csv(source, sep = format$sep, dec = format$dec,
                       fileEncoding = format$encodage,
                       na.strings = c("", "NA"), strip.white = TRUE)
  }
  donnees %>%
    mutate(across(where(is.character), ~ na_if(trimws(.x), "")))
}


# Nombre de valeurs distinctes (hors manquantes)
nb_valeurs = function(x) length(unique(na.omit(x)))

# Variables à exactement deux classes : seules candidates pour la cible
cibles_possibles = function(data) {
  names(data)[sapply(data, nb_valeurs) == 2]
}


# -----------------------------------------------------------------------------
# Préparation pour rpart
# -----------------------------------------------------------------------------
# Les variables inutilisables dans un questionnaire sont retirées :
#   - constantes ou vides ;
#   - identifiants (entiers consécutifs, tous différents) ;
#   - textes libres, dates... (plus de max_modalites modalités : question illisible).
preparer_donnees = function(data, cible, max_modalites = 20) {
  if (!cible %in% names(data)) stop("La cible '", cible, "' est absente de la base.")
  if (nb_valeurs(data[[cible]]) != 2) {
    stop("La cible doit avoir exactement 2 classes ('", cible, "' en a ", nb_valeurs(data[[cible]]), ").")
  }

  donnees = data %>% filter(!is.na(.data[[cible]]))

  est_identifiant = function(x) {
    is.numeric(x) && !anyNA(x) && !anyDuplicated(x) && diff(range(x)) == length(x) - 1
  }
  motif_retrait = function(x) {
    if (nb_valeurs(x) <= 1) return("constante ou vide")
    if (est_identifiant(x)) return("identifiant")
    if (!is.numeric(x) && nb_valeurs(x) > max_modalites) return(paste("plus de", max_modalites, "modalités"))
    NA_character_
  }
  motifs = sapply(donnees[setdiff(names(donnees), cible)], motif_retrait)
  retirees = motifs[!is.na(motifs)]
  if (length(retirees) == length(motifs)) stop("Aucune variable explicative utilisable dans cette base.")

  # Qualitatives (et numériques à deux valeurs, type 0/1) -> facteurs
  donnees = donnees %>%
    select(-all_of(names(retirees))) %>%
    mutate(across(where(~ !is.numeric(.x) || nb_valeurs(.x) == 2), ~ droplevels(as.factor(.x))))

  list(donnees = donnees, retirees = retirees)
}


# -----------------------------------------------------------------------------
# Audit de la base
# -----------------------------------------------------------------------------
auditer_donnees = function(data, cible, retirees = character(0)) {
  # Valeurs aberrantes : règle de Tukey (1,5 x IQR)
  nb_aberrantes = function(x) {
    if (!is.numeric(x) || nb_valeurs(x) <= 2) return(NA_integer_)
    q = quantile(x, c(0.25, 0.75), na.rm = TRUE)
    ecart = 1.5 * (q[2] - q[1])
    sum(x < q[1] - ecart | x > q[2] + ecart, na.rm = TRUE)
  }

  variables = data.frame(
    Variable = names(data),
    Type = ifelse(sapply(data, is.numeric), "numérique", "qualitative"),
    Valeurs = sapply(data, nb_valeurs),
    Manquantes = sprintf("%.1f %%", 100 * sapply(data, function(x) mean(is.na(x)))),
    Aberrantes = sapply(data, nb_aberrantes),
    row.names = NULL
  ) %>%
    mutate(Usage = case_when(Variable == cible ~ "cible",
                             Variable %in% names(retirees) ~ paste("retirée :", retirees[Variable]),
                             TRUE ~ "explicative"))

  repartition = data %>%
    filter(!is.na(.data[[cible]])) %>%
    count(Classe = as.character(.data[[cible]]), name = "Effectif") %>%
    mutate(Proportion = sprintf("%.1f %%", 100 * Effectif / sum(Effectif)))

  list(dimensions = dim(data), variables = variables, repartition = repartition,
       n_cible_manquante = sum(is.na(data[[cible]])),
       n_doublons = sum(duplicated(data)))
}
