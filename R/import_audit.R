# =============================================================================
# SMART-SCORE — Importation, audit et préparation des données
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
# Fonctions génériques : aucune variable ni modalité n'est codée en dur.
#   - importer_donnees() : CSV (séparateur ; ou , détecté) ou data.frame
#   - auditer_donnees()  : diagnostic affiché en console (et renvoyé en liste)
#   - preparer_donnees() : nettoyage dplyr, cible convertie en facteur
#   - preparer_client()  : met un profil client au format des données d'apprentissage
# =============================================================================

library(dplyr)


# -----------------------------------------------------------------------------
# Détection automatique du séparateur et du séparateur décimal d'un CSV
# -----------------------------------------------------------------------------
detecter_format_csv = function(chemin) {
  lignes = readLines(chemin, n = 20, warn = FALSE, encoding = "UTF-8")
  lignes = lignes[lignes != ""]
  n_pv = sum(lengths(regmatches(lignes, gregexpr(";", lignes))))
  n_v = sum(lengths(regmatches(lignes, gregexpr(",", lignes))))

  sep = if (n_pv >= n_v && n_pv > 0) ";" else ","

  # Avec ";", on vérifie si des nombres de la forme "12,5" sont présents (format français)
  dec = "."
  if (sep == ";" && any(grepl("(^|;)\\s*-?[0-9]+,[0-9]+\\s*(;|$)", lignes))) {
    dec = ","
  }
  list(sep = sep, dec = dec)
}


# -----------------------------------------------------------------------------
# Importation : chemin CSV ou data.frame déjà chargé
# -----------------------------------------------------------------------------
importer_donnees = function(source, sep = NULL, dec = NULL) {
  if (is.data.frame(source)) {
    donnees = as.data.frame(source)
  } else if (is.character(source) && length(source) == 1) {
    if (!file.exists(source)) stop("Fichier introuvable : ", source)
    format = detecter_format_csv(source)
    if (is.null(sep)) sep = format$sep
    if (is.null(dec)) dec = format$dec
    donnees = suppressWarnings(read.csv(source, sep = sep, dec = dec,
                       na.strings = c("", "NA"),
                       strip.white = TRUE,
                       stringsAsFactors = FALSE,
                       check.names = TRUE,
                       fileEncoding = "UTF-8-BOM"))
    cat(sprintf("Fichier importé : %s (séparateur '%s', décimale '%s')\n",
                basename(source), sep, dec))
  } else {
    stop("'source' doit être un chemin vers un fichier CSV ou un data.frame.")
  }

  # Les chaînes de caractères deviennent des facteurs (variables catégorielles)
  donnees = donnees %>%
    mutate(across(where(is.character), ~ as.factor(trimws(.x))))
  donnees
}


# -----------------------------------------------------------------------------
# Audit automatique de la base
# -----------------------------------------------------------------------------
auditer_donnees = function(data, cible, seuil_rare = 0.02, afficher = TRUE) {
  if (!cible %in% names(data)) {
    stop("La variable cible '", cible, "' est absente. Colonnes disponibles : ",
         paste(names(data), collapse = ", "))
  }
  explicatives = setdiff(names(data), cible)

  # 1. Types des variables
  types = data.frame(
    variable = names(data),
    type = sapply(data, function(x) class(x)[1]),
    n_modalites = sapply(data, function(x) length(unique(na.omit(x)))),
    row.names = NULL
  )

  # 2. Répartition des classes de la cible
  repartition = data %>%
    count(classe = .data[[cible]], name = "effectif") %>%
    mutate(proportion = round(effectif / sum(effectif), 3))

  # 3. Valeurs manquantes
  manquants = data.frame(
    variable = names(data),
    n_na = sapply(data, function(x) sum(is.na(x))),
    row.names = NULL
  ) %>%
    mutate(taux_na = round(100 * n_na / nrow(data), 1)) %>%
    arrange(desc(taux_na))

  # 4. Valeurs aberrantes numériques (règle de Tukey : 1,5 x IQR)
  var_num = explicatives[sapply(data[explicatives], is.numeric)]
  aberrantes = lapply(var_num, function(v) {
    x = data[[v]]
    q = quantile(x, c(0.25, 0.75), na.rm = TRUE)
    iqr = q[2] - q[1]
    borne_inf = q[1] - 1.5 * iqr
    borne_sup = q[2] + 1.5 * iqr
    data.frame(variable = v,
               min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE),
               borne_inf = unname(borne_inf), borne_sup = unname(borne_sup),
               n_aberrantes = sum(x < borne_inf | x > borne_sup, na.rm = TRUE))
  })
  aberrantes = bind_rows(aberrantes)

  # 5. Contrôle des modalités des variables catégorielles
  var_cat = explicatives[sapply(data[explicatives], function(x) is.factor(x) || is.logical(x))]
  modalites = lapply(var_cat, function(v) {
    tab = table(data[[v]])
    rares = names(tab)[tab / sum(tab) < seuil_rare]
    data.frame(variable = v,
               n_modalites = length(tab),
               modalites = paste(names(tab), collapse = " | "),
               modalites_rares = if (length(rares) > 0) paste(rares, collapse = " | ") else "-")
  })
  modalites = bind_rows(modalites)

  # 6. Alertes générales
  alertes = character(0)
  n_classes = length(unique(na.omit(data[[cible]])))
  if (n_classes != 2) alertes = c(alertes, sprintf("La cible possède %d classes (binaire attendue).", n_classes))
  if (any(is.na(data[[cible]]))) alertes = c(alertes, sprintf("%d individus ont une cible manquante (ils seront retirés).", sum(is.na(data[[cible]]))))
  constantes = explicatives[types$n_modalites[match(explicatives, types$variable)] <= 1]
  if (length(constantes) > 0) alertes = c(alertes, paste("Variables constantes ou vides (retirées) :", paste(constantes, collapse = ", ")))
  if (nrow(repartition) == 2 && min(repartition$proportion) < 0.2) alertes = c(alertes, "Classes déséquilibrées (classe minoritaire < 20 %).")
  n_doublons = sum(duplicated(data))
  if (n_doublons > 0) alertes = c(alertes, sprintf("%d lignes dupliquées.", n_doublons))

  # Affichage console
  if (afficher) {
    cat("\n================ AUDIT DES DONNÉES ================\n")
    cat(sprintf("Dimensions : %d individus x %d variables (cible : %s)\n", nrow(data), ncol(data), cible))
    cat("\n--- Types des variables ---\n")
    print(types, row.names = FALSE)
    cat("\n--- Répartition des classes de la cible ---\n")
    print(as.data.frame(repartition), row.names = FALSE)
    cat("\n--- Valeurs manquantes (%) ---\n")
    if (sum(manquants$n_na) == 0) cat("Aucune valeur manquante.\n") else print(filter(manquants, n_na > 0), row.names = FALSE)
    if (nrow(aberrantes) > 0) {
      cat("\n--- Valeurs aberrantes (règle 1,5 x IQR) ---\n")
      print(aberrantes, row.names = FALSE)
    }
    if (nrow(modalites) > 0) {
      cat(sprintf("\n--- Modalités des variables catégorielles (rares : < %.0f %%) ---\n", 100 * seuil_rare))
      print(modalites, row.names = FALSE)
    }
    cat("\n--- Alertes ---\n")
    if (length(alertes) == 0) cat("Aucune alerte.\n") else cat(paste("*", alertes), sep = "\n")
    cat("===================================================\n\n")
  }

  invisible(list(dimensions = dim(data), types = types, repartition = repartition,
                 manquants = manquants, aberrantes = aberrantes,
                 modalites = modalites, alertes = alertes))
}


# -----------------------------------------------------------------------------
# Préparation des données pour rpart
# -----------------------------------------------------------------------------
preparer_donnees = function(data, cible) {
  donnees = data %>%
    filter(!is.na(.data[[cible]])) %>%                                  # cible connue
    mutate(across(where(is.character), as.factor),                      # texte -> facteur
           across(where(is.logical), as.factor),                        # logique -> facteur
           across(all_of(cible), ~ droplevels(as.factor(.x)))) %>%      # cible -> facteur
    select(where(~ length(unique(na.omit(.x))) > 1))                    # retire constantes / vides

  if (!cible %in% names(donnees)) stop("La cible ne contient qu'une seule classe.")
  if (nlevels(donnees[[cible]]) != 2) {
    stop("La cible doit être binaire : ", nlevels(donnees[[cible]]), " classes trouvées (",
         paste(levels(donnees[[cible]]), collapse = ", "), ").")
  }

  # Les facteurs explicatifs perdent leurs modalités vides
  donnees = donnees %>% mutate(across(where(is.factor), droplevels))
  donnees
}


# -----------------------------------------------------------------------------
# Mise au format d'un profil client (préremplissage)
# -----------------------------------------------------------------------------
# - accepte un chemin CSV, un data.frame ou une liste nommée ;
# - ne garde que la première ligne et les variables explicatives connues ;
# - convertit chaque valeur dans le type de la base d'apprentissage ;
# - les valeurs non numériques et les modalités inconnues deviennent NA
#   (elles seront alors traitées par les splits suppléants de naviguer_arbre()).
preparer_client = function(client_data, donnees, cible) {
  if (is.null(client_data)) return(NULL)
  if (is.character(client_data) && length(client_data) == 1) {
    client_data = importer_donnees(client_data)
  }
  client = as.data.frame(client_data, stringsAsFactors = FALSE)[1, , drop = FALSE]

  inconnues = setdiff(names(client), names(donnees))
  if (length(inconnues) > 0) {
    cat("Variables du profil client ignorées (absentes du modèle) :", paste(inconnues, collapse = ", "), "\n")
  }
  vars = intersect(setdiff(names(donnees), cible), names(client))
  resultat = list()

  for (v in vars) {
    brute = client[[v]][1]
    if (is.factor(brute)) brute = as.character(brute)
    if (is.null(brute) || is.na(brute) || trimws(as.character(brute)) == "") {
      resultat[[v]] = NA
    } else if (is.numeric(donnees[[v]])) {
      valeur = suppressWarnings(as.numeric(gsub(",", ".", as.character(brute))))
      if (is.na(valeur)) cat(sprintf("Valeur non numérique pour %s ('%s') : traitée comme manquante.\n", v, brute))
      resultat[[v]] = valeur
    } else {
      valeur = trimws(as.character(brute))
      if (!valeur %in% levels(donnees[[v]])) {
        cat(sprintf("Modalité inconnue pour %s ('%s') : traitée comme manquante.\n", v, valeur))
        valeur = NA
      }
      resultat[[v]] = valeur
    }
  }
  as.data.frame(resultat, stringsAsFactors = FALSE)
}
