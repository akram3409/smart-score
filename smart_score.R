# =============================================================================
# SMART-SCORE — Fonction clé en main
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
# Utilisation (depuis le dossier du projet) :
#   source("smart_score.R")
#   smart_score()                      # on importe un CSV dans l'interface
#   smart_score("ma_base.csv")         # ou on ouvre directement une base
#   smart_score(MASS::Pima.tr)         # (chemin CSV ou data.frame)
# =============================================================================

library(shiny)
library(dplyr)
library(rpart)
library(rpart.plot)

for (fichier in c("donnees.R", "arbre.R", "navigation.R", "interface.R")) {
  source(file.path("R", fichier), encoding = "UTF-8")
}

smart_score = function(data = NULL) {
  options(shiny.maxRequestSize = 100 * 1024^2) # fichiers jusqu'à 100 Mo
  donnees = if (!is.null(data)) importer_donnees(data)
  nom_fichier = if (is.character(data)) basename(data) else if (!is.null(data)) "Base chargée"
  shinyApp(ui = interface_smart_score(nom_fichier), server = serveur_smart_score(donnees))
}
