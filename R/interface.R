# =============================================================================
# SMART-SCORE — Interface Shiny
# Auteur : Akram El Mahzoum (M2 SSD MIND-SIAD, Université de Montpellier)
# =============================================================================
#   - interface_smart_score() : questionnaire à gauche, réglages et arbre à droite
#   - serveur_smart_score()   : l'état du questionnaire tient dans la liste des réponses
# =============================================================================

style_smart_score = "
  html, body, .container-fluid { height: 100%; margin: 0; padding: 0; }
  body { font-family: Helvetica, Arial, sans-serif; color: #222; }
  .page { display: flex; min-height: 100vh; }
  .chat { width: 33%; min-width: 300px; height: 100vh; overflow-y: auto; position: sticky; top: 0;
          padding: 20px 22px; background: linear-gradient(170deg, #EDE3F5, #D2BCE4 50%, #AB88C8); }
  .chat h1 { font-size: 20px; font-weight: bold; margin: 0 0 14px; color: #21102F; }
  .droite { flex: 1; min-width: 0; padding: 16px 22px; }
  .bulle { background: white; border-radius: 14px 14px 14px 2px; padding: 10px 14px; margin-bottom: 10px;
           max-width: 85%; width: fit-content; overflow-wrap: anywhere; }
  .bulle.active { font-weight: bold; }
  .bulle.reponse { background: #5B2A86; color: white; font-weight: bold; margin-left: auto;
                   border-radius: 14px 14px 2px 14px; }
  .remarque, .progression { font-size: 12px; color: #4A3560; margin: 0 0 8px 4px; }
  .detail { font-weight: normal; font-size: 13px; margin-top: 6px; }
  .btn { border: 1px solid #5B2A86; color: #5B2A86; background: white; font-weight: bold; border-radius: 6px;
         margin-right: 4px; }
  .btn:hover, .btn:focus { border-color: #43206A; color: #43206A; background: #F5F0FA; }
  .btn.principal { background: #5B2A86; color: white; }
  .btn.principal:hover, .btn.principal:focus { background: #43206A; color: white; }
  .reglages { display: flex; flex-wrap: wrap; gap: 0 16px; align-items: flex-end; }
  .reglages .form-group { width: 190px; margin-bottom: 10px; }
  .reglages .btn.principal { margin-bottom: 10px; }
  .reglages .progress { display: none; }
  .options { display: flex; flex-wrap: wrap; gap: 0 20px; align-items: center; min-height: 40px; }
  .options .form-group { width: auto; margin-bottom: 4px; }
  .options input[type=number] { width: 80px; height: 30px; }
  .nav-tabs { margin-top: 6px; }
  .nav-tabs > li > a { color: #5B2A86; }
  input[type=checkbox] { accent-color: #5B2A86; }
  @media (max-width: 800px) { .page { flex-direction: column; } .chat { width: 100%; height: auto; position: static; } }
"

# Le chat défile automatiquement vers le dernier message
script_defilement = "
  $(document).on('shiny:value', function(e) {
    if (e.name === 'chat') setTimeout(function() { var c = $('.chat')[0]; c.scrollTop = c.scrollHeight; }, 50);
  });
"

interface_smart_score = function(nom_fichier = NULL) {
  fluidPage(
    title = "SMART-SCORE",
    tags$head(tags$style(HTML(style_smart_score)), tags$script(HTML(script_defilement))),
    div(class = "page",
      div(class = "chat", h1("SMART-SCORE"), uiOutput("chat")),
      div(class = "droite",
        div(class = "reglages",
          fileInput("fichier", "Fichier CSV", accept = c(".csv", ".txt"), buttonLabel = "Parcourir",
                    placeholder = if (is.null(nom_fichier)) "Aucun fichier" else nom_fichier),
          selectInput("cible", "Cible à prédire", choices = NULL, selectize = FALSE),
          selectInput("classe", "Classe à scorer", choices = NULL, selectize = FALSE),
          actionButton("creer", "Créer l'arbre", class = "principal")
        ),
        div(class = "options",
          checkboxInput("limiter", "Limiter le nombre de questions"),
          conditionalPanel("input.limiter", numericInput("max_questions", NULL, 3, min = 1, max = 30)),
          checkboxInput("fixer_effectif", "Effectif minimum par feuille"),
          conditionalPanel("input.fixer_effectif", numericInput("min_feuille", NULL, 20, min = 1))
        ),
        tabsetPanel(
          tabPanel("Arbre", plotOutput("arbre", height = "calc(100vh - 190px)")),
          tabPanel("Données", br(), uiOutput("resume_donnees"),
                   tableOutput("repartition"), tableOutput("variables"))
        )
      )
    )
  )
}


# Entier saisi par l'utilisateur, avec message clair s'il est invalide
lire_entier = function(x, nom, maximum = Inf) {
  if (length(x) != 1 || is.na(x) || x < 1 || x > maximum) {
    stop(nom, " : saisir un nombre entier ", if (is.finite(maximum)) paste("entre 1 et", maximum) else "positif", ".")
  }
  as.integer(x)
}


# donnees_initiales : base déjà importée, chargée au démarrage (ou NULL)
serveur_smart_score = function(donnees_initiales = NULL) {
  function(input, output, session) {
    base = reactiveVal(NULL)               # données importées
    modele = reactiveVal(NULL)             # arbre, cible, classe à scorer, audit
    reponses = reactiveVal(integer(0))     # 1 = Oui, 0 = Non, NA = Ne sait pas

    # Exécute une étape ; en cas d'erreur, affiche un message au lieu de planter
    essayer = function(expression) {
      tryCatch(expression, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      })
    }

    # ---- 1. Import et choix de la cible ----
    charger = function(donnees) {
      cibles = cibles_possibles(donnees)
      if (length(cibles) == 0) stop("Aucune variable à deux classes : impossible de choisir une cible.")
      modele(NULL)
      reponses(integer(0))
      base(donnees)
      updateSelectInput(session, "cible", choices = cibles, selected = tail(cibles, 1))
    }
    if (!is.null(donnees_initiales)) charger(donnees_initiales)
    observeEvent(input$fichier, essayer(charger(importer_donnees(input$fichier$datapath))))

    # Par défaut, on score la classe la plus rare (en général l'événement étudié)
    observeEvent(list(base(), input$cible), {
      req(base(), input$cible %in% names(base()))
      effectifs = sort(table(base()[[input$cible]]))
      effectifs = effectifs[effectifs > 0]
      updateSelectInput(session, "classe", choices = names(effectifs), selected = names(effectifs)[1])
    })

    # ---- 2. Apprentissage ----
    observeEvent(input$creer, {
      nouveau = essayer({
        if (is.null(base())) stop("Importez d'abord un fichier CSV.")
        max_questions = if (input$limiter) lire_entier(input$max_questions, "Nombre de questions", 30) else 30
        min_feuille = if (input$fixer_effectif) lire_entier(input$min_feuille, "Effectif minimum") else 7
        prepa = preparer_donnees(base(), input$cible)
        m = construire_modele(prepa$donnees, input$cible, max_questions = max_questions, min_feuille = min_feuille)
        if (est_feuille(m$arbre, 1)) {
          stop("Aucune variable ne permet de prédire '", input$cible, "' avec ces réglages : pas de questionnaire possible.")
        }
        list(arbre = m$arbre, regle = m$regle, classe = input$classe,
             audit = auditer_donnees(base(), input$cible, prepa$retirees))
      })
      req(nouveau)
      reponses(integer(0))
      modele(nouveau)
    })

    # ---- 3. Questionnaire ----
    repondre = function(valeur) reponses(c(reponses(), valeur))
    observeEvent(input$oui, repondre(1L))
    observeEvent(input$non, repondre(0L))
    observeEvent(input$nsp, repondre(NA_integer_))
    observeEvent(input$retour, reponses(head(reponses(), -1)))
    observeEvent(input$recommencer, reponses(integer(0)))

    parcours = reactive({
      req(modele())
      naviguer_arbre(modele()$arbre, reponses())
    })

    output$chat = renderUI({
      if (is.null(modele())) {
        consigne = if (is.null(base())) "Importez un fichier CSV pour commencer."
                   else "Choisissez la cible à prédire, puis cliquez sur « Créer l'arbre »."
        return(div(class = "bulle", consigne))
      }
      p = parcours()
      historique = lapply(p$echanges, function(e) {
        texte = if (is.na(e$reponse)) "Ne sait pas" else if (e$reponse == 1) "Oui" else "Non"
        tagList(div(class = "bulle", e$question),
                div(class = "bulle reponse", texte),
                if (!is.null(e$remarque)) div(class = "remarque", e$remarque))
      })
      bouton_retour = if (length(p$echanges) > 0) actionButton("retour", "Retour")

      suite = if (!is.null(p$question)) {
        tagList(
          div(class = "progression", sprintf("Question %d / %d max", length(p$echanges) + 1,
                                             length(p$echanges) + questions_restantes(modele()$arbre, p$noeud))),
          div(class = "bulle active", p$question),
          actionButton("oui", "Oui", class = "principal"),
          actionButton("non", "Non", class = "principal"),
          actionButton("nsp", "Ne sait pas"),
          bouton_retour)
      } else {
        resume = resumer_noeuds(modele()$arbre, modele()$classe)
        resultat = resume[resume$noeud == p$noeud, ]
        tagList(
          div(class = "bulle active",
              div("Classe : ", resultat$classe),
              div(sprintf("Score « %s » : %.0f %% (%d individus au même profil)",
                          modele()$classe, 100 * resultat$score, as.integer(resultat$n))),
              div(class = "detail", sprintf("Moyenne de la base : %.0f %%", 100 * resume$score[1]))),
          bouton_retour,
          actionButton("recommencer", "Recommencer", class = "principal"))
      }
      tagList(div(class = "bulle", "Répondez aux questions pour obtenir votre score."), historique, suite)
    })

    # ---- 4. Arbre et données ----
    output$arbre = renderPlot({
      req(modele())
      dessiner_arbre(modele()$arbre, modele()$classe, parcours()$chemin)
    }, res = 96)

    output$resume_donnees = renderUI({
      if (is.null(modele())) return(p("Créez l'arbre pour afficher le diagnostic des données."))
      a = modele()$audit
      p(sprintf("%d individus, %d variables. Lignes dupliquées : %d. Cible manquante (lignes retirées) : %d. Élagage : %s.",
                a$dimensions[1], a$dimensions[2], a$n_doublons, a$n_cible_manquante, modele()$regle))
    })
    output$repartition = renderTable({ req(modele()); modele()$audit$repartition })
    output$variables = renderTable({ req(modele()); modele()$audit$variables }, na = "-")
  }
}
