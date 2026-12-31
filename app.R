# ===========================================================================
# Probabilités discrètes — explorer une urne
# app.R : interface et logique réactive. Le moteur est dans global.R.
# ===========================================================================

library(shiny)

source("global.R", encoding = "UTF-8")

css <- "
body {font-size: 16px;}
.container-fluid {max-width: 1500px;}
.shiny-output-error {color: #a52727;}
h2 {margin-top: 16px;}
.well {background: #f7f9fc;}
.table .form-group {margin-bottom: 0;}
.table input {padding: 4px; min-width: 0;}
.tableau-urne {width: auto; margin-bottom: 0.6rem;}
.tableau-urne td, .tableau-urne th {text-align: center; vertical-align: middle; padding: 4px 10px;}
.tableau-urne th[scope=row] {text-align: left;}
.tableau-urne caption {caption-side: top; color: #34495e; font-weight: 600; padding-bottom: 4px;}
.cel-choisie {background: #fde2b3 !important; font-weight: 700;}
.cel-colonne {background: #fff4e0;}
.cel-ligne {background: #e3f0fb;}
.cel-total {background: #eef1f4; font-weight: 600;}
.cel-dernier {background: #e8f6ec; font-weight: 600;}
.aide-tableau {font-size: 0.92em; color: #4a5560; background: #f7f9fc; border-left: 4px solid #8fb3d9; padding: 8px 12px; margin: 4px 0 14px;}
.etiquette-frac {color: #5d6d7e; font-size: 0.88em;}
"

ui <- fluidPage(
  lang = "fr",
  tags$head(tags$style(HTML(css))),
  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    titlePanel("Probabilités discrètes — explorer une urne"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Explorer les probabilités avec une urne",
      href = "https://dcstats.org/SimUrn/")), withMathJax(),
  sidebarLayout(sidebarPanel(width = 3,
    h3("Composition de l’urne"),
    selectInput("exemple", "Situation prête à explorer", choices = c("Configuration libre" = "libre", "Deux couleurs équilibrées" = "equilibre", "Trois couleurs" = "trois", "Événement rare" = "rare", "Couleur absente" = "absente")),
    actionButton("charger_exemple", "Charger la situation"), hr(),
    numericInput("nb_couleurs", "Nombre de couleurs", value = 2, min = 2, max = 7, step = 1),
    p("Indiquez l’effectif et le nombre ciblé pour chaque couleur."),
    tags$table(class = "table table-sm table-bordered", style = "width:100%; table-layout:fixed;",
      tags$thead(tags$tr(tags$th("Couleur", scope = "col"), tags$th("Effectif", scope = "col"), tags$th("Cible", scope = "col"))),
      tags$tbody(lapply(seq_along(COULEURS), function(i) tags$tr(
        `data-display-if` = paste0("input.nb_couleurs >= ", i), `data-ns-prefix` = "",
        tags$th(scope = "row", COULEURS[i]),
        tags$td(numericInput(paste0("effectif", i), label = NULL, value = c(10, 10, 0, 0, 0, 0, 0)[i], min = 0, step = 1, width = "100%")),
        tags$td(numericInput(paste0("cible", i), label = NULL, value = c(5, 5, 0, 0, 0, 0, 0)[i], min = 0, step = 1, width = "100%"))
      )))
    ),
    radioButtons("remise", "Tirage", choices = c("Avec remise" = "avec", "Sans remise" = "sans")),
    hr(), tags$small("Une répétition correspond à un échantillon complet. La taille de cet échantillon est la somme des nombres ciblés.")
  ), mainPanel(width = 9, tabsetPanel(id = "onglet",
    tabPanel("Introduction", tabsetPanel(id = "introduction",
      tabPanel("Objectif et utilisation", h2("Une urne, quatre distributions"),
      p("Tirez des billes de différentes couleurs et examinez la probabilité d’obtenir exactement la composition ciblée. Modifiez les effectifs, les cibles et la règle de remise pour comparer les situations."),
      tags$ul(tags$li("Deux couleurs : lois binomiale et hypergéométrique."), tags$li("Plus de deux couleurs : lois multinomiale et hypergéométrique multivariée.")),
      p("Les effectifs indiquent le contenu de l’urne ; les cibles décrivent le résultat recherché, sans tenir compte de l’ordre des tirages."), uiOutput("resume")),
      tabPanel("Théorie", h2("Les lois de l’urne"), uiOutput("theorie"),
      h3("Avec remise"), p("Les tirages sont indépendants et les probabilités restent constantes. Pour deux couleurs, le nombre de billes ciblées suit une loi binomiale ; pour plusieurs couleurs, les effectifs conjoints suivent une loi multinomiale."),
      helpText("$$P(X_1=x_1,\\ldots,X_k=x_k)=\\frac{n!}{\\prod_i x_i!}\\prod_i p_i^{x_i},\\quad p_i=\\frac{M_i}{N}.$$"),
      h3("Sans remise"), p("Les tirages ne sont pas indépendants : les proportions dans l’urne changent après chaque tirage. La loi hypergéométrique et sa version multivariée décrivent les effectifs obtenus."),
      helpText("$$P(X_1=x_1,\\ldots,X_k=x_k)=\\frac{\\prod_i {M_i\\choose x_i}}{{N\\choose n}}.$$"),
      p("Dans les deux cas, n est le nombre de tirages, N la taille de l’urne, Mᵢ l’effectif de la couleur i et xᵢ le nombre ciblé. Les cibles totalisent n."),
      p("Pour chaque couleur : E(Xᵢ) = npᵢ. Avec remise, Var(Xᵢ) = npᵢ(1 − pᵢ). Sans remise et si N > 1, cette variance est multipliée par (N − n)/(N − 1)."),
      h3("Une séquence et une composition"),
      p("La probabilité d’une séquence ordonnée (par exemple blanche puis noire) est le produit des probabilités de chaque tirage, calculées juste avant celui-ci. Toutes les séquences qui mènent à la même composition ont la même probabilité ; la probabilité d’une composition est donc le nombre d’ordres possibles multiplié par la probabilité d’une séquence."),
      helpText("$$P(\\text{composition})=\\frac{n!}{\\prod_i x_i!}\\times P(\\text{une séquence de cette composition}).$$")))),
    tabPanel("Calculs", tabsetPanel(id = "calculs",
      tabPanel("Composition exacte", h2("Probabilité exacte"), uiOutput("calcul"), tableOutput("composition"), plotOutput("distribution", height = "360px"),
      p("Le graphique présente la distribution marginale du nombre de billes de la première couleur présente. Avec plus de deux couleurs, le point ciblé ne représente pas à lui seul l’événement conjoint.")),
      tabPanel("Probabilités cumulées", h2("Explorer une couleur"),
      p("Étudiez le nombre de billes d’une couleur, sans imposer la composition des autres couleurs. La taille de l’échantillon reste la somme des cibles."),
      fluidRow(column(4, selectInput("couleur_cumul", "Couleur étudiée", choices = COULEURS[1:2])),
        column(4, selectInput("relation_cumul", "Événement", choices = c("Exactement" = "egal", "Au plus" = "plus", "Au moins" = "moins", "Moins de" = "strict_moins", "Plus de" = "strict_plus", "Entre deux valeurs (incluses)" = "entre"), selected = "plus")),
        column(4, numericInput("seuil_cumul", "Nombre de billes (borne inférieure pour un intervalle)", value = 5, min = 0, step = 1))),
      conditionalPanel("input.relation_cumul == 'entre'", numericInput("borne_sup", "Borne supérieure (incluse)", value = 8, min = 0, step = 1)),
      uiOutput("resultat_cumul"), plotOutput("graphique_cumul", height = "360px"),
      p("Les barres orange correspondent aux valeurs incluses dans l’événement. Cette probabilité concerne une couleur ; elle peut différer de la probabilité de la composition exacte.")),
      tabPanel("Comparer les tirages", h2("Avec et sans remise"),
      p("Comparez les distributions du nombre de billes d’une couleur pour la même urne et le même nombre de tirages."),
      fluidRow(column(4, selectInput("couleur_compare", "Couleur étudiée", choices = COULEURS[1:2])),
        column(4, numericInput("n_compare", "Nombre de tirages", value = 10, min = 1, step = 1))),
      uiOutput("resume_compare"), plotOutput("graphique_compare", height = "390px"), tableOutput("stats_compare"),
      p("La comparaison porte sur une couleur, sans fixer la composition des autres couleurs.")))),
    tabPanel("Tirages successifs", tabsetPanel(id = "successifs",
      tabPanel("Probabilité conditionnelle", h2("Deux tirages successifs"),
      p("Choisissez la couleur obtenue au premier tirage (A) et celle qui vous intéresse au deuxième (B). Les tableaux montrent d’où viennent les probabilités, étape par étape."),
      fluidRow(column(4, selectInput("premiere_cond", "Couleur du premier tirage (A)", choices = COULEURS[1:2])),
        column(4, selectInput("seconde_cond", "Couleur du deuxième tirage (B)", choices = COULEURS[1:2])),
        column(4, br(), checkboxInput("fractions_cond", "Afficher les fractions", value = TRUE))),
      uiOutput("resultat_cond"),
      h3("1. L’urne avant et après le premier tirage"),
      uiOutput("table_cond"),
      h3("2. Arbre des deux tirages"),
      p("L’arbre montre tous les résultats possibles au premier tirage, puis détaille le deuxième tirage après la couleur A. Sur chaque branche figure une probabilité conditionnelle ; au bout de chaque chemin, la probabilité du chemin complet (produit des deux branches)."),
      plotOutput("arbre_cond", height = "520px"),
      h3("3. Tableau des probabilités conjointes"),
      uiOutput("table_joint"),
      h3("4. Remonter du deuxième tirage au premier (Bayes)"),
      uiOutput("resultat_bayes"), uiOutput("table_bayes")),
      tabPanel("Tirages pas à pas", h2("Observer les tirages"),
      p("Commencez une expérience, puis révélez les tirages un à un pour voir l’urne et les probabilités changer (ou non) d’un tirage à l’autre."),
      fluidRow(column(3, numericInput("graine_pas", "Graine de l’expérience", value = 42, min = 1, max = 2147483647, step = 1)),
        column(3, br(), actionButton("commencer_pas", "Commencer", class = "btn-primary")),
        column(3, br(), actionButton("suivant_pas", "Tirage suivant")),
        column(3, br(), actionButton("tout_pas", "Tout révéler"))),
      uiOutput("message_pas"), uiOutput("etat_pas"),
      fluidRow(column(5, plotOutput("urne_pas", height = "300px")),
               column(7, uiOutput("prob_pas"))),
      uiOutput("sequence_pas"), uiOutput("historique_pas")))),
    tabPanel("Simulation", h2("Répéter l’expérience"),
      fluidRow(column(4, numericInput("essais", "Nombre de répétitions", 10000, min = 1, max = 100000, step = 1000)),
               column(4, numericInput("graine", "Graine", 42, min = 1, max = 2147483647, step = 1)),
               column(4, br(), actionButton("simuler", "Lancer la simulation", class = "btn-primary"))),
      p("Une répétition produit un échantillon complet. Le succès signifie que toutes les cibles sont atteintes simultanément."),
      uiOutput("resultat_sim"),
      fluidRow(column(4, numericInput("pas_graphique", "Une étape toutes les :", value = 100, min = 1, step = 10)),
        column(5, checkboxInput("echelle_log", "Détailler le début (échelle logarithmique)", value = FALSE))),
      plotOutput("convergence", height = "360px"))
  )))
)

# Paragraphe sans espace parasite : htmltools sépare les enfants d'une balise
# par un saut de ligne, ce qui crée une espace avant la ponctuation.
pp <- function(..., class = NULL) {
  morceaux <- vapply(list(...), function(z) if (is.null(z)) "" else paste(as.character(z), collapse = ""), character(1))
  p(class = class, HTML(paste0(morceaux, collapse = "")))
}

server <- function(input, output, session) {

  # ── Paramètres validés ─────────────────────────────────────────────────
  urne <- reactive({
    nc <- input$nb_couleurs
    validate(need(length(nc) == 1 && is.finite(nc) && nc == floor(nc) && nc >= 2 && nc <= 7, "Le nombre de couleurs doit être un entier de 2 à 7."))
    indices <- seq_len(nc)
    req(all(vapply(indices, function(i) !is.null(input[[paste0("effectif", i)]]), logical(1))))
    m <- vapply(indices, function(i) { e <- input[[paste0("effectif", i)]]; if (is.null(e) || !length(e)) NA_real_ else as.numeric(e) }, numeric(1))
    validate(need(all(is.finite(m)) && all(m >= 0) && all(m == floor(m)) && sum(m) > 0, "Les effectifs doivent être des entiers positifs ou nuls et l’urne doit contenir au moins une bille."),
      need(sum(m) <= 1000000, "L’urne est limitée à 1 000 000 de billes."))
    list(m = m, N = sum(m), remise = input$remise, actifs = which(m > 0))
  })
  param <- reactive({
    u <- urne(); indices <- seq_along(u$m)
    req(all(vapply(indices, function(i) !is.null(input[[paste0("cible", i)]]), logical(1))))
    x <- vapply(indices, function(i) { e <- input[[paste0("cible", i)]]; if (is.null(e) || !length(e)) NA_real_ else as.numeric(e) }, numeric(1))
    validate(need(all(is.finite(x)) && all(x >= 0) && all(x == floor(x)) && sum(x) > 0, "Les cibles doivent être des entiers positifs ou nuls, avec au moins un tirage."),
      need(sum(x) <= 100000, "L’échantillon est limité à 100 000 tirages."),
      need(u$remise != "sans" || sum(x) <= u$N, "Sans remise, le nombre de tirages ne peut dépasser le nombre de billes dans l’urne."))
    nouvelle_urne(u$m, x, u$remise)
  })

  observeEvent(input$charger_exemple, {
    z <- EXEMPLES[[input$exemple]]; if (is.null(z)) return()
    updateNumericInput(session, "nb_couleurs", value = length(z$m))
    for (i in seq_len(7)) {
      updateNumericInput(session, paste0("effectif", i), value = if (i <= length(z$m)) z$m[i] else 0)
      updateNumericInput(session, paste0("cible", i), value = if (i <= length(z$x)) z$x[i] else 0)
    }
    updateRadioButtons(session, "remise", selected = z$remise)
  }, ignoreInit = TRUE)

  observeEvent(input$nb_couleurs, {
    nc <- input$nb_couleurs
    req(length(nc) == 1, is.finite(nc), nc == floor(nc), nc >= 2, nc <= 7)
    disponibles <- COULEURS[seq_len(nc)]
    for (id in c("couleur_cumul", "couleur_compare", "premiere_cond", "seconde_cond")) {
      ancien <- input[[id]]
      selection <- if (!is.null(ancien) && ancien %in% disponibles) ancien else disponibles[1]
      updateSelectInput(session, id, choices = disponibles, selected = selection)
    }
  })

  resultat_rouge <- function(x) paste0("\\color{#b22222}{\\mathbf{", latex_nombre(x), "}}")

  # ── Introduction ───────────────────────────────────────────────────────
  output$resume <- renderUI({v <- param(); pp(strong("Situation actuelle : "), v$n, " tirages ", if (v$remise == "avec") "avec remise" else "sans remise", ", dans une urne de ", fmt_entier(v$N), " billes. Loi : ", nom_loi(v), ".")})
  output$theorie <- renderUI({v <- param(); pp(strong("Situation actuelle : "), nom_loi(v), ".")})

  # ── Composition exacte ─────────────────────────────────────────────────
  output$calcul <- renderUI({
    v <- param(); lp <- log_exacte(v); prob <- exp(lp); actifs <- v$actifs
    if (impossible(v)) {
      return(tagList(pp(strong("Loi : "), nom_loi(v)), withMathJax(div(paste0("$$P(\\text{composition demandée})=", resultat_rouge(0), "$$"))), div(class = "alert alert-warning", raison_impossible(v)), pp("L’ordre des couleurs n’est pas imposé.")))
    }
    sous_precision <- prob == 0 && is.finite(lp)
    if (length(actifs) == 1) {
      formule <- "$$P(\\text{composition demandée})$$"
      detail <- "L’urne ne contient qu’une couleur et la composition demandée est possible : elle est certaine."
    } else if (v$remise == "avec" && length(actifs) == 2) {
      i <- actifs[1]; m <- v$m[i]; x <- v$x[i]
      formule <- paste0("$$P(X=",x,")=\\binom{",v$n,"}{",x,"}\\left(\\frac{",m,"}{",v$N,"}\\right)^{",x,"}\\left(1-\\frac{",m,"}{",v$N,"}\\right)^{",v$n-x,"}$$")
      detail <- paste0("X est le nombre de billes ", tolower(COULEURS[i]), "s. La cible de l’autre couleur est automatiquement déterminée par le nombre total de tirages.")
    } else if (v$remise == "sans" && length(actifs) == 2) {
      i <- actifs[1]; m <- v$m[i]; x <- v$x[i]
      formule <- paste0("$$P(X=",x,")=\\frac{\\binom{",m,"}{",x,"}\\binom{",v$N-m,"}{",v$n-x,"}}{\\binom{",v$N,"}{",v$n,"}}$$")
      detail <- paste0("X est le nombre de billes ", tolower(COULEURS[i]), "s ; les autres billes constituent la seconde couleur.")
    } else if (v$remise == "avec") {
      facteurs <- vapply(actifs, function(i) paste0("\\left(\\frac{",v$m[i],"}{",v$N,"}\\right)^{",v$x[i],"}"), character(1))
      denom <- paste0(v$x[actifs], "!", collapse = "\\,")
      formule <- paste0("$$P(\\boldsymbol X=\\boldsymbol x)=\\frac{",v$n,"!}{",denom,"}",paste(facteurs, collapse = "\\,"),"$$")
      detail <- paste0("Les facteurs suivent l’ordre des couleurs présentes : ", paste(COULEURS[actifs], collapse = ", "), ".")
    } else {
      facteurs <- vapply(actifs, function(i) paste0("\\binom{",v$m[i],"}{",v$x[i],"}"), character(1))
      formule <- paste0("$$P(\\boldsymbol X=\\boldsymbol x)=\\frac{",paste(facteurs, collapse = "\\,"),"}{\\binom{",v$N,"}{",v$n,"}}$$")
      detail <- paste0("Les facteurs suivent l’ordre des couleurs présentes : ", paste(COULEURS[actifs], collapse = ", "), ".")
    }
    formule <- sub("\\$\\$$", "", formule)
    formule <- if (sous_precision) paste0(formule, " = \\color{#b22222}{\\mathbf{>0}}$$") else paste0(formule, " = ", resultat_rouge(prob), "$$")
    tagList(pp(strong("Loi : "), nom_loi(v)),
      withMathJax(div(formule)),
      if (sous_precision) pp("Probabilité positive, mais inférieure à la précision numérique (log p = ", fmt(lp), ")."),
      pp(detail), pp("L’ordre des couleurs n’est pas imposé. Les fractions de la formule utilisent les effectifs exacts."))
  })
  output$composition <- renderTable({
    v <- param()
    data.frame(Couleur = COULEURS[seq_along(v$m)], Effectif = fmt_entier(v$m), Cible = fmt_entier(v$x),
               `Proportion dans l’urne` = fmt_v(v$m / v$N), check.names = FALSE)
  }, striped = TRUE, align = "lrrr")
  output$distribution <- renderPlot({
    v <- param(); validate(need(v$n <= 5000, "Le graphique est limité à 5 000 tirages par échantillon."))
    i <- v$actifs[1]; k <- 0:v$n; p <- marginale(v$m, i, v$n, v$remise)
    plot(k, p, type = "h", lwd = 3, col = "steelblue", yaxt = "n", xaxt = "n", ylim = c(0, max(p) * 1.12),
         xlab = paste("Nombre de billes de couleur", tolower(COULEURS[i])), ylab = "Probabilité",
         main = paste0("Distribution marginale de la première couleur présente (", tolower(COULEURS[i]), ")"))
    at <- pretty(c(0, max(p))); axis(2, at = at, labels = etiquettes_fr(at), las = 1); axe_entiers(k)
    if (v$x[i] <= v$n) {
      points(v$x[i], p[v$x[i] + 1], col = "firebrick", pch = 19, cex = 1.3)
      legend("topright", legend = "Cible de cette couleur", col = "firebrick", pch = 19, bty = "n")
    }
  })

  # ── Probabilités cumulées ──────────────────────────────────────────────
  cumul <- reactive({
    v <- param(); seuil <- input$seuil_cumul
    validate(need(length(seuil) == 1 && is.finite(seuil) && seuil >= 0 && seuil == floor(seuil), "Le nombre de billes doit être un entier positif ou nul."),
      need(v$n <= 5000, "Pour afficher la distribution, limitez l’échantillon à 5 000 tirages."))
    if (input$relation_cumul == "entre") {
      validate(need(length(input$borne_sup) == 1 && is.finite(input$borne_sup) && input$borne_sup >= seuil && input$borne_sup == floor(input$borne_sup), "La borne supérieure doit être un entier supérieur ou égal à la borne inférieure."))
    }
    i <- match(input$couleur_cumul, COULEURS[seq_along(v$m)]); req(!is.na(i))
    k <- 0:v$n
    masse <- marginale(v$m, i, v$n, v$remise)
    inclus <- switch(input$relation_cumul, egal = k == seuil, plus = k <= seuil, moins = k >= seuil,
      strict_moins = k < seuil, strict_plus = k > seuil, entre = k >= seuil & k <= input$borne_sup)
    list(v = v, i = i, k = k, masse = masse, inclus = inclus, probabilite = sum(masse[inclus]), couleur = COULEURS[i],
         seuil = seuil, borne_sup = input$borne_sup, relation = input$relation_cumul)
  })
  output$resultat_cumul <- renderUI({
    z <- cumul()
    valeurs <- z$k[z$inclus & z$masse > 0]
    description <- if (!length(valeurs)) "aucune valeur possible" else if (length(valeurs) == 1) as.character(valeurs) else paste(min(valeurs), "à", max(valeurs))
    condition <- switch(z$relation, egal = paste0("x=", z$seuil),
      plus = paste0("x\\le ", z$seuil), moins = paste0("x\\ge ", z$seuil),
      strict_moins = paste0("x<", z$seuil), strict_plus = paste0("x>", z$seuil),
      entre = paste0(z$seuil, "\\le x\\le ", z$borne_sup))
    terme <- if (z$v$remise == "avec") paste0("\\binom{", z$v$n, "}{x}\\left(\\frac{", z$v$m[z$i], "}{", z$v$N, "}\\right)^x\\left(1-\\frac{", z$v$m[z$i], "}{", z$v$N, "}\\right)^{", z$v$n, "-x}") else paste0("\\frac{\\binom{", z$v$m[z$i], "}{x}\\binom{", z$v$N-z$v$m[z$i], "}{", z$v$n, "-x}}{\\binom{", z$v$N, "}{", z$v$n, "}}")
    expr_math <- switch(z$relation, egal = paste0("X=", z$seuil),
      plus = paste0("X\\le ", z$seuil), moins = paste0("X\\ge ", z$seuil),
      strict_moins = paste0("X<", z$seuil), strict_plus = paste0("X>", z$seuil),
      entre = paste0(z$seuil, "\\le X\\le ", z$borne_sup))
    formule <- paste0("$$P(", expr_math, ")=\\sum_{\\substack{0\\le x\\le ", z$v$n, "\\\\", condition, "}}", terme, " = ", resultat_rouge(z$probabilite), "$$")
    mom <- moments_marginale(z$v$m, z$i, z$v$n, z$v$remise)
    tagList(withMathJax(div(formule)),
      pp("X : nombre de billes de couleur ", tolower(z$couleur), ". Valeurs possibles retenues : ", description, "."),
      pp("Loi marginale : ", if (z$v$remise == "avec") "binomiale" else "hypergéométrique", " ; nombre de tirages = ", z$v$n, "."),
      pp("Espérance = ", fmt(mom$esperance), " ; écart-type = ", fmt(mom$ecart_type), "."))
  })
  output$graphique_cumul <- renderPlot({
    z <- cumul(); cols <- ifelse(z$inclus, "#d35400", "#5596c5")
    plot(z$k, z$masse, type = "h", lwd = 4, col = cols, yaxt = "n", xaxt = "n", ylim = c(0, max(z$masse) * 1.12),
         xlab = paste("Nombre de billes de couleur", tolower(z$couleur)), ylab = "Probabilité",
         main = "Distribution du nombre de billes de la couleur étudiée")
    at <- pretty(c(0, max(z$masse))); axis(2, at = at, labels = etiquettes_fr(at), las = 1); axe_entiers(z$k)
    legend("topright", legend = c("Valeurs retenues", "Autres valeurs"), col = c("#d35400", "#5596c5"), lwd = 4, bty = "n")
  })

  # ── Comparer les tirages ───────────────────────────────────────────────
  comparaison <- reactive({
    v <- urne(); n <- input$n_compare
    validate(need(length(n) == 1 && is.finite(n) && n >= 1 && n == floor(n) && n <= v$N && n <= 5000,
      "Pour comparer les deux modes, choisissez un nombre entier de tirages entre 1 et le plus petit de la taille de l’urne et 5 000."))
    i <- match(input$couleur_compare, COULEURS[seq_along(v$m)]); req(!is.na(i))
    list(v = v, n = n, i = i, k = 0:n, avec = marginale(v$m, i, n, "avec"), sans = marginale(v$m, i, n, "sans"), p = v$m[i] / v$N)
  })
  output$resume_compare <- renderUI({
    z <- comparaison()
    tagList(pp("Couleur : ", strong(COULEURS[z$i]), " ; proportion initiale : ", fmt(z$p),
      " ; tirages : ", z$n, " sur une urne de ", fmt_entier(z$v$N), " billes."),
      pp("Avec remise : loi binomiale. Sans remise : loi hypergéométrique. Lorsque la couleur est absente ou constitue toute l’urne, ces distributions sont dégénérées."))
  })
  output$graphique_compare <- renderPlot({
    z <- comparaison(); haut <- max(c(z$avec, z$sans))
    plot(z$k, z$avec, type = "o", pch = 16, col = "#2471a3", lwd = 2, yaxt = "n", xaxt = "n",
      ylim = c(0, haut * 1.15), xlab = paste("Nombre de billes de couleur", tolower(COULEURS[z$i])),
      ylab = "Probabilité", main = "Distributions marginales")
    at <- pretty(c(0, haut * 1.15)); axis(2, at = at, labels = etiquettes_fr(at), las = 1); axe_entiers(z$k)
    lines(z$k, z$sans, type = "o", pch = 1, col = "#c0392b", lwd = 2, lty = 2)
    legend("topright", legend = c("Avec remise (binomiale)", "Sans remise (hypergéométrique)"), col = c("#2471a3", "#c0392b"),
      pch = c(16, 1), lty = c(1, 2), lwd = 2, bty = "n")
  })
  output$stats_compare <- renderTable({
    z <- comparaison()
    a <- moments_marginale(z$v$m, z$i, z$n, "avec"); s <- moments_marginale(z$v$m, z$i, z$n, "sans")
    data.frame(Tirage = c("Avec remise", "Sans remise"), Espérance = fmt_v(c(a$esperance, s$esperance), 4),
      Variance = fmt_v(c(a$variance, s$variance), 4), `Écart-type` = fmt_v(c(a$ecart_type, s$ecart_type), 4), check.names = FALSE)
  }, striped = TRUE, align = "lrrr")

  # ── Probabilité conditionnelle ─────────────────────────────────────────
  # Affiche une probabilité, avec sa fraction si la case est cochée.
  pf <- function(num, den) {
    val <- fmt(num / den, if (isTRUE(input$fractions_cond)) 4 else 6)
    if (isTRUE(input$fractions_cond) && den > 0) paste0(fmt_frac(num, den), " <span class='etiquette-frac'>= ", val, "</span>") else val
  }
  choix_cond <- reactive({
    v <- urne()
    i <- match(input$premiere_cond, COULEURS[seq_along(v$m)]); j <- match(input$seconde_cond, COULEURS[seq_along(v$m)])
    req(!is.na(i), !is.na(j))
    list(v = v, i = i, j = j, d = deux_tirages(v$m, v$remise, i, j))
  })
  joint_cond <- reactive({
    v <- urne()
    validate(need(v$remise == "avec" || v$N >= 2, "Sans remise, il faut au moins deux billes pour effectuer deux tirages."))
    conjoint_deux(v$m, v$remise)
  })

  output$resultat_cond <- renderUI({
    z <- choix_cond(); a <- COULEURS[z$i]; b <- COULEURS[z$j]; v <- z$v
    if (!z$d$possible && z$d$raison == "billes") return(div(class = "alert alert-warning", "Sans remise, l’urne ne contient pas assez de billes pour effectuer deux tirages."))
    if (!z$d$possible) return(div(class = "alert alert-warning", paste0("La couleur ", tolower(a), " est absente : l’événement conditionnant A est impossible. La probabilité conditionnelle n’est pas définie. La probabilité de la séquence est 0.")))
    d <- z$d
    tagList(
      div(class = "alert alert-info",
        pp(strong("Premier tirage : "), "P(A) = P(", a, " au 1er) = ", HTML(pf(v$m[z$i], v$N)), "."),
        h4(HTML(paste0("P(", b, " au 2e | ", a, " au 1er) = ", pf(d$apres[z$j], d$N2)))),
        pp(HTML(paste0("P(", a, " puis ", b, ") = P(A) × P(B | A) = ", fmt(d$p1), " × ", fmt(d$p2), " = <strong>", pf(v$m[z$i] * d$apres[z$j], v$N * d$N2), "</strong>."))),
        pp(if (v$remise == "avec") "Avec remise, la bille est replacée : la composition de l’urne ne change pas, et P(B | A) est la proportion initiale de la couleur B."
          else paste0("Sans remise, la bille ", tolower(a), " tirée au premier tirage n’est pas replacée : il reste ", fmt_entier(d$N2), " billes, dont ", fmt_entier(d$apres[z$j]), " de couleur ", tolower(b), "."))))
  })

  output$table_cond <- renderUI({
    z <- choix_cond(); req(z$d$possible); v <- z$v; d <- z$d; k <- length(v$m)
    df <- data.frame(
      Couleur = COULEURS[seq_len(k)],
      `Billes au départ` = fmt_entier(v$m),
      `P(au 1er tirage)` = vapply(seq_len(k), function(r) pf(v$m[r], v$N), character(1)),
      `Billes après le 1er tirage (A obtenue)` = fmt_entier(d$apres),
      `P(au 2e tirage | A)` = vapply(seq_len(k), function(r) pf(d$apres[r], d$N2), character(1)),
      check.names = FALSE)
    df <- rbind(df, data.frame(Couleur = "Total", `Billes au départ` = fmt_entier(v$N), `P(au 1er tirage)` = "1",
      `Billes après le 1er tirage (A obtenue)` = fmt_entier(d$N2), `P(au 2e tirage | A)` = "1", check.names = FALSE))
    cl <- matrix("", nrow(df), ncol(df))
    cl[z$i, 2:3] <- "cel-ligne"; cl[z$i, 4] <- "cel-ligne"
    cl[z$j, 5] <- "cel-choisie"
    cl[nrow(df), ] <- "cel-total"
    tagList(
      table_html(df, cl),
      div(class = "aide-tableau",
        HTML(paste0("<strong>Comment lire ce tableau.</strong> Les deux premières colonnes de probabilités décrivent l’urne <em>avant</em> le premier tirage : chaque probabilité est le nombre de billes de la couleur divisé par le total (", fmt_entier(v$N), "). ",
          "La ligne bleue est la couleur A obtenue au premier tirage. ",
          if (v$remise == "sans") paste0("Sans remise, elle perd une bille : ", fmt_entier(v$m[z$i]), " devient ", fmt_entier(d$apres[z$i]), ", et le total passe à ", fmt_entier(d$N2), ". ")
          else "Avec remise, la bille est replacée : les effectifs et le total ne changent pas. ",
          "La dernière colonne donne alors les probabilités du deuxième tirage <em>sachant</em> A ; la case orange est P(B | A). Chaque colonne de probabilités totalise 1."))))
  })

  output$arbre_cond <- renderPlot({
    v <- urne(); joint_cond()
    i <- match(input$premiere_cond, COULEURS[seq_along(v$m)]); req(!is.na(i))
    j_sel <- match(input$seconde_cond, COULEURS[seq_along(v$m)])
    k <- length(v$m); y <- seq(0.84, 0.10, length.out = k)
    par(mar = c(0.8, 0.8, 1.2, 0.8))
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
    text(0.02, 0.5, "Départ", adj = 0, font = 2, cex = 1.1)
    text(0.27, 0.96, "Premier tirage : P(A)", font = 2, cex = 1.05)
    text(0.66, 0.96, "Deuxième tirage : P(B | A)", font = 2, cex = 1.05)
    text(0.91, 0.96, "Chemin : P(A puis B)", font = 2, cex = 1.05)
    for (j in seq_len(k)) {
      segments(0.09, 0.5, 0.17, y[j], col = if (j == i) "#c0392b" else "#84929e", lwd = if (j == i) 2.5 else 1.2)
      text(0.18, y[j], paste0(COULEURS[j], " (", fmt(v$m[j] / v$N, 3), ")"), adj = 0,
        col = if (j == i) "#a93226" else "#283747", font = if (j == i) 2 else 1, cex = 1.0)
    }
    if (v$m[i] == 0) {
      text(0.66, 0.5, "Premier tirage impossible :\ncouleur absente de l’urne", cex = 1.0)
    } else {
      apres <- apres_premier(v$m, i, v$remise)
      fin_libelle <- 0.18 + strwidth(paste0(COULEURS[i], " (", fmt(v$m[i] / v$N, 3), ")"), cex = 1.0, font = 2) + 0.01
      segments(fin_libelle, y[i], 0.42, y[i], col = "#c0392b", lwd = 1.5, lty = 3)
      # Deuxième niveau regroupé autour de la branche choisie, pour qu'aucun
      # nœud du deuxième tirage ne soit aligné avec un nœud du premier.
      ecart <- min(0.10, 0.74 / k)
      y2 <- y[i] - (seq_len(k) - (k + 1) / 2) * ecart
      if (max(y2) > 0.88) y2 <- y2 - (max(y2) - 0.88)
      if (min(y2) < 0.06) y2 <- y2 + (0.06 - min(y2))
      for (j in seq_len(k)) {
        surligne <- !is.na(j_sel) && j == j_sel
        segments(0.42, y[i], 0.55, y2[j], col = if (surligne) "#d35400" else "#2471a3", lwd = if (surligne) 2.5 else 1.3)
        text(0.56, y2[j], paste0(COULEURS[j], " (", fmt(apres[j] / sum(apres), 3), ")"), adj = 0, cex = 1.0,
             font = if (surligne) 2 else 1)
        text(0.84, y2[j], fmt((v$m[i] / v$N) * apres[j] / sum(apres), 3), adj = 0, cex = 1.0,
             col = if (surligne) "#d35400" else "#283747", font = if (surligne) 2 else 1)
      }
    }
  }, res = 96)

  output$table_joint <- renderUI({
    v <- urne(); jc <- joint_cond(); k <- length(v$m)
    i <- match(input$premiere_cond, COULEURS[seq_len(k)]); j <- match(input$seconde_cond, COULEURS[seq_len(k)])
    req(!is.na(i), !is.na(j))
    cellules <- matrix(vapply(seq_len(k * k), function(t) { r <- (t - 1) %% k + 1; c <- (t - 1) %/% k + 1; pf(jc$num[r, c], jc$den) }, character(1)), k, k)
    ligne_tot <- vapply(seq_len(k), function(c) pf(sum(jc$num[, c]), jc$den), character(1))
    col_tot   <- vapply(seq_len(k), function(r) pf(sum(jc$num[r, ]), jc$den), character(1))
    df <- data.frame(`1er tirage \\ 2e tirage` = c(COULEURS[seq_len(k)], "Total : P(B au 2e)"),
                     rbind(cellules, ligne_tot), c(col_tot, "1"), check.names = FALSE, stringsAsFactors = FALSE)
    names(df) <- c("1er tirage ↓ / 2e tirage →", COULEURS[seq_len(k)], "Total : P(A au 1er)")
    cl <- matrix("", k + 1, k + 2)
    cl[seq_len(k), j + 1] <- "cel-colonne"; cl[k + 1, j + 1] <- "cel-colonne cel-total"
    cl[i, j + 1] <- "cel-choisie"
    cl[k + 1, -c(1, j + 1)] <- "cel-total"; cl[seq_len(k + 1), k + 2] <- "cel-total"
    tagList(
      table_html(df, cl),
      div(class = "aide-tableau",
        HTML(paste0("<strong>Comment lire ce tableau.</strong> Chaque case est la probabilité d’une séquence de deux tirages : la couleur de la <em>ligne</em> au premier tirage <em>et</em> celle de la <em>colonne</em> au deuxième. ",
          "Elle s’obtient en multipliant P(ligne au 1er) par P(colonne au 2e | ligne au 1er), ce qui revient à ",
          if (v$remise == "avec") paste0("(billes de la ligne × billes de la colonne) / ", fmt_entier(v$N), "². ")
          else paste0("(billes de la ligne × billes de la colonne) / (", fmt_entier(v$N), " × ", fmt_entier(v$N - 1), "), sauf sur la diagonale, où l’on compte billes × (billes − 1) parce que la même couleur a perdu une bille. "),
          "La case orange foncé est la séquence choisie, A puis B. ",
          "La dernière colonne additionne chaque ligne : on retrouve P(A au 1er). La dernière ligne additionne chaque colonne : c’est la <strong>formule des probabilités totales</strong>, qui donne P(B au 2e) en réunissant tous les chemins qui finissent par B (colonne orange clair). L’ensemble des cases totalise 1."))))
  })

  output$resultat_bayes <- renderUI({
    v <- urne(); jc <- joint_cond(); k <- length(v$m)
    i <- match(input$premiere_cond, COULEURS[seq_len(k)]); j <- match(input$seconde_cond, COULEURS[seq_len(k)])
    req(!is.na(i), !is.na(j))
    tot <- sum(jc$num[, j])
    if (tot == 0) return(div(class = "alert alert-warning", paste0("La couleur ", tolower(COULEURS[j]), " est impossible au deuxième tirage : la probabilité conditionnelle inverse n’est pas définie.")))
    tagList(
      pp(HTML(paste0("Supposons que l’on connaisse seulement la couleur du <strong>deuxième</strong> tirage, B = ", tolower(COULEURS[j]),
        ". Quelle est la probabilité que le premier ait été A = ", tolower(COULEURS[i]), " ?"))),
      div(class = "alert alert-info",
        pp(HTML(paste0("Probabilité totale : P(", COULEURS[j], " au 2e) = somme de la colonne ", COULEURS[j], " = <strong>", pf(tot, jc$den), "</strong>."))),
        h4(HTML(paste0("P(", COULEURS[i], " au 1er | ", COULEURS[j], " au 2e) = P(", COULEURS[i], " puis ", COULEURS[j], ") / P(", COULEURS[j], " au 2e) = ",
          fmt(jc$prob[i, j]), " / ", fmt(tot / jc$den), " = ", pf(jc$num[i, j], tot))))))
  })

  output$table_bayes <- renderUI({
    v <- urne(); jc <- joint_cond(); k <- length(v$m)
    i <- match(input$premiere_cond, COULEURS[seq_len(k)]); j <- match(input$seconde_cond, COULEURS[seq_len(k)])
    req(!is.na(i), !is.na(j))
    tot <- sum(jc$num[, j]); req(tot > 0)
    b <- COULEURS[j]
    cond_b <- vapply(seq_len(k), function(r) {
      if (v$m[r] == 0) return("—")
      a <- apres_premier(v$m, r, v$remise); pf(a[j], sum(a))
    }, character(1))
    df <- data.frame(
      `Couleur au 1er tirage (A)` = COULEURS[seq_len(k)],
      `P(A) : avant de connaître B` = vapply(seq_len(k), function(r) pf(v$m[r], v$N), character(1)),
      `P(B | A)` = cond_b,
      `P(A puis B) = P(A) × P(B | A)` = vapply(seq_len(k), function(r) pf(jc$num[r, j], jc$den), character(1)),
      `P(A | B) : après avoir vu B` = vapply(seq_len(k), function(r) pf(jc$num[r, j], tot), character(1)),
      check.names = FALSE)
    names(df) <- gsub("B", b, names(df), fixed = TRUE)
    df <- rbind(df, setNames(data.frame("Total", "1", "", pf(tot, jc$den), "1"), names(df)))
    cl <- matrix("", nrow(df), ncol(df)); cl[i, ] <- "cel-ligne"; cl[i, 5] <- "cel-choisie"; cl[nrow(df), ] <- "cel-total"
    tagList(
      table_html(df, cl),
      div(class = "aide-tableau",
        HTML(paste0("<strong>Comment lire ce tableau.</strong> Chaque ligne est un chemin possible qui se termine par ", tolower(b), " au deuxième tirage. ",
          "La colonne P(A puis ", b, ") reprend la colonne ", b, " du tableau conjoint ; son total est P(", b, " au 2e). ",
          "La dernière colonne divise chaque chemin par ce total : elle donne la probabilité de chaque couleur au premier tirage <em>une fois qu’on sait</em> que le deuxième est ", tolower(b), ". ",
          "Comparez-la à la deuxième colonne, qui donne ces probabilités <em>avant</em> de connaître le deuxième tirage. ",
          if (v$remise == "avec") "Avec remise, les deux colonnes sont identiques : les tirages sont indépendants, et observer le deuxième n’apprend rien sur le premier."
          else paste0("Sans remise, elles diffèrent : savoir que le deuxième est ", tolower(b), " rend un premier tirage de cette même couleur un peu moins probable, puisqu’il aurait retiré une bille ", tolower(b), " de l’urne, et rend les autres couleurs un peu plus probables."),
          " La dernière colonne totalise 1."))))
  })

  # ── Tirages pas à pas ──────────────────────────────────────────────────
  parcours <- reactiveVal(NULL)
  message_pas <- reactiveVal(NULL)

  observeEvent(input$commencer_pas, {
    v <- tryCatch(param(), error = function(e) NULL)
    g <- input$graine_pas
    if (is.null(v)) { message_pas("Les paramètres de l’urne ou les cibles ne sont pas valides : corrigez-les dans la barre latérale."); return() }
    if (!(length(g) == 1 && is.finite(g) && g >= 1 && g <= .Machine$integer.max && g == floor(g))) { message_pas("La graine doit être un entier positif valide."); return() }
    if (v$n > 100) { message_pas(paste0("Pour l’exploration pas à pas, limitez l’échantillon à 100 tirages (somme actuelle des cibles : ", fmt_entier(v$n), ").")); return() }
    message_pas(NULL)
    parcours(list(parametres = v, graine = g, tirages = preparer_parcours(v, g), revele = 0L))
  })
  parcours_a_jour <- function(e) {
    v <- tryCatch(param(), error = function(err) NULL)
    !is.null(v) && identical(v, e$parametres) && identical(as.numeric(input$graine_pas), as.numeric(e$graine))
  }
  observeEvent(input$suivant_pas, {
    e <- parcours(); req(e)
    if (!parcours_a_jour(e)) return()
    if (e$revele < e$parametres$n) { e$revele <- e$revele + 1L; parcours(e) }
  })
  observeEvent(input$tout_pas, {
    e <- parcours(); req(e)
    if (!parcours_a_jour(e)) return()
    e$revele <- e$parametres$n; parcours(e)
  })

  output$message_pas <- renderUI({ m <- message_pas(); if (!is.null(m)) div(class = "alert alert-danger", m) })

  output$etat_pas <- renderUI({
    e <- parcours()
    if (is.null(e)) return(pp("Cliquez sur « Commencer » pour préparer une expérience."))
    tagList(if (!parcours_a_jour(e)) div(class = "alert alert-warning", "Les paramètres ont changé : cliquez sur « Commencer » pour préparer une nouvelle expérience avec les nouveaux réglages."),
      pp(strong("Tirages révélés : "), e$revele, " sur ", e$parametres$n, " ; ", if (e$parametres$remise == "avec") "avec remise" else "sans remise", " ; graine ", e$graine, "."),
      if (e$revele == e$parametres$n) pp(strong("Expérience terminée.")))
  })

  output$urne_pas <- renderPlot({
    e <- parcours(); req(e); v <- e$parametres
    st <- etat_parcours(v, e$tirages, e$revele)
    haut <- max(1, v$m) * 1.15
    par(mar = c(6, 4.5, 3, 1))
    b <- barplot(st$restants, names.arg = COULEURS[seq_along(st$restants)], col = TEINTES[seq_along(st$restants)],
      border = "gray35", ylab = "Nombre de billes", main = "Billes dans l’urne avant le prochain tirage",
      ylim = c(0, haut), las = 2, cex.names = 0.9)
    text(b, st$restants, labels = fmt_entier(st$restants), pos = 3, cex = 0.9)
  })

  output$prob_pas <- renderUI({
    e <- parcours(); req(e); v <- e$parametres
    st <- etat_parcours(v, e$tirages, e$revele); total <- sum(st$restants); fini <- e$revele == v$n
    k <- length(v$m)
    df <- data.frame(Couleur = COULEURS[seq_len(k)],
      `Billes dans l’urne` = fmt_entier(st$restants),
      `P(prochain tirage)` = if (fini || total == 0) rep("—", k) else vapply(seq_len(k), function(r) paste0(fmt_frac(st$restants[r], total), " <span class='etiquette-frac'>= ", fmt(st$restants[r] / total), "</span>"), character(1)),
      `Déjà tirées` = fmt_entier(st$tirees), Cible = fmt_entier(v$x), check.names = FALSE)
    df <- rbind(df, data.frame(Couleur = "Total", `Billes dans l’urne` = fmt_entier(total), `P(prochain tirage)` = if (fini) "—" else "1",
      `Déjà tirées` = fmt_entier(e$revele), Cible = fmt_entier(v$n), check.names = FALSE))
    cl <- matrix("", nrow(df), ncol(df)); cl[nrow(df), ] <- "cel-total"
    if (e$revele > 0) cl[e$tirages[e$revele], ] <- "cel-dernier"
    tagList(
      table_html(df, cl, legende = if (fini) "État final de l’urne" else paste0("Avant le tirage ", e$revele + 1)),
      div(class = "aide-tableau",
        HTML(paste0("<strong>Comment lire ce tableau.</strong> Il décrit l’urne <em>avant le prochain tirage</em>. La probabilité de chaque couleur est son nombre de billes divisé par le total. ",
          if (e$revele > 0) paste0("La ligne verte est la couleur obtenue au dernier tirage (", tolower(COULEURS[e$tirages[e$revele]]), "). ") else "",
          if (v$remise == "avec") "Avec remise, les billes tirées sont replacées : la colonne « Billes dans l’urne » et les probabilités ne changent jamais."
          else "Sans remise, chaque bille tirée quitte l’urne : son effectif diminue de 1, le total aussi, et toutes les probabilités sont recalculées.",
          " La colonne « Déjà tirées » compte les couleurs obtenues jusqu’ici ; comparez-la à la colonne « Cible »."))))
  })

  output$sequence_pas <- renderUI({
    e <- parcours(); req(e, e$revele > 0); v <- e$parametres
    h <- historique_parcours(v, e$tirages, e$revele)
    st <- etat_parcours(v, e$tirages, e$revele)
    log_seq <- tail(h$log_seq, 1); ps <- exp(log_seq)
    txt_seq <- if (ps == 0) paste0("très petite (log p = ", fmt(log_seq), ")") else fmt(ps)
    l_ordres <- log_nb_ordres(st$tirees); nb_ordres <- exp(l_ordres)
    p_comp <- exp(l_ordres + log_seq)
    obtenue <- texte_composition(st$tirees)
    txt_ordres <- if (nb_ordres < 1e15) fmt_entier(round(nb_ordres)) else fmt(nb_ordres)
    atteinte <- all(st$tirees == v$x)
    tagList(h4("Probabilité de la séquence révélée"),
      pp(HTML(paste0("Probabilité d’obtenir exactement ces couleurs, <strong>dans cet ordre</strong> : <strong>", txt_seq,
        "</strong>. C’est le dernier nombre de l’historique ci-dessous : le produit des probabilités de chaque tirage, calculées juste avant celui-ci."))),
      pp(HTML(paste0("Composition obtenue jusqu’ici : ", obtenue, ". Elle peut être obtenue dans <strong>", txt_ordres,
        "</strong> ordre", if (nb_ordres > 1) "s" else "", " différent", if (nb_ordres > 1) "s" else "", ", qui ont tous la même probabilité. ",
        "La probabilité d’obtenir cette composition <strong>dans n’importe quel ordre</strong> en ", e$revele, " tirage", if (e$revele > 1) "s" else "",
        " est donc ", txt_ordres, " × ", txt_seq, " = <strong>", fmt(p_comp), "</strong>."))),
      if (e$revele == v$n) div(class = if (atteinte) "alert alert-success" else "alert alert-warning",
        paste0("Fin de l’expérience : la composition cible (", texte_composition(v$x), ") ", if (atteinte) "est atteinte." else "n’est pas atteinte.",
        " Avant de commencer, la probabilité de l’atteindre était de ", fmt(exacte(v)), ".")))
  })

  output$historique_pas <- renderUI({
    e <- parcours(); req(e, e$revele > 0); v <- e$parametres
    h <- historique_parcours(v, e$tirages, e$revele)
    df <- data.frame(Tirage = as.character(h$tirage), Couleur = COULEURS[h$couleur],
      `Billes de cette couleur / total, avant le tirage` = fmt_frac(h$bonnes, h$total),
      `P(cette couleur, avant le tirage)` = fmt_v(h$p),
      `P(séquence jusqu’ici)` = vapply(h$log_seq, function(l) { x <- exp(l); if (x == 0) paste0("log p = ", fmt(l)) else fmt(x) }, character(1)),
      check.names = FALSE)
    cl <- matrix("", nrow(df), ncol(df)); cl[nrow(df), ] <- "cel-dernier"
    tagList(h4("Historique des tirages"),
      table_html(df, cl),
      div(class = "aide-tableau",
        HTML(paste0("<strong>Comment lire ce tableau.</strong> Chaque ligne est un tirage. La troisième colonne rappelle combien de billes de la couleur obtenue se trouvaient dans l’urne, sur le total, <em>juste avant</em> ce tirage ; la quatrième en est la probabilité. ",
          "La dernière colonne multiplie ces probabilités depuis le premier tirage : c’est la probabilité de la séquence révélée jusqu’à cette ligne. ",
          if (v$remise == "avec") "Avec remise, le total reste toujours le même." else "Sans remise, le total diminue de 1 à chaque ligne."))))
  })

  # ── Simulation ─────────────────────────────────────────────────────────
  sim <- eventReactive(input$simuler, {
    v <- param(); B <- input$essais; graine <- input$graine
    validate(need(length(B) == 1 && is.finite(B) && B >= 1 && B <= 100000 && B == floor(B), "Le nombre de répétitions doit être un entier entre 1 et 100 000."),
      need(length(graine) == 1 && is.finite(graine) && graine >= 1 && graine <= .Machine$integer.max && graine == floor(graine), "La graine doit être un entier positif valide."),
      need(B * v$n <= 5000000, "Réduisez le nombre de répétitions ou la taille de l’échantillon : leur produit ne peut dépasser 5 000 000."))
    succes_individuels <- simuler_urne(v, B, graine)
    list(B = B, graine = graine, succes = sum(succes_individuels), p = mean(succes_individuels),
      exacte = exacte(v), impossible = impossible(v), log_exacte = log_exacte(v), parametres = v,
      cumuls = cumsum(succes_individuels))
  })

  output$convergence <- renderPlot({
    req(input$simuler > 0); s <- sim(); pas <- input$pas_graphique
    validate(need(length(pas) == 1 && is.finite(pas) && pas >= 1 && pas == floor(pas), "L’étape doit être un entier positif."))
    etapes <- if (pas <= s$B) seq(from = pas, to = s$B, by = pas) else numeric(0)
    etapes <- unique(c(etapes, s$B))
    frequences <- s$cumuls[etapes] / etapes
    y_lim <- range(c(frequences, s$exacte)); marge <- max(diff(y_lim) * 0.12, 0.02)
    y_lim <- c(max(0, y_lim[1] - marge), min(1, y_lim[2] + marge))
    x_lim <- if (length(etapes) == 1) { if (isTRUE(input$echelle_log)) c(max(0.5, etapes[1] / 2), etapes[1] * 2) else c(max(0, etapes[1] - 1), etapes[1] + 1) } else range(etapes)
    plot(etapes, frequences, type = "o", pch = 16, cex = if (length(etapes) > 200) 0.3 else 0.7,
      col = "#2471a3", lwd = 2, ylim = y_lim, xlim = x_lim, yaxt = "n",
      log = if (isTRUE(input$echelle_log)) "x" else "",
      xlab = "Nombre de répétitions", ylab = "Fréquence cumulée",
      main = "Évolution de la fréquence simulée")
    at <- pretty(y_lim); axis(2, at = at, labels = etiquettes_fr(at), las = 1)
    abline(h = s$exacte, col = "#c0392b", lty = 2, lwd = 2)
    legend("topright", legend = c("Fréquence cumulée", "Probabilité exacte"),
      col = c("#2471a3", "#c0392b"), lty = c(1, 2), bty = "n")
  })

  output$resultat_sim <- renderUI({
    if (input$simuler == 0) return(pp("Choisissez les paramètres, puis cliquez sur « Lancer la simulation »."))
    s <- sim()
    v <- tryCatch(param(), error = function(e) NULL)
    perime <- is.null(v) || !identical(v, s$parametres) || !identical(as.numeric(input$essais), as.numeric(s$B)) || !identical(as.numeric(input$graine), as.numeric(s$graine))
    ic <- wilson(s$succes, s$B)
    statut <- if (s$impossible) "La composition demandée est impossible : sa probabilité exacte est nulle." else if (s$succes == 0) "Aucun succès observé : la composition est pourtant possible." else NULL
    p_exacte <- if (s$exacte == 0 && is.finite(s$log_exacte)) paste0("positive mais trop petite pour être représentée ; log(p) = ", fmt(s$log_exacte)) else fmt(s$exacte)
    tagList(if (perime) div(class = "alert alert-warning", "Les paramètres de l’urne, le nombre de répétitions ou la graine ont changé depuis la simulation. Relancez-la pour les prendre en compte."),
      pp(strong("Résultats de la simulation lancée : "), fmt_entier(s$succes), " succès sur ", fmt_entier(s$B), " répétitions (graine ", s$graine, ")."),
      h3(paste("Fréquence simulée :", fmt(s$p))), pp("Probabilité exacte pour cette simulation : ", p_exacte, ". Écart : ", fmt(s$p - s$exacte), "."),
      if (!s$impossible) pp("Intervalle de confiance de Wilson à 95 % pour la probabilité estimée : [", fmt(ic[["inf"]]), " ; ", fmt(ic[["sup"]]), "]."),
      if (!is.null(statut)) pp(strong(statut)),
      pp("La fréquence est cumulée depuis la première répétition, puis affichée à chaque étape et à la fin. La ligne rouge indique la probabilité exacte."),
      if (!s$impossible) pp("Un événement rare peut ne jamais apparaître, même lorsque sa probabilité est positive."))
  })
}

shinyApp(ui, server)
