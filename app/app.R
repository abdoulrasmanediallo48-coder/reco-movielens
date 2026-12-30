library(shiny)
library(Matrix)

M <- readRDS("modele.rds")
test <- read.csv("journal_test.csv")
divers <- read.csv("journal_diversite.csv")
films <- setNames(seq_along(M$titres), M$titres)
rang_pop <- order(-M$nb)

recommander <- function(choix, methode, variete, niche, k = 10) {
  auto <- methode == "auto"
  voisins <- methode == "voisins" || (auto && length(choix) >= 10)
  score <- if (voisins && length(choix)) {
    colSums(M$Sk[choix, , drop = FALSE])
  } else M$nb
  score <- score / M$nb^niche
  score[choix] <- -Inf
  cand <- head(order(-score, -M$nb), 100)
  cand <- cand[is.finite(score[cand])]
  s <- score[cand] / max(score[cand], 1e-12)
  sim <- tcrossprod(M$G[cand, ])
  pris <- integer(0)
  while (length(pris) < min(k, length(cand))) {
    pena <- if (length(pris)) apply(sim[, pris, drop = FALSE], 1, max) else 0
    val <- (1 - variete) * s - variete * pena
    val[pris] <- -Inf
    pris <- c(pris, which.max(val))
  }
  list(films = cand[pris], voisins = voisins)
}

expliquer <- function(j, choix, voisins) {
  if (voisins && length(choix)) {
    w <- M$Sk[choix, j]
    proches <- choix[order(-w)][seq_len(min(2, sum(w > 0)))]
    if (length(proches))
      return(paste("Proche de", paste(M$titres[proches], collapse = " et ")))
  }
  paste("Aimé par", M$nb[j], "personnes de l'échantillon")
}

style <- "
  body { background:#f7f9fa; color:#14232b; font-family:Georgia,serif; }
  h2 { color:#0f5c6e; margin-bottom:4px; }
  .reco { background:#fff; border-left:4px solid #0f5c6e; padding:8px 12px; margin:8px 0; }
  .reco b { display:block; } .reco span { color:#566a73; font-size:14px; }
"

ui <- fluidPage(
  tags$head(tags$style(HTML(style))),
  titlePanel("Quel film regarder ?"),
  tabsetPanel(
    tabPanel("Recommandations", br(), sidebarLayout(
      sidebarPanel(
        selectizeInput("choix", "Films que vous avez aimés", choices = NULL, multiple = TRUE),
        radioButtons("methode", "Méthode",
          c("Automatique" = "auto", "Films voisins" = "voisins", "Films populaires" = "pop")),
        sliderInput("variete", "Variété des genres", 0, 0.8, 0, 0.1),
        sliderInput("niche", "Favoriser les films moins connus", 0, 0.8, 0, 0.1),
        helpText("En mode automatique, les films populaires sont proposés",
                 "tant que moins de 10 films sont choisis.")),
      mainPanel(textOutput("resume"), uiOutput("liste")))),
    tabPanel("Précision et variété", br(),
      plotOutput("compromis", height = 380),
      h4("Résultats sur la période de test (intervalles à 95 %)"),
      tableOutput("test")),
    tabPanel("Longue traîne", br(),
      plotOutput("traine", height = 380),
      p("Les points montrent où se placent vos recommandations."))
  )
)

server <- function(input, output, session) {
  updateSelectizeInput(session, "choix", choices = films, server = TRUE)

  res <- reactive(recommander(as.integer(input$choix), input$methode,
                              input$variete, input$niche))

  output$resume <- renderText({
    j <- res()$films
    s <- tcrossprod(M$G[j, ])
    paste0("Variété : ", round(1 - mean(s[upper.tri(s)]), 2),
           ". Popularité moyenne : ", round(mean(M$nb[j])), " personnes.")
  })

  output$liste <- renderUI({
    r <- res()
    lapply(r$films, function(j) div(class = "reco", tags$b(M$titres[j]),
      tags$span(expliquer(j, as.integer(input$choix), r$voisins))))
  })

  output$compromis <- renderPlot({
    plot(divers$diversite, divers$ndcg, pch = 19, col = "#0f5c6e",
         xlab = "Diversité des genres", ylab = "NDCG@10 (validation)",
         xlim = range(divers$diversite) + c(-0.03, 0.03),
         ylim = range(divers$ndcg) + c(-0.01, 0.01))
    text(divers$diversite, divers$ndcg, divers$modele, pos = 3)
  })

  output$test <- renderTable(
    test[!grepl(" - ", test$modele), ], digits = 3)

  output$traine <- renderPlot({
    plot(M$nb[rang_pop], type = "l", log = "y", col = "#566a73",
         xlab = "Films classés du plus au moins populaire",
         ylab = "Nombre de personnes qui l'ont aimé")
    j <- res()$films
    points(match(j, rang_pop), M$nb[j], pch = 19, col = "#c2410c")
  })
}

shinyApp(ui, server)
