library(shiny)
library(ggplot2)
library(bundle)


bundled_model <- readRDS("modele_bundle.rds")
modele <- bundle::unbundle(bundled_model)

tarification <- function(age_moyen, secteur, garantie, region, nb_assures, chargement = 0.2) {
  
  new <- data.frame(
    age_moyen = age_moyen,
    secteur = factor(secteur, levels = c("Services", "Industrie", "BTP", "Public")),
    garantie = factor(garantie, levels = c("Basique", "Standard", "Premium")),
    region = factor(region, levels = c("northeast", "northwest", "southeast", "southwest"))
  )
  
  cout_moyen <- predict(modele, newdata = new, type = "response")
  cout_total <- cout_moyen * nb_assures
  prime <- cout_total * (1 + chargement)
  
  list(
    cout_moyen = as.numeric(cout_moyen),
    cout_total = as.numeric(cout_total),
    prime = as.numeric(prime),
    prime_par_assure = as.numeric(prime / nb_assures),
    prime_mensuelle = as.numeric((prime / nb_assures) / 12)
  )
}

decision <- function(cout_total, prime) {
  sp <- cout_total / prime
  
  if (sp < 0.90) {
    return("Rentable")
  } else if (sp < 1) {
    return("À surveiller")
  } else {
    return("Risque élevé")
  }
}

ui <- fluidPage(
  
  titlePanel("Outil de tarification en santé collective"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      numericInput(
        "age_moyen",
        "Âge moyen du groupe",
        value = 45,
        min = 18,
        max = 80
      ),
      
      selectInput(
        "secteur",
        "Secteur d'activité",
        choices = c("Services", "Industrie", "BTP", "Public"),
        selected = "BTP"
      ),
      
      selectInput(
        "garantie",
        "Niveau de garantie",
        choices = c("Basique", "Standard", "Premium"),
        selected = "Premium"
      ),
      
      selectInput(
        "region",
        "Région",
        choices = c("northeast", "northwest", "southeast", "southwest"),
        selected = "northeast"
      ),
      
      numericInput(
        "nb_assures",
        "Nombre d'assurés",
        value = 200,
        min = 1
      ),
      
      sliderInput(
        "chargement",
        "Chargement",
        min = 0,
        max = 0.5,
        value = 0.2,
        step = 0.01
      ),
      
      numericInput(
        "nb_simulations",
        "Nombre de simulations Monte Carlo",
        value = 10000,
        min = 1000,
        max = 100000,
        step = 1000
      )
    ),
    
    mainPanel(
      h3("Résultats de tarification"),
      verbatimTextOutput("resultats"),
      
      h3("Décision de souscription"),
      verbatimTextOutput("decision"),
      
      h3("Simulation Monte Carlo"),
      verbatimTextOutput("montecarlo"),
      
      plotOutput("plot_simulation", height = "700px")
    )
  )
)

server <- function(input, output) {
  
  res_tarif <- reactive({
    tarification(
      age_moyen = input$age_moyen,
      secteur = input$secteur,
      garantie = input$garantie,
      region = input$region,
      nb_assures = input$nb_assures,
      chargement = input$chargement
    )
  })
  
  output$resultats <- renderPrint({
    res <- res_tarif()
    
    cat("Coût moyen estimé par assuré :", round(res$cout_moyen, 2), "\n")
    cat("Coût total estimé du groupe :", round(res$cout_total, 2), "\n")
    cat("Prime annuelle totale :", round(res$prime, 2), "\n")
    cat("Prime annuelle par assuré :", round(res$prime_par_assure, 2), "\n")
    cat("Prime mensuelle par assuré :", round(res$prime_mensuelle, 2), "\n")
  })
  
  output$decision <- renderPrint({
    res <- res_tarif()
    sp <- res$cout_total / res$prime
    
    cat("Ratio S/P :", round(sp, 3), "\n")
    cat("Décision :", decision(res$cout_total, res$prime), "\n")
  })
  
  simulations <- reactive({
    res <- res_tarif()
    
    rgamma(
      n = input$nb_simulations,
      shape = 10,
      scale = res$cout_moyen / 10
    )
  })
  
  output$montecarlo <- renderPrint({
    sim <- simulations()
    
    cat("Moyenne simulée :", round(mean(sim), 2), "\n")
    cat("95e percentile :", round(quantile(sim, 0.95), 2), "\n")
    cat("99e percentile :", round(quantile(sim, 0.99), 2), "\n")
  })
  
  output$plot_simulation <- renderPlot({
    
    sim <- simulations()
    df <- data.frame(cout = sim)
    
    p95 <- quantile(sim, 0.95)
    
    ggplot(df, aes(x = cout)) +
      
      geom_histogram(
        bins = 40,
        fill = "steelblue",
        color = "white"
      ) +
      
      geom_vline(
        aes(xintercept = p95, color = "95e percentile"),
        linewidth = 1.5
      ) +
      
      scale_x_continuous(
        breaks = seq(0, ceiling(max(sim) / 500) * 500, by = 500)
      ) +
      
      scale_color_manual(
        name = "Légende",
        values = c("95e percentile" = "red"),
        labels = c("95e percentile" = "Seuil de risque élevé (95%)")
      ) +
      
      labs(
        title = "Distribution simulée du coût moyen par assuré",
        x = "Coût moyen simulé",
        y = "Fréquence",
        caption = "La barre rouge représente le 95e percentile : 95% des scénarios sont en dessous."
      ) +
      
      theme_minimal() +
      
      theme(
        # TITRE
        plot.title = element_text(size = 18, face = "bold"),
        
        # AXES
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14),
        
        # LÉGENDE
        legend.title = element_text(size = 13),
        legend.text = element_text(size = 12),
        
        # CAPTION (explication)
        plot.caption = element_text(size = 14, face = "italic"),
        
        legend.position = "right",
        
        # Rotation pour lisibilité
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
  })
}

shinyApp(ui = ui, server = server)

