library(shiny)
library(shinythemes)
library(ggplot2)
library(wordcloud)
library(tm)
library(RColorBrewer)
library(dplyr) # Pour manipuler les dates plus facilement

# --- 1. CHARGEMENT ET PRÉPARATION ---
# --- CHARGEMENT DES DONNÉES NETTOYÉES ---
df <- read.csv('musical_reviews_clean.csv')

# On s'assure que les dates et les facteurs sont au bon format
df$sentiment <- as.factor(df$sentiment)
df$reviewTime <- as.Date(df$reviewTime)

# Si ta colonne helpful_votes contient des chiffres bizarres, on la nettoie ici :
# On s'assure que helpful_votes est bien le nombre de votes utiles
# (Si tu as utilisé ma regex précédente, elle sera déjà propre dans le CSV)

# Extraction des votes utiles (puisque c'est souvent stocké en [1, 5] dans le CSV Amazon)
# On simplifie pour l'exemple, assure-toi que ta colonne helpful_votes existe
if(!"helpful_votes" %in% colnames(df)) {
  df$helpful_votes <- as.numeric(gsub("[^0-9]", "", df$helpful))
}

df$sentiment <- ifelse(df$overall > 3, "Positive", "Negative")
df$sentiment <- as.factor(df$sentiment)
df$reviewTime <- as.Date(df$reviewTime, format="%m %d, %Y")

# --- 2. INTERFACE UTILISATEUR (UI) ---
ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  
  tags$head(
    tags$style(HTML("
      /* Changer la couleur de la barre de titre */
      .navbar-default { background-color: #2c3e50; border-color: #2c3e50; }
      .navbar-default .navbar-brand { color: white; font-weight: bold; }
      
      /* Personnaliser le panneau latéral (Sidebar) */
      .well { background-color: #f8f9fa; border: 1px solid #dcdcdc; border-radius: 10px; }
      
      /* Changer la couleur des onglets actifs */
      .nav-tabs > li.active > a, .nav-tabs > li.active > a:focus, .nav-tabs > li.active > a:hover {
        background-color: #2c3e50 !important;
        color: white !important;
        border-radius: 5px 5px 0 0;
      }
      
      /* Rendre les graphiques un peu plus arrondis */
      .shiny-plot-output { border-radius: 15px; }
    "))
  ),
  
  titlePanel("Audit Expert : Dashboard d'Intelligence Client"),
  
  sidebarLayout(
    sidebarPanel(
      h3("🔍 Investigation"),
      selectInput("sent_choice", "Sentiment :",
                  choices = c("Positive", "Negative"), selected = "Negative"),
      
      textInput("search_term", "Rechercher un défaut ou mot-clé :", ""),
      
      sliderInput("word_num", "Précision du nuage (mots) :",
                  min = 5, max = 150, value = 50),
      
      hr(),
      h4("📊 Indicateurs Clés"),
      div(style = "background-color: #27ae60; color: white; padding: 15px; border-radius: 10px; margin-bottom: 10px;",
          h4("Satisfaction"),
          h2(textOutput("perc_pos"))
      ),
      div(style = "background-color: #e67e22; color: white; padding: 15px; border-radius: 10px;",
          h4("Impact"),
          h2(textOutput("help_score"))
      ),
      
      br(),
      h4("💡 Impact Communautaire"),
      div(style = "background-color: #27ae60; color: white; padding: 15px; border-radius: 10px; margin-bottom: 10px;",
          h4("Satisfaction"),
          h2(textOutput("perc_pos"))
      ),
      div(style = "background-color: #e67e22; color: white; padding: 15px; border-radius: 10px;",
          h4("Impact"),
          h2(textOutput("help_score"))
      )
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Vue d'ensemble",
                 plotOutput("barPlot", height = "300px"),
                 h4("Répartition précise des notes"),
                 plotOutput("distPlot", height = "300px")),
        
        tabPanel("Analyse Sémantique",
                 plotOutput("cloudPlot", height = "500px")),
        
        tabPanel("Profil Client", 
                 h4("Qui sont les clients qui parlent de ce sujet ?"),
                 plotOutput("maturityPlot")),
        
        tabPanel("Explorateur d'Avis",
                 h4("Avis correspondants à vos filtres"),
                 uiOutput("tableAvisUI"))
      )
    )
  )
)

# --- 3. SERVEUR (LOGIQUE) ---
server <- function(input, output) {
  
  # --- FONCTION RÉACTIVE : Filtre les données en temps réel ---
  data_reactive <- reactive({
    d <- df
    # Filtre 1 : Le sentiment
    d <- d[d$sentiment == input$sent_choice, ]
    
    # Filtre 2 : Le mot-clé de recherche
    if (input$search_term != "") {
      d <- d[grep(paste0("\\b", input$search_term, "\\b"), d$reviewText, ignore.case = TRUE), ]
    }
    return(d)
  })
  
  # Score de satisfaction global (Fixe)
  output$perc_pos <- renderText({
    res <- round(mean(df$sentiment == "Positive") * 100, 1)
    paste0(res, "%")
  })
  
  # Score d'utilité (Dynamique selon la recherche)
  output$help_score <- renderText({
    d <- data_reactive()
    if(nrow(d) == 0) return("0")
    res <- round(mean(d$helpful_votes, na.rm = TRUE), 1)
    paste0(res)
  })
  
  output$barPlot <- renderPlot({
    ggplot(df, aes(x = sentiment, fill = sentiment)) +
      geom_bar(show.legend = FALSE) +
      scale_fill_manual(values = c("Negative" = "#e74c3c", "Positive" = "#2ecc71")) +
      theme_minimal() +
      labs(title = "Volume global des avis")
  })
  
  output$distPlot <- renderPlot({
    ggplot(df, aes(x = as.numeric(overall))) +
      geom_bar(fill = "#3498db", color = "white") +
      scale_x_continuous(breaks = 1:5) +
      theme_minimal()
  })
  
  output$cloudPlot <- renderPlot({
    d <- data_reactive()
    if(nrow(d) == 0) return(NULL)
    
    # --- NETTOYAGE DU TEXTE POUR LE NUAGE ---
    corp <- VCorpus(VectorSource(d$reviewText))
    corp <- tm_map(corp, content_transformer(tolower))
    corp <- tm_map(corp, removePunctuation)
    corp <- tm_map(corp, removeWords, stopwords("english"))
    
    # --- GÉNÉRATION DU NUAGE ---
    wordcloud(corp, max.words = input$word_num,
              random.order = FALSE,
              colors = brewer.pal(8, "Dark2"))
  })
  
  
  output$tableAvisUI <- renderUI({
    d <- data_reactive()
    if(nrow(d) == 0) return("Aucun avis trouvé.")
    
    # On trie par les avis les plus "utiles" pour le business
    d <- d[order(d$helpful_votes, decreasing = TRUE), ]
    d <- head(d, 10)
    
    if (input$search_term != "") {
      # On ajoute \\b autour du mot pour dire "MOT ENTIER UNIQUEMENT"
      # \\b empêche de colorier le 'n' à l'intérieur de 'Samson' ou 'Having'
      search_pattern <- paste0("\\b(", input$search_term, ")\\b")
      
      style_rouge_gras <- "<b style='color:red;'>\\1</b>"
      
      d$reviewText <- gsub(search_pattern, 
                           style_rouge_gras, 
                           d$reviewText, 
                           ignore.case = TRUE)
    }
    
    # On affiche le tableau final
    renderTable({ d[, c("overall", "helpful_votes", "reviewText")] }, 
                sanitize.text.function = function(x) x) 
  })
  
  output$maturityPlot <- renderPlot({
    d <- data_reactive()
    if(nrow(d) == 0) return(NULL)
    
    # Détection par mots-clés
    d$profile <- "Intermédiaire/Autre"
    d$profile[grep("beginner|first|gift|easy|learn", d$reviewText, ignore.case = TRUE)] <- "Débutant"
    d$profile[grep("pro|studio|gig|stage|recording|setup", d$reviewText, ignore.case = TRUE)] <- "Expert"
    
    ggplot(d, aes(x = profile, fill = profile)) +
      geom_bar(show.legend = FALSE) +
      scale_fill_manual(values = c("Débutant" = "#f1c40f", "Expert" = "#9b59b6", "Intermédiaire/Autre" = "#bdc3c7")) +
      theme_minimal() +
      labs(title = "Profil des clients sur cette sélection", x = "", y = "Nombre d'avis")
  })
}

shinyApp(ui = ui, server = server)



