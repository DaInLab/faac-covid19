# Pacotes necessários
library(shiny)
library(readxl)
library(dplyr)
library(ggplot2)
library(DT)
library(tidytext)
library(stringr)
library(wordcloud)
library(RColorBrewer)
library(stopwords)

# Pacote lexiconPT para análise de sentimento
if (!require(lexiconPT)) {
  remotes::install_github("rteixeira/lexiconPT")
  library(lexiconPT)
}

# Ler os dados
dados <- read_excel("dados.xlsx")

# Identificar colunas categóricas, numéricas e textuais
colunas_cat <- names(dados)[sapply(dados, is.character) | sapply(dados, is.factor)]
colunas_num <- names(dados)[sapply(dados, is.numeric)]
colunas_texto <- colunas_cat

# Interface
ui <- fluidPage(
  titlePanel("Dashboard Interativo - dados.xlsx"),
  sidebarLayout(
    sidebarPanel(
      selectInput("coluna", "Selecione uma coluna para análise:", 
                  choices = names(dados)),
      hr(),
      h5("Resumo dos dados"),
      verbatimTextOutput("resumo")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Tabela", DTOutput("tabela")),
        tabPanel("Gráfico", plotOutput("grafico")),
        tabPanel("Análise de Texto",
                 selectInput("coluna_texto", "Coluna de texto:", 
                             choices = colunas_texto),
                 plotOutput("grafico_palavras"),
                 plotOutput("nuvem_palavras"),
                 plotOutput("grafico_sentimento")
        )
      )
    )
  )
)

# Servidor
server <- function(input, output) {
  
  # Resumo da coluna selecionada
  output$resumo <- renderPrint({
    summary(dados[[input$coluna]])
  })
  
  # Tabela completa
  output$tabela <- renderDT({
    datatable(dados, options = list(pageLength = 10))
  })
  
  # Gráfico para dados categóricos e numéricos
  output$grafico <- renderPlot({
    coluna <- input$coluna
    if (coluna %in% colunas_cat) {
      dados %>%
        group_by(.data[[coluna]]) %>%
        summarise(Qtd = n()) %>%
        ggplot(aes(x = .data[[coluna]], y = Qtd, fill = .data[[coluna]])) +
        geom_col() +
        geom_text(aes(label = Qtd), vjust = -0.5) +
        labs(x = coluna, y = "Frequência") +
        theme_minimal()
    } else if (coluna %in% colunas_num) {
      ggplot(dados, aes(x = .data[[coluna]])) +
        geom_histogram(binwidth = diff(range(dados[[coluna]], na.rm = TRUE)) / 20,
                       fill = "skyblue", color = "black") +
        labs(x = coluna, y = "Frequência") +
        theme_minimal()
    }
  })
  
  # Palavras mais frequentes
  output$grafico_palavras <- renderPlot({
    coluna <- input$coluna_texto
    if (!is.null(coluna)) {
      dados %>%
        select(texto = .data[[coluna]]) %>%
        unnest_tokens(palavra, texto) %>%
        filter(!palavra %in% stopwords::stopwords("pt"), 
               str_detect(palavra, "[a-z]")) %>%
        count(palavra, sort = TRUE) %>%
        top_n(10, n) %>%
        ggplot(aes(x = reorder(palavra, n), y = n, fill = palavra)) +
        geom_col(show.legend = FALSE) +
        coord_flip() +
        labs(x = "Palavra", y = "Frequência",
             title = "Top 10 palavras mais frequentes") +
        theme_minimal()
    }
  })
  
  # Nuvem de palavras
  output$nuvem_palavras <- renderPlot({
    coluna <- input$coluna_texto
    if (!is.null(coluna)) {
      dados %>%
        select(texto = .data[[coluna]]) %>%
        unnest_tokens(palavra, texto) %>%
        filter(!palavra %in% stopwords::stopwords("pt"),
               str_detect(palavra, "[a-z]")) %>%
        count(palavra, sort = TRUE) %>%
        with(wordcloud(palavra, n, max.words = 100,
                       colors = brewer.pal(8, "Dark2")))
    }
  })
  
  # Análise de Sentimento
  output$grafico_sentimento <- renderPlot({
    coluna <- input$coluna_texto
    if (!is.null(coluna)) {
      sentimentos <- dados %>%
        select(texto = .data[[coluna]]) %>%
        unnest_tokens(palavra, texto) %>%
        inner_join(lexiconPT::oplexicon_v3.0, by = c("palavra" = "term")) %>%
        mutate(sentimento = ifelse(polarity > 0, "Positivo",
                                   ifelse(polarity < 0, "Negativo", "Neutro"))) %>%
        count(sentimento)
      
      ggplot(sentimentos, aes(x = sentimento, y = n, fill = sentimento)) +
        geom_col() +
        geom_text(aes(label = n), vjust = -0.5) +
        scale_fill_manual(values = c("Positivo" = "green",
                                     "Negativo" = "red",
                                     