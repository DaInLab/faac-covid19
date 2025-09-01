# appcovid19.R
library(shiny)
library(readxl)
library(ggplot2)
library(dplyr)
library(wordcloud)
library(tm)
library(RColorBrewer)
library(stringr)
library(janitor)

# Importando a planilha
arquivo <- "faac-dados.xlsx"
dados_faac <- read_excel(arquivo) |> clean_names()

# Convertendo colunas para fatores (variáveis categóricas)
# String com nomes de colunas que NÃO devem ser convertidas
colunas_excluidas <- c("idade", "data_inicio", "diversidade_da_situacao", "obteve_vivenciou", "diversidade_qualidade_vida", "diversidade_dificuldades_atividades", 
                       "principais_dificuldades_enfrentadas", "despesas_cresceram", "diversidade_dificuldades_financeiras", "instituicao_facilidades",
                       "outras_facilidades_instituicao", "outras_dificuldades_encontradas", "instituicao_positivo", "instituicao_feito_melhor",
                       "instituicao_realizado", "dificuldades_retorno_presenciais", "conte_experiencia_covid_19")

# Aplica transformação para todas as colunas, exceto as listadas
dados_faac <- dados_faac %>%
  mutate(across(
    .cols = setdiff(names(dados_faac), colunas_excluidas),
    .fns = as.factor
  ))

# Identifica colunas por tipo
dados_faac$data_inicio <- as.POSIXct(dados_faac$data_inicio)
dados_faac_char <- dados_faac %>% select(where(is.character))
dados_faac_num <- dados_faac %>% select(where(is.numeric))
dados_faac_factor <- dados_faac %>% select(where(is.factor))

# UI
ui <- fluidPage(
  titlePanel("Análise Exploratória - FAAC"),
  sidebarLayout(
    sidebarPanel(
      selectInput("tipo", "Tipo de Variável:",
                  choices = c("Numérica", "Texto", "Data", "Categórica"),
                  selected = "Numérica"),
      uiOutput("variavel")
    ),
    mainPanel(
      plotOutput("grafico")
    )
  )
)

# Server
server <- function(input, output, session) {
  
  output$variavel <- renderUI({
    variaveis <- switch(input$tipo,
                        "Numérica" = names(dados_faac_num),
                        "Texto" = names(dados_faac_char),
                        "Data" = c("data_inicio"),
                        "Categórica" = names(dados_faac_factor)
    )
    selectInput("variavel_escolhida", "Escolha a Variável:", choices = variaveis)
  })
  
  output$grafico <- renderPlot({
    req(input$variavel_escolhida)
    
    if (input$tipo == "Numérica") {
      ggplot(dados_faac, aes_string(x = input$variavel_escolhida)) +
        geom_histogram(bins = 30, fill = "steelblue", color = "white") +
        labs(title = paste("Distribuição de", input$variavel_escolhida)) +
        theme_minimal()
      
    } else if (input$tipo == "Texto") {
      texto <- dados_faac[[input$variavel_escolhida]]
      corpus <- Corpus(VectorSource(texto)) %>%
        tm_map(content_transformer(tolower)) %>%
        tm_map(removePunctuation) %>%
        tm_map(removeNumbers) %>%
        tm_map(removeWords, stopwords("portuguese")) %>%
        tm_map(stripWhitespace)
      
      matriz <- TermDocumentMatrix(corpus)
      m <- as.matrix(matriz)
      v <- sort(rowSums(m), decreasing = TRUE)
      df <- data.frame(palavra = names(v), freq = v)
      
      wordcloud(words = df$palavra, freq = df$freq, min.freq = 2,
                max.words = 100, random.order = FALSE,
                colors = brewer.pal(8, "Dark2"), scale = c(2.7, 0.5))
      title(main = paste("Nuvem de Palavras -", input$variavel_escolhida))
      
    } else if (input$tipo == "Data") {
      df <- dados_faac %>%
        mutate(data = as.Date(.data[[input$variavel_escolhida]])) %>%
        count(data)
      
      ggplot(df, aes(x = data, y = n)) +
        geom_col(fill = "darkgreen") +
        labs(title = "Frequência por Data", x = "Data", y = "Contagem") +
        theme_minimal()
    }
    else if (input$tipo == "Categórica") {
      ggplot(dados_faac, aes_string(x = input$variavel_escolhida)) +
        geom_bar(fill = "orchid", color = "black") +
        coord_flip() +
        labs(title = paste("Distribuição de", input$variavel_escolhida),
             x = "", y = "Frequência") +
        theme_minimal()
    }
  })
}

# Executa o app
shinyApp(ui = ui, server = server)
