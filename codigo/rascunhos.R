for (col in names(variaveis_categoricas)) {
  print(
    dados_faac %>%
      count(!!sym(col)) %>%
      ggplot(aes(x = fct_reorder(!!sym(col), n), y = n)) +
      geom_col(fill = "purple") +
      coord_flip() +
      labs(title = paste("Gráfico", col), x = col, y = "Frequência") +
      theme_minimal()
  )
}

ggplot(aes(x = fct_reorder(!!sym(col), n), y = n)) +
  geom_col(fill = "purple") +
  coord_flip() +
  labs(title = paste("Frequência de", col), x = col, y = "Frequência") +
  theme_minimal()


# --------- Nuvem de palavras para variáveis de texto ---------

gerar_nuvem <- function(texto, titulo = "Nuvem de Palavras") {
  texto_limpo <- Corpus(VectorSource(texto)) %>%
    tm_map(content_transformer(tolower)) %>%
    tm_map(removePunctuation) %>%
    tm_map(removeNumbers) %>%
    tm_map(removeWords, stopwords("portuguese")) %>%
    tm_map(stripWhitespace)
  
  matriz <- TermDocumentMatrix(texto_limpo)
  matriz_freq <- sort(rowSums(as.matrix(matriz)), decreasing = TRUE)
  df <- data.frame(palavra = names(matriz_freq), freq = matriz_freq)
  
  wordcloud(words = df$palavra, freq = df$freq,
            min.freq = 2, max.words = 50, scale = c(2.7, 0.5),
            colors = brewer.pal(8, "Dark2"), fixed.asp = T,
            random.order = FALSE)
  title(main = titulo)
}

for (col in names(variaveis_texto)) {
  cat("\n\n### Nuvem de palavras:", col, "\n")
  gerar_nuvem(dados_faac[[col]], titulo = paste("Nuvem de Palavras:", col))
}
