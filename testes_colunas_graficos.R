# Exemplo simples
library(wordcloud)
library(RColorBrewer)

# Vetor de palavras e frequências
palavras <- c("dados", "inteligência", "ciência", "universidade", "projeto", "pesquisa", "docente")
frequencias <- c(20, 15, 10, 8, 7, 5, 3)

# Gera a nuvem de palavras
wordcloud(words = palavras, freq = frequencias,
          min.freq = 1,
          max.words = 100,
          colors = brewer.pal(8, "Dark2"),
          random.order = FALSE)

# Adiciona o título ao gráfico
title("Nuvem de Palavras: Termos mais Frequentes")


# --------- Gráficos para variáveis numéricas ---------

for (col in names(variaveis_numericas)) {
  print(
    ggplot(dados_faac, aes_string(x = col)) +
      geom_histogram(bins = 30, fill = "steelblue", color = "white") +
      labs(title = paste("Histograma de", col), x = col, y = "Frequência") +
      theme_minimal()
  )
  
  print(
    ggplot(dados_faac, aes_string(y = col)) +
      geom_boxplot(fill = "orange") +
      labs(title = paste("Boxplot de", col), y = col) +
      theme_minimal()
  )
}



str(dados_faac$data_inicio)
# Deve retornar: POSIXct ou POSIXlt

library(readxl)
library(ggplot2)
library(dplyr)
library(lubridate)

# Importar dados
#dados_faac <- read_excel("faac-dados.xlsx")

# Verifica e converte a coluna data_inicio para classe Date
dados_faac$data_inicio <- as.POSIXct(dados_faac$data_inicio)

# Agrupa por dia
dados_agrupados <- dados_faac %>%
  mutate(data = as.Date(data_inicio)) %>%
  count(data)

# Gráfico
ggplot(dados_agrupados, aes(x = data, y = n)) +
  geom_col(fill = "steelblue") +
  labs(title = "Quantidade de colaboradores por data de início",
       x = "Data de início", y = "Quantidade") +
  theme_minimal()

dados_agrupados_mes <- dados_faac %>%
  mutate(data_mes = floor_date(data_inicio, unit = "month")) %>%
  count(data_mes)

ggplot(dados_agrupados_mes, aes(x = data_mes, y = n)) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point() +
  labs(title = "Ingressos por mês de início",
       x = "Mês", y = "Quantidade") +
  theme_minimal()
