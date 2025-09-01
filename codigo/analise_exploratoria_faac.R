# Análise Exploratória dos Dados FAAC - COVID-19
# Autor: Joao Pedro Albino, ChatGPT-4
# Data: 30 ago. 2025
# Descrição: Este script realiza uma análise exploratória dos dados coletados pela FAAC
# durante a pandemia de COVID-19. Inclui importação, limpeza, visualização e resumo estatístico.

# String de entrada com nomes de pacotes separados por vírgula ou espaço
pacotes_str <- "readxl, dplyr, ggplot2,tidytext,tm,wordcloud,RColorBrewer,skimr,forcats,stringr,janitor"

# Transforma a string em vetor (remove vírgulas, quebra por espaço e limpa espaços em branco)
pacotes <- strsplit(gsub(",", " ", pacotes_str), "\\s+")[[1]]
pacotes <- pacotes[pacotes != ""]  # remove entradas vazias

# Verifica os pacotes que não estão instalados
nao_instalados <- pacotes[!(pacotes %in% installed.packages()[,"Package"])]

# Instala os que faltam
if (length(nao_instalados) > 0) {
  install.packages(nao_instalados)
} else {
  message("Todos os pacotes já estão instalados.")
}

library(readxl)
library(dplyr)
library(ggplot2)
library(tidytext)
library(tm)
library(wordcloud)
library(RColorBrewer)
library(skimr)
library(forcats)
library(stringr)
library(janitor)

# Definir o caminho local para os dados
# Verificando qual plataforma está rodando o script
if(.Platform$OS.type == "unix")
  local_path = "/Volumes/EXTRA/GitHub/faac-covid19" else Local_path = "D:/GitHub/faac-covid19"
  
# Importando a planilha
dados_faac <- read_excel(paste0(local_path, "/dados/faac-dados.xlsx")) |> clean_names()

# Exibe as primeiras linhas
head(dados_faac)

# Sumário estatístico geral
skimr::skim(dados_faac)

# Identificando os tipos de variáveis
str(dados_faac)

# Convertendo colunas para fatores (variáveis categóricas)
# String com nomes de colunas que NÃO devem ser convertidas
colunas_excluidas <- c("data_inicio", "diversidade_da_situacao", "obteve_vivenciou", "diversidade_qualidade_vida", "diversidade_dificuldades_atividades", 
                       "principais_dificuldades_enfrentadas", "despesas_cresceram", "diversidade_dificuldades_financeiras", "instituicao_facilidades",
                        "outras_facilidades_instituicao", "outras_dificuldades_encontradas", "instituicao_positivo", "instituicao_feito_melhor",
                        "instituicao_realizado", "dificuldades_retorno_presenciais", "conte_experiencia_covid_19")
# Aplica transformação para todas as colunas, exceto as listadas
dados_faac <- dados_faac %>%
  mutate(across(
    .cols = setdiff(names(dados_faac), colunas_excluidas),
    .fns = as.factor
  ))

# Separando os tipos de colunas
variaveis_numericas <- dados_faac %>% select(where(is.numeric))
variaveis_categoricas <- dados_faac %>% select(where(is.factor))
variaveis_texto <- dados_faac %>% select(where(is.character))

# Verifica os tipos das colunas
str(dados_faac)

# --------- Gráficos para data início  ---------

# Verifica e converte a coluna data_inicio para classe Date
dados_faac$data_inicio <- as.POSIXct(dados_faac$data_inicio)

# Agrupa por dia
dados_agrupados <- dados_faac %>%
  mutate(data = as.Date(data_inicio)) %>%
  count(data)

# Gráfico
dados_agrupados_mes <- dados_faac %>%
  mutate(data_mes = floor_date(data_inicio, unit = "month")) %>%
  count(data_mes)

ggplot(dados_agrupados_mes, aes(x = data_mes, y = n)) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point() +
  labs(title = "Ingressos por mês de início",
       x = "Mês", y = "Quantidade") +
  theme_minimal()

# --------- Gráficos para variáveis categóricas ---------

for (col in names(variaveis_categoricas)) {
  print(
    dados_faac %>%
      count(!!sym(col)) %>%
      ggplot(aes(x = fct_reorder(!!sym(col), n), y = n)) +
      geom_col(fill = "purple") +
      coord_flip() +
      labs(title = paste("Gráfico de", col), x = col, y = "Frequência") +
      theme_minimal()
  )
}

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
# Fim do script
