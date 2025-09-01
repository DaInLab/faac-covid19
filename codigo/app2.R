# ============================
# Instalação/Carregamento de pacotes
# ============================
pacotes_cran <- c(
  "shiny","shinydashboard","readxl","dplyr","tidyr","ggplot2","plotly","DT",
  "tidytext","stringr","wordcloud","RColorBrewer","stopwords","remotes",
  "lubridate","forcats","scales","janitor","htmltools","glue","tibble"
)
for (p in pacotes_cran) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
invisible(lapply(pacotes_cran, library, character.only = TRUE))

if (!requireNamespace("lexiconPT", quietly = TRUE)) {
  remotes::install_github("rteixeira/lexiconPT")
}
library(lexiconPT)

# ============================
# Leitura e preparação dos dados
# ============================
arquivo <- "dados.xlsx"
validate_read <- function(path){
  if (!file.exists(path)) stop("Arquivo 'dados.xlsx' não encontrado. Faça o upload e tente novamente.")
  read_excel(path)
}
dados_raw <- validate_read(arquivo) %>% as.data.frame()
dados <- dados_raw %>%
  janitor::remove_empty("rows") %>%
  janitor::remove_empty("cols")
nomes_orig <- names(dados)
names(dados) <- janitor::make_clean_names(names(dados))

# Heurísticas por tipo
is_text_like <- function(x) is.character(x) || is.factor(x) || (is.numeric(x) && mean(nchar(as.character(x)), na.rm = TRUE) > 20)
col_cat  <- names(dados)[sapply(dados, function(x) is.character(x) || is.factor(x))]
col_num  <- names(dados)[sapply(dados, is.numeric)]
col_text <- names(dados)[sapply(dados, is_text_like)]

# Detectores de colunas comuns
pick_first <- function(v) if (length(v)) v[1] else NULL
find_col_by <- function(pats, among = names(dados)) {
  keep <- sapply(among, function(n) any(grepl(paste0(pats, collapse="|"), n, ignore.case = TRUE)))
  among[keep]
}
col_genero <- pick_first(find_col_by(c("genero","sexo")))
col_setor  <- pick_first(find_col_by(c("lotacao","setor","curso","departamento")))
col_data   <- pick_first(find_col_by(c("data","date")))
if (!is.null(col_data)) dados[[col_data]] <- suppressWarnings(lubridate::as_date(dados[[col_data]]))

# Grupos temáticos (dinâmicos)
keys_trabalho <- c("remot","migr","fech","comunic","ambiente","desempenho","tarefa","carga","expecta")
keys_saude    <- c("covid","saude","ansied","bem_estar","bem-estar","psicol","doenca","grupo_de_risco")
keys_socioeco <- c("renda","finance","divida","despesa","ajuda","auxilio")
keys_suporte  <- c("facilidade","equip","trein","apoio","decis","burocr","internet")
col_by_keys <- function(keys) {
  nm <- names(dados)
  keep <- sapply(nm, function(n) any(grepl(paste0(keys, collapse="|"), n, ignore.case = TRUE)))
  nm[keep & (nm %in% col_cat)]
}
col_trabalho <- col_by_keys(keys_trabalho)
col_saude    <- col_by_keys(keys_saude)
col_socioeco <- col_by_keys(keys_socioeco)
col_suporte  <- col_by_keys(keys_suporte)

# ============================
# UI
# ============================
ui <- dashboardPage(
  dashboardHeader(title = "Painel Gerencial - dados.xlsx"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Visão Geral", tabName = "overview", icon = icon("gauge")),
      menuItem("KPIs & Relatório", tabName = "kpis", icon = icon("chart-simple")),
      menuItem("Impacto no Trabalho", tabName = "trabalho", icon = icon("briefcase")),
      menuItem("Saúde e Bem-estar", tabName = "saude", icon = icon("heartbeat")),
      menuItem("Condições Socioeconômicas", tabName = "socio", icon = icon("hand-holding-dollar")),
      menuItem("Suporte Institucional", tabName = "suporte", icon = icon("hands-helping")),
      menuItem("Análise de Texto", tabName = "texto", icon = icon("comment-dots"))
    ),
    hr(), h4("Filtros"),
    if (!is.null(col_setor)) selectInput("f_setor", "Setor/Curso/Departamento", choices = c("Todos", sort(unique(na.omit(dados[[col_setor]])))), selected = "Todos") else NULL,
    if (!is.null(col_genero)) selectInput("f_genero", "Gênero", choices = c("Todos", sort(unique(na.omit(dados[[col_genero]])))), selected = "Todos") else NULL,
    if (!is.null(col_data)) dateRangeInput("f_data", "Período (se houver data):", start = min(dados[[col_data]], na.rm = TRUE), end = max(dados[[col_data]], na.rm = TRUE)) else NULL,
    br(), helpText("Dica: combine filtros para análises segmentadas.")
  ),
  dashboardBody(
    tags$head(tags$style(HTML(".small-box .icon-large{font-size:50px;} .box{border-radius:14px;}"))),
    tabItems(
      # ---------------- Visão Geral ----------------
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("vb_total", width = 3),
                valueBoxOutput("vb_genero", width = 3),
                valueBoxOutput("vb_setor", width = 3),
                valueBoxOutput("vb_periodo", width = 3)
              ),
              fluidRow(
                box(title = "Distribuição por coluna categórica", width = 6, status = "primary", solidHeader = TRUE,
                    selectInput("ov_cat", "Escolha uma coluna categórica:", choices = sort(col_cat)),
                    plotlyOutput("ov_cat_plot", height = 340)
                ),
                box(title = "Resumo de coluna numérica", width = 6, status = "primary", solidHeader = TRUE,
                    selectInput("ov_num", "Escolha uma coluna numérica:", choices = sort(col_num)),
                    plotlyOutput("ov_num_plot", height = 340),
                    DTOutput("ov_num_summary")
                )
              ),
              fluidRow(
                box(title="Tabela (amostra)", width=12, status="info", solidHeader=TRUE, DTOutput("tabela_overview"))
              )
      ),
      
      # ---------------- KPIs & Relatório ----------------
      tabItem(tabName = "kpis",
              fluidRow(
                valueBoxOutput("kpi_fechou", width = 3),
                valueBoxOutput("kpi_remoto", width = 3),
                valueBoxOutput("kpi_vacina", width = 3),
                valueBoxOutput("kpi_sent_pos", width = 3)
              ),
              fluidRow(
                valueBoxOutput("kpi_renda_red", width = 3),
                valueBoxOutput("kpi_divida_aum", width = 3),
                valueBoxOutput("kpi_desp_aum", width = 3),
                valueBoxOutput("kpi_amostra", width = 3)
              ),
              fluidRow(
                box(title = "Exportar relatório executivo (HTML)", width = 12, status = "success", solidHeader = TRUE,
                    p("Gera um resumo com KPIs e notas para decisão, considerando os filtros atuais."),
                    downloadButton("dl_report", "Exportar relatório (HTML)"))
              )
      ),
      
      # ---------------- Impacto no Trabalho ----------------
      tabItem(tabName = "trabalho",
              fluidRow(
                box(title = "Indicadores de Trabalho (categorias)", width = 6, status = "primary", solidHeader = TRUE,
                    uiOutput("ui_trabalho_sel"),
                    plotlyOutput("pl_trabalho", height = 360)),
                box(title = "Cruzamento simples", width = 6, status = "primary", solidHeader = TRUE,
                    uiOutput("ui_trabalho_cross_a"),
                    uiOutput("ui_trabalho_cross_b"),
                    plotlyOutput("pl_trabalho_cross", height = 360))
              )
      ),
      
      # ---------------- Saúde e Bem-estar ----------------
      tabItem(tabName = "saude",
              fluidRow(
                box(title = "Indicadores de Saúde/Bem-estar", width = 6, status = "danger", solidHeader = TRUE,
                    uiOutput("ui_saude_sel"),
                    plotlyOutput("pl_saude", height = 360)),
                box(title = "Cruzamento simples", width = 6, status = "danger", solidHeader = TRUE,
                    uiOutput("ui_saude_cross_a"),
                    uiOutput("ui_saude_cross_b"),
                    plotlyOutput("pl_saude_cross", height = 360))
              )
      ),
      
      # ---------------- Socioeconômico ----------------
      tabItem(tabName = "socio",
              fluidRow(
                box(title = "Indicadores Socioeconômicos", width = 6, status = "warning", solidHeader = TRUE,
                    uiOutput("ui_socio_sel"),
                    plotlyOutput("pl_socio", height = 360)),
                box(title = "Cruzamento simples", width = 6, status = "warning", solidHeader = TRUE,
                    uiOutput("ui_socio_cross_a"),
                    uiOutput("ui_socio_cross_b"),
                    plotlyOutput("pl_socio_cross", height = 360))
              )
      ),
      
      # ---------------- Suporte ----------------
      tabItem(tabName = "suporte",
              fluidRow(
                box(title = "Infraestrutura e Suporte", width = 6, status = "success", solidHeader = TRUE,
                    uiOutput("ui_suporte_sel"),
                    plotlyOutput("pl_suporte", height = 360)),
                box(title = "Cruzamento simples", width = 6, status = "success", solidHeader = TRUE,
                    uiOutput("ui_suporte_cross_a"),
                    uiOutput("ui_suporte_cross_b"),
                    plotlyOutput("pl_suporte_cross", height = 360))
              )
      ),
      
      # ---------------- Texto ----------------
      tabItem(tabName = "texto",
              fluidRow(
                box(title = "Configurações de Texto", width = 12, status = "info", solidHeader = TRUE,
                    selectInput("tx_col", "Selecione uma coluna de texto:", choices = sort(unique(col_text))),
                    sliderInput("tx_topn", "Top N palavras:", min = 5, max = 30, value = 10, step = 1)
                )
              ),
              fluidRow(
                box(title = "Palavras mais frequentes", width = 6, status = "info", solidHeader = TRUE,
                    plotlyOutput("tx_top_plot", height = 360)),
                box(title = "Nuvem de palavras", width = 6, status = "info", solidHeader = TRUE,
                    plotOutput("tx_wordcloud", height = 360))
              ),
              fluidRow(
                box(title = "Distribuição de sentimentos", width = 12, status = "info", solidHeader = TRUE,
                    plotlyOutput("tx_sent_plot", height = 360))
              )
      )
    )
  )
)

# ============================
# SERVER
# ============================
server <- function(input, output, session){
  
  # --------- Filtro global ---------
  dados_filtrados <- reactive({
    df <- dados
    if (!is.null(col_setor)  && !is.null(input$f_setor)  && input$f_setor  != "Todos") df <- df %>% filter(.data[[col_setor]]  == input$f_setor)
    if (!is.null(col_genero) && !is.null(input$f_genero) && input$f_genero != "Todos") df <- df %>% filter(.data[[col_genero]] == input$f_genero)
    if (!is.null(col_data)   && !is.null(input$f_data)) {
      rng <- input$f_data
      if (!any(is.na(rng))) df <- df %>% filter(.data[[col_data]] >= rng[1], .data[[col_data]] <= rng[2])
    }
    df
  })
  
  # Helpers
  pct_yes <- function(vec) {
    v <- tolower(trimws(as.character(vec)))
    v <- v[!is.na(v) & nchar(v)>0]
    if (!length(v)) return(NA_real_)
    mean(v %in% c("sim","yes","true","verdadeiro","y","s"))
  }
  pct_contains <- function(vec, patterns_inc, patterns_exc = NULL) {
    v <- tolower(trimws(as.character(vec)))
    v <- v[!is.na(v) & nchar(v)>0]
    if (!length(v)) return(NA_real_)
    inc <- grepl(paste0(patterns_inc, collapse="|"), v)
    if (!is.null(patterns_exc)) inc <- inc & !grepl(paste0(patterns_exc, collapse="|"), v)
    mean(inc)
  }
  safe_pct <- function(x) ifelse(is.na(x), "—", scales::percent(x))
  
  # Detecta colunas para KPIs (heurística por nomes limpos)
  col_fechou  <- pick_first(find_col_by(c("fechou","fechamento","instalac")))
  col_remoto  <- pick_first(find_col_by(c("remot","migr.*virtual","atividades_?virtuais","atividades_?remotas")))
  col_vacina  <- pick_first(find_col_by(c("vacina","vacinad")))
  col_renda   <- pick_first(find_col_by(c("renda","rendiment")))
  col_divida  <- pick_first(find_col_by(c("divida","endivid")))
  col_despesa <- pick_first(find_col_by(c("despesa","gasto","custo")))
  
  # --------- KPIs calculados com base nos filtros ---------
  kpis <- reactive({
    df <- dados_filtrados()
    list(
      total = nrow(df),
      pct_fechou = if (!is.null(col_fechou)) pct_yes(df[[col_fechou]]) else NA_real_,
      pct_remoto = if (!is.null(col_remoto)) pct_yes(df[[col_remoto]]) else NA_real_,
      pct_vacina = if (!is.null(col_vacina)) pct_yes(df[[col_vacina]]) else NA_real_,
      
      # Heurísticas: buscar palavras como "reduz", "aument" nas respostas
      pct_renda_reduziu   = if (!is.null(col_renda))  pct_contains(df[[col_renda]],  c("reduz", "menor", "queda", "dimin")) else NA_real_,
      pct_divida_aumentou = if (!is.null(col_divida)) pct_contains(df[[col_divida]], c("aument"), c("diminu")) else NA_real_,
      pct_desp_aumentou   = if (!is.null(col_despesa))pct_contains(df[[col_despesa]],c("aument"), c("diminu")) else NA_real_,
      
      # Sentimento (agrega todas as colunas textuais)
      pct_sent_pos = {
        if (!length(col_text)) return(NA_real_)
        txt <- df[, col_text, drop = FALSE] %>%
          tidyr::pivot_longer(everything(), names_to = "col", values_to = "texto") %>%
          mutate(texto = as.character(texto)) %>%
          filter(!is.na(texto), nchar(texto) > 0)
        if (!nrow(txt)) return(NA_real_)
        pal <- txt %>% tidytext::unnest_tokens(palavra, texto) %>%
          filter(!palavra %in% stopwords::stopwords("pt"),
                 stringr::str_detect(palavra, "[a-záéíóúâêôãõç]"))
        if (!nrow(pal)) return(NA_real_)
        sent <- pal %>%
          inner_join(lexiconPT::oplexicon_v3.0, by = c("palavra" = "term")) %>%
          mutate(sent = dplyr::case_when(polarity > 0 ~ "pos",
                                         polarity < 0 ~ "neg",
                                         TRUE ~ "neu")) %>%
          count(sent) %>% tidyr::pivot_wider(names_from = sent, values_from = n, values_fill = 0)
        total_s <- sum(sent$neg + sent$neu + sent$pos)
        if (total_s == 0) NA_real_ else sent$pos / total_s
      }
    )
  })
  
  # --------- Value Boxes (Overview) ---------
  output$vb_total <- renderValueBox({
    valueBox(value = nrow(dados_filtrados()), subtitle = "Total de respostas", icon = icon("users"), color = "aqua")
  })
  output$vb_genero <- renderValueBox({
    if (is.null(col_genero)) return(valueBox("—","Gênero (não detectado)", icon = icon("venus-mars"), color = "light-blue"))
    tab <- dados_filtrados() %>% count(.data[[col_genero]]) %>% arrange(desc(n))
    top <- if (nrow(tab)) paste0(tab[[col_genero]][1], " (", scales::percent(tab$n[1]/sum(tab$n)), ")") else "—"
    valueBox(value = top, subtitle = "Maior grupo por gênero", icon = icon("venus-mars"), color = "light-blue")
  })
  output$vb_setor <- renderValueBox({
    if (is.null(col_setor)) return(valueBox("—","Setor/Curso (não detectado)", icon = icon("building"), color = "teal"))
    tab <- dados_filtrados() %>% count(.data[[col_setor]]) %>% arrange(desc(n))
    top <- if (nrow(tab)) paste0(tab[[col_setor]][1], " (", tab$n[1], ")") else "—"
    valueBox(value = top, subtitle = "Maior concentração por setor/curso", icon = icon("building"), color = "teal")
  })
  output$vb_periodo <- renderValueBox({
    if (is.null(col_data)) return(valueBox("—", "Sem coluna de data", icon = icon("calendar"), color = "yellow"))
    df <- dados_filtrados(); rng <- range(df[[col_data]], na.rm = TRUE)
    valueBox(value = paste0(format(rng[1], "%d/%m/%Y"), " a ", format(rng[2], "%d/%m/%Y")),
             subtitle = "Período coberto (filtro aplicado)", icon = icon("calendar"), color = "yellow")
  })
  
  # ---------------- Overview: gráficos ----------------
  output$ov_cat_plot <- renderPlotly({
    req(input$ov_cat)
    df <- dados_filtrados() %>% filter(!is.na(.data[[input$ov_cat]])) %>% count(.data[[input$ov_cat]]) %>% arrange(desc(n))
    p <- ggplot(df, aes(x = reorder(!!sym(input$ov_cat), n), y = n, text = paste0("Categoria: ", !!sym(input$ov_cat), "<br>N: ", n))) +
      geom_col() + coord_flip() + labs(x = NULL, y = "Frequência") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  output$ov_num_plot <- renderPlotly({
    req(input$ov_num)
    x <- dados_filtrados()[[input$ov_num]]
    bw <- diff(range(x, na.rm = TRUE))/30
    p <- ggplot(dados_filtrados(), aes(x = .data[[input$ov_num]])) +
      geom_histogram(binwidth = bw, color = "white") +
      labs(x = nomes_orig[match(input$ov_num, names(dados))], y = "Frequência") + theme_minimal()
    ggplotly(p)
  })
  output$ov_num_summary <- renderDT({
    req(input$ov_num)
    x <- dados_filtrados()[[input$ov_num]]
    sm <- data.frame(
      Min = min(x, na.rm = TRUE),
      Q1  = quantile(x, .25, na.rm = TRUE),
      Med = median(x, na.rm = TRUE),
      Média = mean(x, na.rm = TRUE),
      Q3  = quantile(x, .75, na.rm = TRUE),
      Max = max(x, na.rm = TRUE),
      `Desv.Padrão` = sd(x, na.rm = TRUE),
      `N Válido` = sum(!is.na(x))
    )
    datatable(sm, options = list(dom = 't'))
  })
  output$tabela_overview <- renderDT({
    datatable(dados_filtrados(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # ---------------- KPIs (valueBoxes) ----------------
  output$kpi_fechou <- renderValueBox({
    p <- kpis()$pct_fechou; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Instalações fecharam (Sim)", icon = icon("door-closed"), color = "purple")
  })
  output$kpi_remoto <- renderValueBox({
    p <- kpis()$pct_remoto; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Migrou para remoto (Sim)", icon = icon("laptop-house"), color = "blue")
  })
  output$kpi_vacina <- renderValueBox({
    p <- kpis()$pct_vacina; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Vacinação (Sim)", icon = icon("syringe"), color = "green")
  })
  output$kpi_sent_pos <- renderValueBox({
    p <- kpis()$pct_sent_pos; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Sentimento positivo (texto)", icon = icon("face-smile"), color = "olive")
  })
  output$kpi_renda_red <- renderValueBox({
    p <- kpis()$pct_renda_reduziu; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Renda reduziu", icon = icon("money-bill-trend-up"), color = "yellow")
  })
  output$kpi_divida_aum <- renderValueBox({
    p <- kpis()$pct_divida_aumentou; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Endividamento aumentou", icon = icon("file-invoice-dollar"), color = "red")
  })
  output$kpi_desp_aum <- renderValueBox({
    p <- kpis()$pct_desp_aumentou; valueBox(ifelse(is.na(p),"—", scales::percent(p)), "Despesas aumentaram", icon = icon("basket-shopping"), color = "orange")
  })
  output$kpi_amostra <- renderValueBox({
    valueBox(kpis()$total, "Amostra (respostas filtradas)", icon = icon("database"), color = "teal")
  })
  
  # ---------------- Exportar relatório (HTML simples) ----------------
  output$dl_report <- downloadHandler(
    filename = function(){ paste0("relatorio-executivo-", format(Sys.time(), "%Y%m%d-%H%M"), ".html") },
    content = function(file){
      k <- kpis()
      filtros <- c(
        if (!is.null(col_setor)  && !is.null(input$f_setor)  && input$f_setor  != "Todos") glue::glue("<li><b>Setor:</b> {input$f_setor}</li>"),
        if (!is.null(col_genero) && !is.null(input$f_genero) && input$f_genero != "Todos") glue::glue("<li><b>Gênero:</b> {input$f_genero}</li>"),
        if (!is.null(col_data)   && !is.null(input$f_data)) glue::glue("<li><b>Período:</b> {format(input$f_data[1], '%d/%m/%Y')} a {format(input$f_data[2], '%d/%m/%Y')}</li>")
      )
      html <- htmltools::tagList(
        htmltools::tags$html(
          htmltools::tags$head(
            htmltools::tags$title("Relatório Executivo"),
            htmltools::tags$meta(charset="utf-8")
          ),
          htmltools::tags$body(
            htmltools::tags$h2("Relatório Executivo – Pesquisa"),
            htmltools::tags$p(glue::glue("Gerado em: {format(Sys.time(), '%d/%m/%Y %H:%M')}")),
            htmltools::tags$h3("Filtros aplicados"),
            if (length(filtros)) htmltools::tags$ul(htmltools::HTML(paste(filtros, collapse = ""))) else htmltools::tags$p("Nenhum filtro aplicado."),
            htmltools::tags$h3("KPIs principais"),
            htmltools::tags$table(border="1", cellpadding="6",
                                  htmltools::tags$tr(htmltools::tags$th("Indicador"), htmltools::tags$th("Valor")),
                                  htmltools::tags$tr(htmltools::tags$td("Instalações fecharam (Sim)"), htmltools::tags$td(safe_pct(k$pct_fechou))),
                                  htmltools::tags$tr(htmltools::tags$td("Migrou para remoto (Sim)"),   htmltools::tags$td(safe_pct(k$pct_remoto))),
                                  htmltools::tags$tr(htmltools::tags$td("Vacinação (Sim)"),            htmltools::tags$td(safe_pct(k$pct_vacina))),
                                  htmltools::tags$tr(htmltools::tags$td("Sentimento positivo (texto)"),htmltools::tags$td(safe_pct(k$pct_sent_pos))),
                                  htmltools::tags$tr(htmltools::tags$td("Renda reduziu"),              htmltools::tags$td(safe_pct(k$pct_renda_reduziu))),
                                  htmltools::tags$tr(htmltools::tags$td("Endividamento aumentou"),     htmltools::tags$td(safe_pct(k$pct_divida_aumentou))),
                                  htmltools::tags$tr(htmltools::tags$td("Despesas aumentaram"),        htmltools::tags$td(safe_pct(k$pct_desp_aumentou))),
                                  htmltools::tags$tr(htmltools::tags$td("Amostra (respostas)"),        htmltools::tags$td(k$total))
            ),
            htmltools::tags$h3("Notas para decisão"),
            htmltools::tags$ul(
              htmltools::tags$li("Priorize ações onde a percepção negativa/risco financeiro aparece acentuada (ex.: renda, dívidas, despesas)."),
              htmltools::tags$li("Compare os KPIs por setor/curso e gênero (use os filtros do painel) para direcionar intervenções."),
              htmltools::tags$li("Cruze indicadores de trabalho (comunicação, carga, remoto) com os qualitativos para definir planos de melhoria."),
              htmltools::tags$li("Monitore a tendência temporal caso exista uma coluna de data.")
            )
          )
        )
      )
      htmltools::save_html(html, file = file)
    }
  )
  
  # ---------------- Helpers p/ módulos temáticos ----------------
  plot_cat <- function(df, col){
    df %>% filter(!is.na(.data[[col]])) %>%
      count(.data[[col]]) %>% arrange(desc(n)) %>%
      { ggplot(., aes(x = reorder(.data[[col]], n), y = n, text = paste0("Categoria: ", .data[[col]], "<br>N: ", n))) +
          geom_col() + coord_flip() +
          labs(x = NULL, y = "Frequência") + theme_minimal() } %>%
      ggplotly(., tooltip = "text")
  }
  plot_cross <- function(df, a, b){
    df %>% filter(!is.na(.data[[a]]), !is.na(.data[[b]])) %>%
      count(.data[[a]], .data[[b]]) %>%
      group_by(.data[[a]]) %>% mutate(pct = n/sum(n)) %>% ungroup() %>%
      { ggplot(., aes(x = .data[[a]], y = pct, fill = .data[[b]],
                      text = paste0(a, ": ", .data[[a]], "<br>", b, ": ", .data[[b]], "<br>%: ", scales::percent(pct)))) +
          geom_col(position = "fill") + coord_flip() +
          scale_y_continuous(labels = scales::percent) +
          labs(x = a, y = "Proporção", fill = b) + theme_minimal() } %>%
      ggplotly(., tooltip = "text")
  }
  
  # --------- Impacto no Trabalho ---------
  output$ui_trabalho_sel  <- renderUI({ choices <- if (length(col_trabalho)) col_trabalho else col_cat; selectInput("trabalho_col","Coluna:", choices=choices) })
  output$pl_trabalho      <- renderPlotly({ req(input$trabalho_col); plot_cat(dados_filtrados(), input$trabalho_col) })
  output$ui_trabalho_cross_a <- renderUI({ selectInput("trabalho_a","Eixo A:", choices=col_cat, selected=input$trabalho_col) })
  output$ui_trabalho_cross_b <- renderUI({
    selectInput("trabalho_b","Eixo B (comparar):", choices=setdiff(col_cat, input$trabalho_a),
                selected = if (!is.null(col_genero)) col_genero else setdiff(col_cat, input$trabalho_a)[1])
  })
  output$pl_trabalho_cross <- renderPlotly({ req(input$trabalho_a, input$trabalho_b); plot_cross(dados_filtrados(), input$trabalho_a, input$trabalho_b) })
  
  # --------- Saúde ---------
  output$ui_saude_sel  <- renderUI({ choices <- if (length(col_saude)) col_saude else col_cat; selectInput("saude_col","Coluna:", choices=choices) })
  output$pl_saude      <- renderPlotly({ req(input$saude_col); plot_cat(dados_filtrados(), input$saude_col) })
  output$ui_saude_cross_a <- renderUI({ selectInput("saude_a","Eixo A:", choices=col_cat, selected=input$saude_col) })
  output$ui_saude_cross_b <- renderUI({
    selectInput("saude_b","Eixo B (comparar):", choices=setdiff(col_cat, input$saude_a),
                selected = if (!is.null(col_setor)) col_setor else setdiff(col_cat, input$saude_a)[1])
  })
  output$pl_saude_cross <- renderPlotly({ req(input$saude_a, input$saude_b); plot_cross(dados_filtrados(), input$saude_a, input$saude_b) })
  
  # --------- Socioeconômico ---------
  output$ui_socio_sel  <- renderUI({ choices <- if (length(col_socioeco)) col_socioeco else col_cat; selectInput("socio_col","Coluna:", choices=choices) })
  output$pl_socio      <- renderPlotly({ req(input$socio_col); plot_cat(dados_filtrados(), input$socio_col) })
  output$ui_socio_cross_a <- renderUI({ selectInput("socio_a","Eixo A:", choices=col_cat, selected=input$socio_col) })
  output$ui_socio_cross_b <- renderUI({
    selectInput("socio_b","Eixo B (comparar):", choices=setdiff(col_cat, input$socio_a),
                selected = if (!is.null(col_genero)) col_genero else setdiff(col_cat, input$socio_a)[1])
  })
  output$pl_socio_cross <- renderPlotly({ req(input$socio_a, input$socio_b); plot_cross(dados_filtrados(), input$socio_a, input$socio_b) })
  
  # --------- Suporte ---------
  output$ui_suporte_sel  <- renderUI({ choices <- if (length(col_suporte)) col_suporte else col_cat; selectInput("suporte_col","Coluna:", choices=choices) })
  output$pl_suporte      <- renderPlotly({ req(input$suporte_col); plot_cat(dados_filtrados(), input$suporte_col) })
  output$ui_suporte_cross_a <- renderUI({ selectInput("suporte_a","Eixo A:", choices=col_cat, selected=input$suporte_col) })
  output$ui_suporte_cross_b <- renderUI({
    selectInput("suporte_b","Eixo B (comparar):", choices=setdiff(col_cat, input$suporte_a),
                selected = if (!is.null(col_setor)) col_setor else setdiff(col_cat, input$suporte_a)[1])
  })
  output$pl_suporte_cross <- renderPlotly({ req(input$suporte_a, input$suporte_b); plot_cross(dados_filtrados(), input$suporte_a, input$suporte_b) })
  
  # --------- Texto ---------
  palavras_tidy <- reactive({
    req(input$tx_col)
    df <- dados_filtrados() %>%
      select(texto = .data[[input$tx_col]]) %>%
      mutate(texto = as.character(texto)) %>%
      filter(!is.na(texto), nchar(texto) > 0)
    if (!nrow(df)) return(tibble::tibble(palavra = character(), n = numeric()))
    df %>%
      unnest_tokens(palavra, texto) %>%
      filter(!palavra %in% stopwords::stopwords("pt"),
             str_detect(palavra, "[a-záéíóúâêôãõç]"))
  })
  output$tx_top_plot <- renderPlotly({
    req(input$tx_col)
    freq <- palavras_tidy() %>% count(palavra, sort = TRUE) %>% slice_head(n = input$tx_topn)
    if (!nrow(freq)) return(NULL)
    p <- ggplot(freq, aes(x = reorder(palavra, n), y = n, text = paste0("Palavra: ", palavra, "<br>N: ", n))) +
      geom_col() + coord_flip() + labs(x = NULL, y = "Frequência") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  output$tx_wordcloud <- renderPlot({
    freq <- palavras_tidy() %>% count(palavra, sort = TRUE)
    if (!nrow(freq)) return(invisible(NULL))
    wordcloud(words = freq$palavra, freq = freq$n, max.words = 100, colors = brewer.pal(8, "Dark2"))
  })
  output$tx_sent_plot <- renderPlotly({
    pal <- palavras_tidy(); if (!nrow(pal)) return(NULL)
    senti <- pal %>%
      inner_join(lexiconPT::oplexicon_v3.0, by = c("palavra" = "term")) %>%
      mutate(sent = case_when(polarity > 0 ~ "Positivo", polarity < 0 ~ "Negativo", TRUE ~ "Neutro")) %>%
      count(sent)
    if (!nrow(senti)) {
      p <- ggplot(data.frame(sent = "Sem correspondência no léxico", n = 1),
                  aes(x = sent, y = n, text = "Sem dados de sentimento suficientes")) +
        geom_col() + labs(x = NULL, y = NULL) + theme_minimal()
      return(ggplotly(p, tooltip = "text"))
    }
    p <- ggplot(senti, aes(x = sent, y = n, text = paste0(sent, ": ", n))) +
      geom_col() + labs(x = NULL, y = "Frequência") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui, server)
