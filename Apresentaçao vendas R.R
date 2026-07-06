# =====================================================
# 📊 DASHBOARD ESTATÍSTICO - VENDAS NO VAREJO (FRED)
# =====================================================

library(shiny)
library(quantmod)
library(tsibble)
library(dplyr)
library(ggplot2)
library(fable)
library(feasts)
library(imputeTS)
library(lubridate)
library(gridExtra)

# =========================
# DADOS
# =========================

getSymbols("RSAFS", src = "FRED")

serie <- tibble(
  data = seq.Date(as.Date("1992-01-01"),
                  by = "month",
                  length.out = length(RSAFS)),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data) %>%
  fill_gaps() %>%
  mutate(Vendas = na.interpolation(Vendas))

train <- serie %>% slice(1:(n() - 12))
test  <- serie %>% slice((n() - 11):n())

fit <- train %>%
  model(
    SES     = ETS(Vendas ~ error("A") + trend("N") + season("N")),
    HoltA   = ETS(Vendas ~ error("A") + trend("A") + season("N")),
    HoltM   = ETS(Vendas ~ error("M") + trend("A") + season("N")),
    HW_Add  = ETS(Vendas ~ error("A") + trend("A") + season("A")),
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )

fc_all <- fit %>% forecast(h = 12)

best_fit <- train %>%
  model(
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )

best_fc <- best_fit %>% forecast(h = 12)

# =========================
# UI
# =========================

ui <- fluidPage(
  
  titlePanel("📊 Dashboard Estatístico - Vendas no Varejo (FRED)"),
  
  sidebarLayout(
    
    sidebarPanel(
      selectInput("tab", "Escolha a análise:",
                  choices = c(
                    "📈 Série Temporal",
                    "📊 Histograma",
                    "📦 Boxplot Mensal",
                    "🔁 Sazonalidade",
                    "📉 Decomposição",
                    "📌 ACF / PACF",
                    "🧪 Treino vs Teste",
                    "🤖 Comparação de Modelos",
                    "📊 Previsão Final",
                    "📋 Métricas",
                    "🧠 Interpretação Estatística"
                  ))
    ),
    
    mainPanel(
      plotOutput("plot"),
      br(),
      tableOutput("table"),
      textOutput("texto")
    )
  )
)

# =========================
# SERVER
# =========================

server <- function(input, output) {
  
  # -------------------------
  # GRÁFICOS
  # -------------------------
  
  output$plot <- renderPlot({
    
    if (input$tab == "📈 Série Temporal") {
      
      ggplot(serie, aes(data, Vendas)) +
        geom_line(color = "blue") +
        theme_minimal() +
        labs(title = "Série Temporal das Vendas",
             subtitle = "Observa-se comportamento dinâmico ao longo do tempo")
      
    } else if (input$tab == "📊 Histograma") {
      
      hist(serie$Vendas,
           col = "pink",
           main = "Distribuição Empírica das Vendas",
           xlab = "Vendas")
      
    } else if (input$tab == "📦 Boxplot Mensal") {
      
      serie_box <- serie %>%
        mutate(mes = factor(month(data), labels = month.abb))
      
      ggplot(serie_box, aes(mes, Vendas, fill = mes)) +
        geom_boxplot() +
        theme_minimal() +
        theme(legend.position = "none") +
        labs(title = "Distribuição Condicional por Sazonalidade")
      
    } else if (input$tab == "🔁 Sazonalidade") {
      
      serie %>%
        gg_season(Vendas) +
        labs(title = "Estrutura Sazonal da Série")
      
    } else if (input$tab == "📉 Decomposição") {
      
      serie %>%
        model(STL(Vendas)) %>%
        components() %>%
        autoplot() +
        labs(title = "Decomposição STL (Tendência + Sazonalidade + Ruído)")
      
    } else if (input$tab == "📌 ACF / PACF") {
      
      acf_plot <- serie %>% ACF(Vendas) %>% autoplot()
      pacf_plot <- serie %>% PACF(Vendas) %>% autoplot()
      
      gridExtra::grid.arrange(acf_plot, pacf_plot, ncol = 2)
      
    } else if (input$tab == "🧪 Treino vs Teste") {
      
      ggplot() +
        geom_line(data = train, aes(data, Vendas, color = "Treino")) +
        geom_line(data = test, aes(data, Vendas, color = "Teste")) +
        scale_color_manual(values = c("Treino" = "blue", "Teste" = "red")) +
        theme_minimal() +
        labs(title = "Validação Out-of-Sample")
      
    } else if (input$tab == "🤖 Comparação de Modelos") {
      
      fc_all %>%
        autoplot(serie, level = NULL) +
        theme_minimal() +
        labs(title = "Comparação dos Modelos ETS")
      
    } else if (input$tab == "📊 Previsão Final") {
      
      best_fc %>%
        autoplot(serie, level = c(80, 95)) +
        autolayer(test, colour = "black") +
        theme_minimal() +
        labs(title = "Previsão Final - Holt-Winters Multiplicativo")
    }
  })
  
  # -------------------------
  # MÉTRICAS
  # -------------------------
  
  output$table <- renderTable({
    
    if (input$tab == "📋 Métricas") {
      
      fc_all %>%
        accuracy(test) %>%
        select(.model, RMSE, MAE, MAPE) %>%
        arrange(RMSE)
    }
  })
  
  # -------------------------
  # INTERPRETAÇÃO ESTATÍSTICA
  # -------------------------
  
  output$texto <- renderText({
    
    switch(input$tab,
           
           "📈 Série Temporal" =
             " Série apresenta comportamento crescente ao longo do tempo Forte padrão de sazonalidade mensal Oscilações regulares ao longo dos anos Presença de estrutura temporal bem definida ",
           
           "📊 Histograma" =
             "O histograma estima a distribuição empírica da variável, permitindo avaliar assimetria, curtose e desvios da normalidade estatística.",
           
           "📦 Boxplot Mensal" =
             "O boxplot representa a distribuição condicional das vendas por sazonalidade, permitindo identificar heterogeneidade de variância ao longo do ano.",
           
           "🔁 Sazonalidade" =
             "A sazonalidade evidencia padrões periódicos determinísticos com período fixo, característico de séries econômicas mensais.",
           
           "📉 Decomposição" =
             "A decomposição STL separa a série em tendência, sazonalidade e componente irregular (ruído estocástico).",
           
           "📌 ACF / PACF" =
             "ACF mede autocorrelação entre defasagens e PACF isola efeitos diretos, sendo fundamentais na identificação de dependência temporal.",
           
           "🧪 Treino vs Teste" =
             "A validação out-of-sample avalia a capacidade de generalização do modelo sob dados não observados.",
           
           "🤖 Comparação de Modelos" =
             "Modelos ETS são comparados por minimização de funções de perda, como RMSE, MAE e MAPE.",
           
           "📊 Previsão Final" =
             "O modelo Holt-Winters multiplicativo assume sazonalidade proporcional à tendência, adequado para séries com crescimento não linear.",
           
           "📋 Métricas" =
             "RMSE penaliza erros grandes, MAE representa erro absoluto médio e MAPE fornece erro percentual relativo.",
           
           "🧠 Interpretação Estatística" =
             "O dashboard integra análise exploratória, inferência descritiva e modelagem preditiva de séries temporais com base em decomposição estrutural e métodos ETS."
    )
  })
}

# =========================
# EXECUTAR APP
# =========================

shinyApp(ui, server)

