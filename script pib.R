install.packages(c(
  "quantmod",
  "forecast",
  "ggplot2",
  "tseries",
  "zoo",
  "fpp3",
  "moments",
  "psych",
  "tsibble",
  "feasts",
  "fable"
))
# Carregar os pacotes

library(quantmod)
library(forecast)
library(ggplot2)
library(tseries)
library(zoo)
library(fpp3)
library(moments)
library(psych)

#importar a serie 
getSymbols("GDP", src="FRED")

# verificar dados 
head(GDP)

tail(GDP)

class(GDP)

#Transformar em objeto TS

pib.ts <- ts(
  as.numeric(GDP),
  start=c(1947,1),
  frequency=4
)

# 
plot(
  pib.ts,
  col="blue",
  lwd=2,
  main="PIB dos Estados Unidos",
  ylab="Bilhões de dólares",
  xlab="Ano"
)

# estatistica descritiva 
dados <- data.frame(
  PIB = as.numeric(GDP)
)

#estrutura 4
str(dados)

# resumo
summary(dados)
# estatistica 
psych::describe(dados)
# variancia 
var(dados$PIB)
# desvio padrão
sd(dados$PIB)
# coeficiente 
100*sd(dados$PIB)/mean(dados$PIB)
#assemetria 
skewness(dados$PIB)
#curtose 
kurtosis(dados$PIB)
# hostograma 
hist(
  dados$PIB,
  col="pink",
  main="Histograma",
  xlab="PIB"
)
#Boxplot
boxplot(
  dados$PIB,
  col="orange",
  main="Boxplot do PIB"
)

# Visualização de dados temporais
## Bibliotecas de séries temporais
library(TSA)
library(forecast)
library(fpp3)
library(readr)
### Carregando banco de dados 
getSymbols("GDP", src="FRED")

head(dados)

# Formato TS
## Transformando a variavel Sales no formato TS
pib.ts <- ts(as.numeric(GDP), start=c(1947,1), frequency=4)
plot.ts(pib.ts)
#plot(decompose(y))
# Usando o formato tstible
### transformando para o formato tstible
library(tsibble)
library(dplyr)
library(lubridate)

serie <- tibble(
  data = seq(as.Date("1947-01-01"), by = "quarter", length.out = length(GDP)),
  PIB = as.numeric(GDP)
) %>%
  as_tsibble(index = data)

### Plot das series
serie %>%
  pivot_longer(-data) %>%
  ggplot(aes(x = data, y = value, colour = name)) +
  geom_line() +
  facet_grid(name ~ ., scales = "free_y")
ggplot(serie, aes(x = data, y = PIB)) +
  geom_line(color = "blue") +
  labs(title = "PIB ao longo do tempo",
       x = "Ano",
       y = "PIB") +
  theme_minimal()
# Identificando se existe sazonalidade na série
### Estudando a sazonalidade
library(tsibble)
library(dplyr)

serie <- tibble(
  data = seq(as.Date("1947-01-01"), by = "quarter", length.out = length(GDP)),
  PIB = as.numeric(GDP)
) %>%
  as_tsibble(index = data)
serie <- serie %>% fill_gaps()

library(feasts)

serie2 <- tibble(
  data = yearquarter(seq(as.Date("1947-01-01"), by = "quarter", length.out = length(GDP))),
  PIB = as.numeric(GDP)
) %>%
  as_tsibble(index = data)

serie2 %>%
  gg_season(PIB) +
  labs(title = "Sazonalidade do PIB")
### subgraficos 
library(tsibble)
library(dplyr)
library(lubridate)

serie2 <- tibble(
  data = yearquarter(seq(as.Date("1947-01-01"), by = "quarter", length.out = length(GDP))),
  PIB = as.numeric(GDP)
) %>%
  as_tsibble(index = data)
serie2 <- serie2 %>% tidyr::drop_na()
library(feasts)

serie2 %>%
  gg_subseries(PIB) +
  labs(
    y = "PIB",
    title = "Subseries sazonais do PIB"
  )
# Extraindo os componentes de uma serie temporal
# Decomposição aditiva
install.packages("imputeTS")  # só se ainda não tiver
library(imputeTS)
serie <- serie %>%
  mutate(PIB = zoo::na.approx(PIB, na.rm = FALSE))
classical_decomposition(PIB, type = "additive")
library(tsibble)
library(dplyr)
library(imputeTS)
library(fable)
library(feasts)
library(ggplot2)

serie <- serie %>%
  fill_gaps() %>%
  mutate(PIB = na.interpolation(PIB))
serie %>%
  model(
    classical_decomposition(PIB, type = "additive")
  ) %>%
  components() %>%
  autoplot() +
  labs(title = "Decomposição clássica aditiva do PIB")

# Decomposição multiplicativa
serie %>%
  model(
    classical_decomposition(PIB, type = "multiplicative")
  ) %>%
  components() %>%
  autoplot() +
  labs(title = "Decomposição clássica multiplicativa do PIB")
# Médias Móveis aplicações pib
library(quantmod)

getSymbols("GDPC1",
           src = "FRED",
           from = "1947-01-01",
           to   = "2026-01-01")

pib <- GDPC1
getSymbols("GDPC1", src = "FRED")
head(GDPC1$GDPC1)
getSymbols("GDPC1", src = "FRED")
library(ggplot2)

chartSeries(GDPC1,
            theme = chartTheme("white"),
            name = "PIB Real (FRED)")
# Calculando as médias móveis simples e exponencial para o pib 
library(quantmod)
library(TTR)

# PIB (FRED)
getSymbols("GDPC1", src = "FRED")

pib <- GDPC1
# SMA (médias móveis simples)
SMA4 <- SMA(pib, n = 4)   # 1 ano
SMA8 <- SMA(pib, n = 8)   # 2 anos

# EMA (médias móveis exponenciais)
EMA4 <- EMA(pib, n = 4)
EMA8 <- EMA(pib, n = 8)
# 
rm(list = ls())
library(quantmod)
library(TTR)
library(ggplot2)
getSymbols("GDPC1", src = "FRED")

pib <- GDPC1
SMA4 <- SMA(pib, n = 4)
SMA8 <- SMA(pib, n = 8)
dados <- data.frame(
  data = zoo::index(pib),
  PIB = as.numeric(pib),
  SMA4 = as.numeric(SMA4),
  SMA8 = as.numeric(SMA8)
)
dados <- na.omit(dados)
ggplot(dados, aes(x = data)) +
  geom_line(aes(y = PIB, color = "PIB")) +
  geom_line(aes(y = SMA4, color = "SMA4")) +
  geom_line(aes(y = SMA8, color = "SMA8")) +
  labs(title = "PIB com Médias Móveis",
       x = "Ano",
       y = "PIB") +
  scale_color_manual(values = c(
    "PIB" = "black",
    "SMA4" = "blue",
    "SMA8" = "red"
  )) +
  theme_minimal()

# library(quantmod)
library(TTR)

getSymbols("GDPC1", src = "FRED")

pib <- GDPC1

SMA4 <- SMA(pib, n = 4)   # 1 ano
chartSeries(pib,
            theme = chartTheme("white"),
            name = "PIB com Médias Móveis")

addTA(SMA4,
      on = 1,
      col = "blue",
      lwd = 2)
# 
library(quantmod)
library(TTR)

getSymbols("GDPC1", src = "FRED")

pib <- GDPC1

# criar média móvel
SMA200 <- SMA(pib, n = 200)

# gráfico
chartSeries(pib,
            theme = chartTheme("white"),
            name = "PIB com Média Móvel")

addTA(SMA200,
      on = 1,
      col = "darkblue",
      lwd = 2)
# Médias móveis exponencial
library(quantmod)
library(TTR)

getSymbols("GDPC1", src = "FRED")

pib <- GDPC1

# Médias móveis exponenciais
EMA4  <- EMA(pib, n = 4)
EMA8  <- EMA(pib, n = 8)
EMA20 <- EMA(pib, n = 20)

# gráfico base
chartSeries(pib,
            theme = chartTheme("white"),
            name = "PIB com EMAs")

# adicionando linhas
addTA(EMA4,  on = 1, col = "blue",  lwd = 2)
addTA(EMA8,  on = 1, col = "green", lwd = 2)
addTA(EMA20, on = 1, col = "red",   lwd = 1)
# library(quantmod)
library(TTR)

getSymbols("GDPC1", src = "FRED")

pib <- GDPC1

EMA200 <- EMA(pib, n = 200)
chartSeries(pib,
            theme = chartTheme("white"),
            name = "PIB com EMA200")

addTA(EMA200,
      on = 1,
      col = "darkred",
      lwd = 1)
#############################################

# =========================
# 📦 BIBLIOTECAS
# =========================
library(TSA)
library(forecast)
library(fpp3)
library(readr)
library(dplyr)
library(ggplot2)

# =========================
# 📥 CARREGAR PIB (FRED)
# =========================
library(quantmod)
library(zoo)

getSymbols("GDPC1", src = "FRED")

dados <- data.frame(
  Quarter = as.Date(zoo::index(GDPC1)),
  PIB = as.numeric(GDPC1)
)
# =========================
# 📊 TRANSFORMAR EM TSIBBLE
# =========================
serie <- dados %>%
  as_tsibble(index = Quarter)

serie

head(serie)
tail(serie)

# =========================
# 📈 PLOT DA SÉRIE
# =========================
serie %>%
  ggplot(aes(x = Quarter, y = PIB)) +
  geom_line() +
  labs(title = "PIB Real (GDPC1)",
       y = "PIB",
       x = "Tempo")

# =========================
# 📉 ACF e PACF
# =========================
library(feasts)
library(ggplot2)
library(gridExtra)

# ACF do PIB
acf_pib <- serie %>%
  ACF(PIB, lag_max = 20) %>%
  autoplot() +
  labs(title = "ACF do PIB")

# PACF do PIB
pacf_pib <- serie %>%
  PACF(PIB, lag_max = 20) %>%
  autoplot() +
  labs(title = "PACF do PIB")

# Mostrar lado a lado
gridExtra::grid.arrange(acf_pib, pacf_pib, ncol = 2)

# =========================
# 📆 TREINO / TESTE
# =========================
rm(list = ls())

library(quantmod)
library(tsibble)
library(dplyr)
library(fable)
library(feasts)
library(ggplot2)
getSymbols("GDPC1", src = "FRED")

dados <- data.frame(
  Quarter = zoo::index(GDPC1),
  PIB = as.numeric(GDPC1)
)
serie <- tsibble(
  Quarter = yearquarter(dados$Quarter),
  PIB = dados$PIB,
  index = Quarter
)
head(serie)
tail(serie)

# TESTE (últimos 8)
test <- tail(serie, 8)

# TREINO (restante)
train <- head(serie, nrow(serie) - 8)

library(ggplot2)

ggplot() +
  geom_line(data = train, aes(x = Quarter, y = PIB, color = "Treino")) +
  geom_line(data = test, aes(x = Quarter, y = PIB, color = "Teste")) +
  labs(
    title = "Divisão Treino vs Teste (PIB)",
    x = "Tempo",
    y = "PIB"
  ) +
  scale_color_manual(values = c("Treino" = "blue", "Teste" = "black")) +
  theme_minimal()
# =========================
# 📊 MODELOS ETS
# =========================
pib_fit <- train %>%
  model(
    SES     = ETS(PIB ~ error("A") + trend("N") + season("N")),
    HoltA   = ETS(PIB ~ error("A") + trend("A") + season("N")),
    HoltM   = ETS(PIB ~ error("M") + trend("A") + season("N")),
    HW_Add  = ETS(PIB ~ error("A") + trend("A") + season("A")),
    HW_Mult = ETS(PIB ~ error("M") + trend("A") + season("M"))
  )

# =========================
# 🔮 PREVISÃO (h = 4)
# =========================
pib_fc <- pib_fit %>%
  forecast(h = 8)
# =========================
# 📊 GRÁFICO PREVISÃO + TESTE
# =========================
pib_fc %>%
  autoplot(train, level = NULL) +
  autolayer(test, colour = "black") +
  labs(
    y = "PIB",
    title = "Previsão do PIB (ETS) - Teste n = 8"
  ) +
  guides(colour = guide_legend(title = "Forecast"))
# =========================
# 📏 ACURÁCIA
# =========================
accuracy(pib_fc, test)

#=========================

pib_fit %>%
  select(SES) %>%
  forecast(h = 8) %>%
  autoplot(serie) +
  labs(title = "Modelo SES - PIB", y = "PIB")


pib_fit %>%
  select(HoltA) %>%
  forecast(h = 8) %>%
  autoplot(serie) +
  labs(title = "Modelo Holt Aditivo - PIB", y = "PIB")


pib_fit %>%
  select(HoltM) %>%
  forecast(h = 8) %>%
  autoplot(serie) +
  labs(title = "Modelo Holt Multiplicativo - PIB", y = "PIB")


pib_fit %>%
  select(HW_Add) %>%
  forecast(h = 8) %>%
  autoplot(serie) +
  labs(title = "Holt-Winters Aditivo - PIB", y = "PIB")


pib_fit %>%
  select(HW_Mult) %>%
  forecast(h = 8) %>%
  autoplot(serie) +
  labs(title = "Holt-Winters Multiplicativo - PIB", y = "PIB")



#==========================

#GRÁFICO COM TODOS OS MODELOS JUNTOS (COMPARAÇÃO)
library(fabletools)

pib_fc_all <- pib_fit %>%
  forecast(h = 8)

pib_fc_all %>%
  autoplot(serie, level = NULL) +
  labs(
    title = "Comparação dos Modelos ETS - PIB",
    y = "PIB"
  ) +
  guides(colour = guide_legend(title = "Modelos"))




#==========================
#tabela 
accuracy(pib_fc_all, test)

# 

pib_fc <- pib_fit %>% forecast(h = 8)

pib_fc %>%
  autoplot(serie, level = NULL, facets = TRUE) +
  labs(
    title = "Comparação dos modelos ETS - PIB",
    y = "PIB",
    x = "Tempo"
  )


pib_fc %>%
  autoplot(serie, level = NULL) +
  labs(
    title = "Modelos ETS comparados - PIB",
    y = "PIB",
    x = "Tempo"
  )


pib_fc %>%
  autoplot(serie, level = NULL) +
  autolayer(test, colour = "black") +
  labs(
    title = "Modelos ETS vs valores reais (teste n = 8)",
    y = "PIB"
  )


# =========================
#tabela metricas 
library(fabletools)

# calcular métricas
metrics_models <- accuracy(pib_fc, test)

# visualizar tabela
metrics_models
library(dplyr)

metrics_models %>%
  select(.model, RMSE, MAE, MAPE) %>%
  arrange(RMSE)
# =========================

# 🏆 MELHOR MODELO
# =========================
mod_best <- serie %>%
  model(
    HW_Mult = ETS(PIB ~ error("M") + trend("A") + season("M"))
  )

mod_best %>% gg_tsresiduals()

# =========================
# 🔮 PREVISÃO FINAL
# =========================
final_fc <- mod_best %>%
  forecast(h = 4)

final_fc %>%
  autoplot(serie, level = NULL) +
  labs

############

boxplot(
  housing ~ mes,
  data = dados,
  col = "lightblue",
  main = "Sazonalidade Mensal - Housing Starts (HOUSTNSA)",
  xlab = "Mês",
  ylab = "Unidades iniciadas"
)
