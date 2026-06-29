# VENDAS NO VAREJO (FRED)
# Pacotes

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
  "fable",
  "TTR",
  "imputeTS",
  "dplyr",
  "lubridate",
  "gt"
))

#Bibliotecas
library(quantmod)
library(forecast)
library(ggplot2)
library(tseries)
library(zoo)
library(fpp3)
library(psych)
library(moments)
library(tsibble)
library(feasts)
library(fable)
library(dplyr)
library(lubridate)
library(TTR)
library(imputeTS)

# IMPORTAR SÉRIE (VENDAS NO VAREJO)
# Retail Sales (FRED)
getSymbols("RSAFS", src = "FRED")

head(RSAFS)
tail(RSAFS)
class(RSAFS)

# TRANSFORMAR EM SÉRIE TEMPORAL
vendas.ts <- ts(
  as.numeric(RSAFS),
  start = c(1992, 1),
  frequency = 12
)

plot(
  vendas.ts,
  col = "blue",
  lwd = 2,
  main = "Vendas no Varejo - EUA",
  ylab = "Milhões de dólares",
  xlab = "Ano"
)

# ESTATÍSTICA DESCRITIVA
dados <- data.frame(Vendas = as.numeric(RSAFS))

str(dados)
summary(dados)
psych::describe(dados)

var(dados$Vendas)
sd(dados$Vendas)
100 * sd(dados$Vendas) / mean(dados$Vendas)

skewness(dados$Vendas)
kurtosis(dados$Vendas)

# HISTOGRAMA E BOXPLOT
hist(
  dados$Vendas,
  col = "pink",
  main = "Histograma - Vendas no Varejo",
  xlab = "Vendas"
)
serie <- tibble(
  data = seq(as.Date("1992-01-01"),
             by = "month",
             length.out = length(RSAFS)),
  Vendas = as.numeric(RSAFS)
)
ggplot(serie_box, aes(x = mes, y = Vendas, fill = mes)) +
  geom_boxplot() +
  scale_fill_brewer(palette = "Set3") +
  labs(
    title = "Boxplot mensal das Vendas no Varejo",
    x = "Mês",
    y = "Vendas"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
library(ggplot2)
library(dplyr)
library(lubridate)

# garantir formato correto
serie_box <- serie %>%
  mutate(
    mes = factor(month(data), labels = month.abb)
  )

# boxplot mensal com cores diferentes
ggplot(serie_box, aes(x = mes, y = Vendas, fill = mes)) +
  geom_boxplot() +
  scale_fill_brewer(palette = "Set3") +
  labs(
    title = "Boxplot Mensal das Vendas no Varejo",
    x = "Mês",
    y = "Vendas"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# TSIBBLE (SÉRIE MODERNA)
serie <- tibble(
  data = seq(as.Date("1992-01-01"), by = "month", length.out = length(RSAFS)),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data)
# GRÁFICO DA SÉRIE
ggplot(serie, aes(x = data, y = Vendas)) +
  geom_line(color = "blue") +
  labs(title = "Vendas no Varejo ao Longo do Tempo",
       x = "Ano",
       y = "Vendas") +
  theme_minimal()
# SAZONALIDADE (IMPORTANTE)
serie2 <- tibble(
  data = yearmonth(seq(as.Date("1992-01-01"),
                       by = "month",
                       length.out = length(RSAFS))),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data)

serie2 %>%
  gg_season(Vendas) +
  labs(title = "Sazonalidade das Vendas no Varejo")
# SUBSÉRIES SAZONAIS
serie2 %>%
  gg_subseries(Vendas) +
  labs(title = "Subseries sazonais - Vendas no Varejo")
# DECOMPOSIÇÃO
serie2 <- serie2 %>%
  tidyr::drop_na() %>%
  fill_gaps()
serie2 %>%
  model(
    classical_decomposition(Vendas, type = "multiplicative")
  ) %>%
  components() %>%
  autoplot() +
  labs(title = "Decomposição - Vendas no Varejo")
##
serie <- tibble(
  data = seq.Date(
    from = as.Date("1992-01-01"),
    by = "month",
    length.out = length(RSAFS)
  ),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data)
serie <- serie %>%
  fill_gaps() %>%
  mutate(Vendas = imputeTS::na.interpolation(Vendas))
library(feasts)
library(ggplot2)

acf_plot <- serie %>%
  ACF(Vendas, lag_max = 24) %>%
  autoplot()

pacf_plot <- serie %>%
  PACF(Vendas, lag_max = 24) %>%
  autoplot()
library(gridExtra)

gridExtra::grid.arrange(acf_plot, pacf_plot, ncol = 2)

# TREINO / TESTE
test <- tail(serie, 12)
train <- head(serie, nrow(serie) - 12)
library(ggplot2)

ggplot() +
  geom_line(data = train, aes(x = data, y = Vendas, color = "Treino")) +
  geom_line(data = test, aes(x = data, y = Vendas, color = "Teste")) +
  labs(
    title = "Divisão Treino vs Teste - Vendas no Varejo",
    x = "Tempo",
    y = "Vendas"
  ) +
  scale_color_manual(values = c("Treino" = "blue", "Teste" = "pink")) +
  theme_minimal()
#MODELOS ETS
fit <- train %>%
  model(
    SES     = ETS(Vendas ~ error("A") + trend("N") + season("N")),
    HoltA   = ETS(Vendas ~ error("A") + trend("A") + season("N")),
    HoltM   = ETS(Vendas ~ error("M") + trend("A") + season("N")),
    HW_Add  = ETS(Vendas ~ error("A") + trend("A") + season("A")),
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )
# PREVISÃO DE TODOS OS MODELOS
fc_all <- fit %>% forecast(h = 12)
# GRÁFICOS INDIVIDUAIS (COM LINHA DA SÉRIE REAL DESTACADA)
# SES
fit %>%
  select(SES) %>%
  forecast(h = 12) %>%
  autoplot(serie) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(title = "Modelo SES - Vendas no Varejo") +
  theme_minimal()
# Holt Aditivo
fit %>%
  select(HoltA) %>%
  forecast(h = 12) %>%
  autoplot(serie) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(title = "Modelo Holt Aditivo - Vendas no Varejo") +
  theme_minimal()
# Holt Multiplicativo
fit %>%
  select(HoltM) %>%
  forecast(h = 12) %>%
  autoplot(serie) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(title = "Modelo Holt Multiplicativo - Vendas no Varejo") +
  theme_minimal()
# Holt-Winters Aditivo
fit %>%
  select(HW_Add) %>%
  forecast(h = 12) %>%
  autoplot(serie) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(title = "Holt-Winters Aditivo - Vendas no Varejo") +
  theme_minimal()
# Holt-Winters Multiplicativo (⭐ melhor modelo)
fit %>%
  select(HW_Mult) %>%
  forecast(h = 12) %>%
  autoplot(serie) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(title = "Holt-Winters Multiplicativo - Vendas no Varejo") +
  theme_minimal()
# COMPARAÇÃO DE TODOS OS MODELOS
fc_all %>%
  autoplot(serie, level = NULL) +
  geom_line(data = serie, aes(x = data, y = Vendas),
            color = "black", linewidth = 1) +
  labs(
    title = "Comparação dos Modelos ETS - Vendas no Varejo",
    y = "Vendas",
    x = "Tempo"
  ) +
  theme_minimal()
# PREVISÃO
fc <- fit %>%
  forecast(h = 12)

fc %>%
  autoplot(train, level = NULL) +
  autolayer(test, colour = "orange") +
  labs(title = "Previsão - Vendas no Varejo")
# ACURÁCIA
accuracy(fc, test)
# . MELHOR MODELO + PREVISÃO FINAL
library(tsibble)
library(dplyr)

serie <- tibble(
  data = seq.Date(as.Date("1992-01-01"),
                  by = "month",
                  length.out = length(RSAFS)),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data)
test <- tail(serie, 12)
train <- head(serie, nrow(serie) - 12)
library(fable)
library(feasts)

fit <- train %>%
  model(
    SES     = ETS(Vendas ~ error("A") + trend("N") + season("N")),
    HoltA   = ETS(Vendas ~ error("A") + trend("A") + season("N")),
    HoltM   = ETS(Vendas ~ error("M") + trend("A") + season("N")),
    HW_Add  = ETS(Vendas ~ error("A") + trend("A") + season("A")),
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )
best_model <- train %>%
  model(
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )

final_fc <- best_model %>%
  forecast(h = 12)
final_fc %>%
  autoplot(serie, level = NULL) +
  autolayer(test, colour = "black") +
  labs(title = "Previsão Final - Vendas no Varejo")
# TABELA DE MÉTRICAS (RMSE, MAE, MAPE)
library(tsibble)
library(dplyr)
library(lubridate)

serie <- tibble(
  data = yearmonth(seq(as.Date("1992-01-01"),
                       by = "month",
                       length.out = length(RSAFS))),
  Vendas = as.numeric(RSAFS)
) %>%
  as_tsibble(index = data)
serie <- serie %>%
  fill_gaps() %>%
  mutate(Vendas = imputeTS::na.interpolation(Vendas))
test <- tail(serie, 12)
train <- head(serie, nrow(serie) - 12)
library(fable)

fit <- train %>%
  model(
    SES     = ETS(Vendas ~ error("A") + trend("N") + season("N")),
    HoltA   = ETS(Vendas ~ error("A") + trend("A") + season("N")),
    HoltM   = ETS(Vendas ~ error("M") + trend("A") + season("N")),
    HW_Add  = ETS(Vendas ~ error("A") + trend("A") + season("A")),
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )
metrics_models <- fit %>%
  forecast(h = 12) %>%
  accuracy(test)

metrics_models %>%
  select(.model, RMSE, MAE, MAPE) %>%
  arrange(RMSE)
library(gt)

metrics_models %>%
  gt() %>%
  tab_header(
    title = "Comparação dos Modelos ETS",
    subtitle = "Vendas no Varejo - Métricas de Erro"
  )
# GRÁFICO DE RESÍDUOS
Melhor modelo (HW_Mult)
best_fit <- train %>%
  model(
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )
library(feasts)

best_fit %>%
  gg_tsresiduals()
# previsao 
fc_all <- fit %>% forecast(h = 12)
fc_all %>%
  autoplot(serie, level = NULL) +
  autolayer(test, colour = "black") +
  labs(
    title = "Previsão vs Valores Reais (Teste)",
    x = "Tempo",
    y = "Vendas"
  ) +
  theme_minimal()
best_fit <- train %>%
  model(
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )

best_fc <- best_fit %>%
  forecast(h = 12)

best_fc %>%
  autoplot(serie, level = NULL) +
  autolayer(test, colour = "black") +
  labs(
    title = "Previsão Final - Holt-Winters Multiplicativo",
    x = "Tempo",
    y = "Vendas"
  ) +
  theme_minimal()


#  
library(psych)
library(dplyr)

# estatísticas descritivas
desc <- psych::describe(serie$Vendas)

# visualizar
desc
library(gt)

desc %>%
  as.data.frame() %>%
  gt() %>%
  tab_header(
    title = "Estatísticas Descritivas - Vendas no Varejo"
  )


## 
library(fable)
library(ggplot2)

# Ajustar o melhor modelo utilizando toda a série
best_model <- serie %>%
  model(
    HW_Mult = ETS(Vendas ~ error("M") + trend("A") + season("M"))
  )

# Previsão para os próximos 12 meses
final_fc <- best_model %>%
  forecast(h = 12)

# Gráfico da previsão
final_fc %>%
  autoplot(serie, level = c(80, 95)) +
  labs(
    title = "Previsão Final das Vendas no Varejo",
    subtitle = "Modelo Holt-Winters Multiplicativo",
    x = "Tempo",
    y = "Vendas"
  ) +
  theme_minimal()
