# =========================
# 📦 BIBLIOTECAS
# =========================
library(fpp3)
library(tidyverse)
library(feasts)
library(fable)
library(gridExtra)

# =========================
# 📊 DADOS
# =========================
beer <- aus_production %>%
  select(Quarter, Beer)

# =========================
# 📈 SÉRIE TEMPORAL
# =========================
beer %>%
  autoplot(Beer) +
  labs(title = "Produção de Cerveja na Austrália",
       x = "Ano",
       y = "Milhões de litros")

# =========================
# 📦 HISTOGRAMA
# =========================
ggplot(beer, aes(x = Beer)) +
  geom_histogram(bins = 20, fill = "steelblue") +
  labs(title = "Histograma - Produção de Cerveja")

# =========================
# 📦 BOXPLOT SAZONAL
# =========================
beer %>%
  mutate(Trimestre = quarter(Quarter)) %>%
  ggplot(aes(x = factor(Trimestre), y = Beer)) +
  geom_boxplot(fill = "orange") +
  labs(title = "Sazonalidade por trimestre",
       x = "Trimestre",
       y = "Produção")

# =========================
# 📊 ACF E PACF
# =========================
acf_plot <- beer %>%
  ACF(Beer) %>%
  autoplot() +
  labs(title = "ACF - Beer")

pacf_plot <- beer %>%
  PACF(Beer) %>%
  autoplot() +
  labs(title = "PACF - Beer")

gridExtra::grid.arrange(acf_plot, pacf_plot, ncol = 2)

# =========================
# 📉 DECOMPOSIÇÃO STL
# =========================
beer %>%
  model(STL(Beer)) %>%
  components() %>%
  autoplot() +
  labs(title = "Decomposição STL")

# =========================
# ✂️ TREINO / TESTE
# =========================
train <- beer %>% filter_index(~ "2007 Q4")
test  <- beer %>% filter_index("2008 Q1" ~ .)

# =========================
# 🤖 MODELOS ETS
# =========================
fit <- train %>%
  model(
    SES      = ETS(Beer ~ error("A") + trend("N") + season("N")),
    Holt     = ETS(Beer ~ error("A") + trend("A") + season("N")),
    HW_Add   = ETS(Beer ~ error("A") + trend("A") + season("A")),
    HW_Mult  = ETS(Beer ~ error("M") + trend("A") + season("M"))
  )

# =========================
# 🔮 PREVISÃO
# =========================
fc <- fit %>% forecast(h = nrow(test))

fc %>%
  autoplot(beer, level = NULL) +
  autolayer(test, Beer, colour = "black") +
  labs(title = "Previsão - Produção de Cerveja",
       x = "Tempo",
       y = "Milhões de litros")

# =========================
# 📏 TABELA DE MÉTRICAS
# =========================
met <- accuracy(fc, test) %>%
  select(.model, RMSE, MAE, MAPE, ME) %>%
  arrange(RMSE)

met

# =========================
# 📊 GRÁFICO RMSE
# =========================
met %>%
  ggplot(aes(x = reorder(.model, RMSE), y = RMSE)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Comparação dos Modelos - RMSE",
       x = "Modelo",
       y = "RMSE")

# =========================
# 📉 PREVISÕES POR MODELO (LADO A LADO)
# =========================
fc %>%
  autoplot(beer, level = NULL) +
  facet_wrap(~ .model, ncol = 2) +
  labs(title = "Previsões por modelo ETS",
       x = "Tempo",
       y = "Produção")

# =========================
# 🏆 MELHOR MODELO
# =========================
best_model <- met$.model[1]

fc %>%
  filter(.model == best_model) %>%
  autoplot(beer) +
  labs(title = paste("Melhor modelo:", best_model),
       y = "Produção")

#######
met <- accuracy(fc, test) %>%
  select(.model, RMSE, MAE, MAPE, ME) %>%
  arrange(RMSE)

met
install.packages("ggpubr")
library(ggpubr)

ggtexttable(met, rows = NULL)

ggsave("metricas_modelos_beer.png", width = 8, height = 4)

##############
#modelos 
png("previsoes_modelos_beer.png", width = 900, height = 500)

fc %>%
  autoplot(beer, level = NULL) +
  facet_wrap(~ .model, ncol = 2)

dev.off()
