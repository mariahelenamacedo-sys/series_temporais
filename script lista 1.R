#Exercício de Séries Temporais em R
# 1 questao 
#Instalar e carregar pacotes
install.packages(c("tidyverse","lubridate","tsibble",
                   "feasts","fable","patchwork"))

library(tidyverse)
library(lubridate)
library(tsibble)
library(feasts)
library(fable)
library(patchwork)
# [a] Baixar os dados
dados <- read.csv("D:/series/exercicio/DailyDelhiClimateTrain.csv")
#Visualizar a estrutura
str(dados)
summary(dados)
# Converter a data
dados$date <- as.Date(dados$date)
dados <- dados %>% arrange(date)
dados_ts <- dados %>% as_tsibble(index = date)
glimpse(dados_ts)



############################


#[b] Gráfico de cada variável


# Pacotes (caso ainda não tenha carregado)
library(tidyverse)
library(lubridate)

# Garantir que a data está correta
dados$date <- as.Date(dados$date)

# Ordenar por data
dados <- dados %>% arrange(date)

# =========================
# GRÁFICOS DAS SÉRIES
# =========================

# Temperatura média
ggplot(dados, aes(x = date, y = meantemp)) +
  geom_line(color = "blue") +
  labs(title = "Série Temporal - Temperatura Média",
       x = "Data", y = "Temperatura") +
  theme_minimal()

# Umidade
ggplot(dados, aes(x = date, y = humidity)) +
  geom_line(color = "darkgreen") +
  labs(title = "Série Temporal - Umidade",
       x = "Data", y = "Umidade") +
  theme_minimal()

# Velocidade do vento
ggplot(dados, aes(x = date, y = wind_speed)) +
  geom_line(color = "red") +
  labs(title = "Série Temporal - Velocidade do Vento",
       x = "Data", y = "Vento") +
  theme_minimal()

# Pressão atmosférica
ggplot(dados, aes(x = date, y = meanpressure)) +
  geom_line(color = "purple") +
  labs(title = "Série Temporal - Pressão Média",
       x = "Data", y = "Pressão") +
  theme_minimal()
##

library(patchwork)

p1 <- ggplot(dados, aes(date, meantemp)) + geom_line(color="blue") +
  labs(title="Temperatura")

p2 <- ggplot(dados, aes(date, humidity)) + geom_line(color="darkgreen") +
  labs(title="Umidade")

p3 <- ggplot(dados, aes(date, wind_speed)) + geom_line(color="red") +
  labs(title="Vento")

p4 <- ggplot(dados, aes(date, meanpressure)) + geom_line(color="purple") +
  labs(title="Pressão")

p1 + p2 + p3 + p4
#############################


# Letra (c) — Tendência e Sazonalidade
#Objetivo -> Identificar se cada série apresenta tendência 
#(crescimento/queda ao longo do tempo) e sazonalidade (padrões repetitivos).
# =========================
# LETRA (c) — STL
# =========================

# Objetivo:
# Identificar tendência (crescimento/queda) e sazonalidade (padrões repetitivos)

# =========================
# PACOTES
# =========================
library(fable)
library(feasts)
library(tsibble)
library(dplyr)

# =========================
# TEMPERATURA (meantemp)
# =========================
dados_ts %>%
  model(STL(meantemp ~ trend(window = 13))) %>%
  components() %>%
  autoplot()

# Interpretação:
# Tendência: leve variação ao longo do tempo, sem crescimento forte.
# Sazonalidade: clara (padrão anual de calor/frio).
# Conclusão: forte influência climática sazonal.

# =========================
# UMIDADE (humidity)
# =========================
dados_ts %>%
  model(STL(humidity ~ trend(window = 13))) %>%
  components() %>%
  autoplot()

# Interpretação:
# Tendência: praticamente inexistente.
# Sazonalidade: moderada, relacionada a períodos de chuva.
# Conclusão: variável sazonal, mas sem tendência de longo prazo.

# =========================
# VELOCIDADE DO VENTO (wind_speed)
# =========================
dados_ts %>%
  model(STL(wind_speed ~ trend(window = 13))) %>%
  components() %>%
  autoplot()

# Interpretação:
# Tendência: não significativa.
# Sazonalidade: fraca ou irregular.
# Conclusão: comportamento mais aleatório.

# =========================
# PRESSÃO ATMOSFÉRICA (meanpressure)
# =========================
dados_ts %>%
  model(STL(meanpressure ~ trend(window = 13))) %>%
  components() %>%
  autoplot()

# Interpretação:
# Tendência: estável.
# Sazonalidade: baixa ou quase inexistente.
# Conclusão: variável mais estacionária do conjunto.
###################################################
# =========================
# LETRA (d) — MENSAL
# =========================

# Pacotes
library(tidyverse)
library(tsibble)
library(lubridate)
library(fable)
library(feasts)
library(ggplot2)
library(patchwork)

# =========================
# 1. CRIAR SÉRIE MENSAL
# =========================
mensal <- dados %>%
  mutate(mes = yearmonth(date)) %>%
  group_by(mes) %>%
  summarise(
    meantemp = mean(meantemp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    wind_speed = mean(wind_speed, na.rm = TRUE),
    meanpressure = mean(meanpressure, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  as_tsibble(index = mes)

# =========================
# 2. GRÁFICOS INDIVIDUAIS
# =========================

g1 <- ggplot(mensal, aes(mes, meantemp)) +
  geom_line(color = "blue") +
  labs(title = "Temperatura (Mensal)") +
  theme_minimal()

g2 <- ggplot(mensal, aes(mes, humidity)) +
  geom_line(color = "darkgreen") +
  labs(title = "Umidade (Mensal)") +
  theme_minimal()

g3 <- ggplot(mensal, aes(mes, wind_speed)) +
  geom_line(color = "red") +
  labs(title = "Vento (Mensal)") +
  theme_minimal()

g4 <- ggplot(mensal, aes(mes, meanpressure)) +
  geom_line(color = "purple") +
  labs(title = "Pressão (Mensal)") +
  theme_minimal()

# =========================
# 3. GRÁFICO LADO A LADO (2x2)
# =========================
(g1 | g2) /
  (g3 | g4)

# =========================
# 4. STL (TENDÊNCIA E SAZONALIDADE)
# =========================

mensal %>%
  model(STL(meantemp ~ trend(window = 7))) %>%
  components() %>%
  autoplot()

mensal %>%
  model(STL(humidity ~ trend(window = 7))) %>%
  components() %>%
  autoplot()

mensal %>%
  model(STL(wind_speed ~ trend(window = 7))) %>%
  components() %>%
  autoplot()

mensal %>%
  model(STL(meanpressure ~ trend(window = 7))) %>%
  components() %>%
  autoplot()

###########################

#Letra (e) — Série com frequência trimestral
#Objetivo
#Transformar os dados diários em trimestrais e repetir:
#gráfico da série
#análise de tendência
#análise de sazonalidade
#comparação com diário e mensal
# =========================
# PACOTES
# =========================
library(tidyverse)
library(lubridate)
library(tsibble)
library(fable)
library(feasts)
library(ggplot2)
library(patchwork)

# =========================
# CRIAR SÉRIE TRIMESTRAL
# =========================
trimestral <- dados %>%
  mutate(tri = yearquarter(date)) %>%
  group_by(tri) %>%
  summarise(
    meantemp = mean(meantemp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    wind_speed = mean(wind_speed, na.rm = TRUE),
    meanpressure = mean(meanpressure, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  as_tsibble(index = tri)

# =========================
# GRÁFICOS INDIVIDUAIS
# =========================

g1 <- ggplot(trimestral, aes(tri, meantemp)) +
  geom_line(color = "blue") +
  labs(title = "Temperatura (Trimestral)") +
  theme_minimal()

g2 <- ggplot(trimestral, aes(tri, humidity)) +
  geom_line(color = "darkgreen") +
  labs(title = "Umidade (Trimestral)") +
  theme_minimal()

g3 <- ggplot(trimestral, aes(tri, wind_speed)) +
  geom_line(color = "red") +
  labs(title = "Vento (Trimestral)") +
  theme_minimal()

g4 <- ggplot(trimestral, aes(tri, meanpressure)) +
  geom_line(color = "purple") +
  labs(title = "Pressão (Trimestral)") +
  theme_minimal()

# =========================
# LADO A LADO (2x2)
# =========================
(g1 | g2) /
  (g3 | g4)


##############################3


# questao 2
####

# =========================
library(tidyverse)
library(lubridate)
library(patchwork)
"D:/series/quetao 2/vaccinations.csv"
read.csv(file.choose())
dados_covid <- read.csv("D:/series/quetao 2/vaccinations.csv")
str(dados)
# Preparar dados (Brasil como exemplo)
covid_br <- dados_covid %>%
  filter(location == "Brazil") %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)
#################

# =========================
# PACOTES
# =========================
library(tidyverse)
library(lubridate)
library(patchwork)
library(fable)
library(feasts)
library(tsibble)

# =========================
# LEITURA DOS DADOS
# =========================
dados_covid <- read.csv("D:/series/quetao 2/vaccinations.csv")

# =========================
# PREPARAÇÃO (BRASIL)
# =========================
covid_br <- dados_covid %>%
  filter(location == "Brazil") %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# =========================
# (a) GRÁFICOS DAS SÉRIES
# =========================

g1 <- ggplot(covid_br, aes(date, total_vaccinations)) +
  geom_line(color = "blue") +
  labs(title = "Total de Vacinações - Brasil") +
  theme_minimal()

g2 <- ggplot(covid_br, aes(date, people_vaccinated)) +
  geom_line(color = "darkgreen") +
  labs(title = "Pessoas vacinadas - Brasil") +
  theme_minimal()

g3 <- ggplot(covid_br, aes(date, people_fully_vaccinated)) +
  geom_line(color = "red") +
  labs(title = "Totalmente vacinados - Brasil") +
  theme_minimal()

g4 <- ggplot(covid_br, aes(date, daily_vaccinations)) +
  geom_line(color = "purple") +
  labs(title = "Vacinações diárias - Brasil") +
  theme_minimal()

# =========================
# VISUALIZAÇÃO LADO A LADO
# =========================
(g1 | g2) /
  (g3 | g4)

# =========================
# (b) ANÁLISE DE TENDÊNCIA (STL SIMPLES)
# =========================
# PACOTES
# =========================
library(tidyverse)
library(lubridate)
library(patchwork)

# =========================
# DADOS
# =========================
dados_covid <- read.csv("D:/series/quetao 2/vaccinations.csv")

covid_br <- dados_covid %>%
  filter(location == "Brazil") %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# =========================
# GRÁFICOS (VARIÁVEIS PRINCIPAIS)
# =========================

g1 <- ggplot(covid_br, aes(date, total_vaccinations)) +
  geom_line(color = "blue") +
  labs(title = "Vacinação Total") +
  theme_minimal()

g2 <- ggplot(covid_br, aes(date, people_vaccinated)) +
  geom_line(color = "darkgreen") +
  labs(title = "Pessoas Vacinadas") +
  theme_minimal()

g3 <- ggplot(covid_br, aes(date, people_fully_vaccinated)) +
  geom_line(color = "red") +
  labs(title = "Totalmente Vacinados") +
  theme_minimal()

g4 <- ggplot(covid_br, aes(date, daily_vaccinations)) +
  geom_line(color = "purple") +
  labs(title = "Vacinação Diária") +
  theme_minimal()

# =========================
# LADO A LADO (2x2)
# =========================
(g1 | g2) /
  (g3 | g4)

# questao 3 library(tidyverse)
library(lubridate)
library(patchwork)

dados_desmat <- read.csv("D:/series/questao3/desmatamento_prodes.csv")
str(dados_desmat)
#library(tidyverse)

dados_desmat <- read.csv("D:/series/questao3/desmatamento_prodes.csv")

# transformar para formato longo (ESSENCIAL)
dados_long <- dados_desmat %>%
  pivot_longer(
    cols = acre:tocantins,
    names_to = "estado",
    values_to = "desmatamento"
  )

# gráfico lado a lado (TODOS OS ESTADOS)
ggplot(dados_long, aes(x = referencia, y = desmatamento)) +
  geom_line(color = "darkgreen") +
  facet_wrap(~ estado, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Desmatamento por Estado (1988–atual)",
    x = "Ano",
    y = "Área desmatada"
  )
