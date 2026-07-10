library(tidyverse)
library(forecast)
library(sidrar)
library(tseries)
library(strucchange)
library(patchwork)
#IMPORTANDO DATASET
dados <- get_sidra(x = 8880, variable = 7169, period = "all", geo = "Brazil", classific = "c11046", category = list(56734))


glimpse(dados)


#AJUSTANDO A SERIE
dados2 <- dados %>%
  transmute(mes = lubridate::ym(`Mês (Código)`), indice = Valor) %>%
  arrange(mes)

ts <- ts(dados2$indice, start = c(lubridate::year(min(dados2$mes)), lubridate::month(min(dados2$mes))), frequency = 12)
ts

#EXPLORATORIA
autoplot(ts) +
  geom_vline(xintercept = 2020, color = "blue") +
  labs(title = "Volume de Vendas no Varejo (2022 = 100)",
       x = "Ano", y = "Número-índice")

decomposicao <- stl(ts, s.window = "periodic")
autoplot(decomposicao) +
  labs(title = "Decomposição STL da Série")


acf <- ggAcf(ts, lag.max = 48) + labs(title = "ACF - Série Completa")
pacf <- ggPacf(ts, lag.max = 48) + labs(title = "PACF - Série Completa")

acf | pacf

#TESTE DE QUEBRA
tempo <- 1:length(ts)
qlr <- Fstats(as.numeric(ts) ~ tempo)

plot(qlr)

sctest(qlr, type = "supF")

ponto_covid <- which(time(ts) == 2020)[1]

sctest(as.numeric(ts) ~ tempo, type = "Chow", point = ponto_covid)

bp <- breakpoints(as.numeric(ts) ~ tempo)
summary(bp)
plot(bp)

#SEPARANDO POR PERIODO
pre_c19 <- window(ts, end = c(2019, 12))
pos_c19 <- window(ts, start = c(2020, 1))

autoplot(pre_c19) + labs(title = "Série Pré-COVID", x = "Ano", y = "Número-índice") + theme_minimal()
autoplot(pos_c19) + labs(title = "Série Pós-COVID", x = "Ano", y = "Número-índice") + theme_minimal()

sd(pre_c19)
sd(pos_c19)

var.test(as.numeric(pre_c19), as.numeric(pos_c19))

#ACFPACF E ESTACIONARIEDADE POR PERIODO
acf_pre <- ggAcf(pre_c19, lag.max = 36) + labs(title = "ACF - Pré-COVID") + theme_minimal()
pacf_pre <- ggPacf(pre_c19, lag.max = 36) + labs(title = "PACF - Pré-COVID") + theme_minimal()

#PLOTS ACFPACF PRE
acf_pre | pacf_pre


acf_pos <- ggAcf(pos_c19, lag.max = 36) + labs(title = "ACF - Pós-COVID") + theme_minimal()
pacf_pos <- ggPacf(pos_c19, lag.max = 36) + labs(title = "PACF - Pós-COVID") + theme_minimal()

#PLOTS ACFPACF POS
acf_pos | pacf_pos

#PRE
adf.test(pre_c19)
kpss.test(pre_c19)
ndiffs(pre_c19)
nsdiffs(pre_c19)

#POS
adf.test(pos_c19)
kpss.test(pos_c19)
ndiffs(pos_c19)
nsdiffs(pos_c19)

#AJUSTE DOS MODELOS SARIMA POR PERIODO
pre_mdl <- auto.arima(pre_c19, stepwise = FALSE, approximation = FALSE)
pos_mdl <- auto.arima(pos_c19, stepwise = FALSE, approximation = FALSE)

summary(pre_mdl)
summary(pos_mdl)

#DIAGNOSTICO DE RESIDUOS
checkresiduals(pre_mdl)
checkresiduals(pos_mdl)

Box.test(residuals(pre_mdl), lag = 24, type = "Ljung-Box", fitdf = length(pre_mdl$coef))
Box.test(residuals(pos_mdl), lag = 24, type = "Ljung-Box", fitdf = length(pos_mdl$coef))

#TESTE DECISIVO: O MODELO PRE-COVID AINDA FUNCIONA DEPOIS?
previsao_pre_no_pos <- forecast(pre_mdl, h = length(pos_c19))

autoplot(previsao_pre_no_pos) +
  autolayer(pos_c19, series = "Observado (pós-COVID)") +
  labs(title = "Extrapolação do Modelo Pré-COVID",
       x = "Ano", y = "Número-índice")

acuracia_extrapolacao <- accuracy(previsao_pre_no_pos, pos_c19)
acuracia_extrapolacao
