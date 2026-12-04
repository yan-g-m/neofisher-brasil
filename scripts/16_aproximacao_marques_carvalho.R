# =============================================================================
# Objetivo: aproximar a regressão cointegrante de Marques e Carvalho (2022),
#           que encontram efeito neofisheriano de longo prazo no Brasil com
#           dados mensais de 1994 a 2019, e verificar se o resultado depende
#           do período de desinflação dos anos 1990
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, rbcb, urca, sandwich, here
# Fontes de dados (BCB/SGS):
#   - 433: IPCA, variação mensal (%)
#   - 4189: Selic acumulada no mês, anualizada base 252 (% a.a.)
# Observação: aproximação, não replicação exata. As séries e as especificações
#   do artigo original não foram conferidas; só o estimador D-OLS é usado
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(urca)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
defasagens_dols <- 6


# 2. Dados ----

# A API do SGS às vezes devolve erro temporário (502, 503); tenta de novo
# até cinco vezes, com espera crescente, antes de desistir
baixar_janela_sgs <- function(codigo_sgs, inicio, fim, tentativas = 5) {
  for (tentativa in seq_len(tentativas)) {
    resultado <- tryCatch(
      get_series(codigo_sgs, start_date = inicio, end_date = fim),
      error = \(erro) erro
    )
    if (!inherits(resultado, "error")) return(resultado)

    message(
      "SGS ", codigo_sgs, ": falha na tentativa ", tentativa,
      " (", conditionMessage(resultado), "). Nova tentativa em ",
      10 * tentativa, " segundos"
    )
    Sys.sleep(10 * tentativa)
  }
  stop(resultado)
}

# A API do SGS recusa consultas com mais de 10 anos; coleta em janelas de 9 anos
coletar_serie_sgs <- function(codigo_sgs, nome_serie, data_inicial,
                              data_final = Sys.Date()) {
  inicios_janelas <- seq(data_inicial, data_final, by = "9 years")
  finais_janelas <- c(inicios_janelas[-1] - 1, data_final)

  map2(
    inicios_janelas, finais_janelas,
    \(inicio, fim) baixar_janela_sgs(codigo_sgs, inicio, fim)
  ) |>
    list_rbind() |>
    setNames(c("date", nome_serie)) |>
    distinct(date, .keep_all = TRUE)
}

inicio_coleta <- as.Date("1994-01-01")

ipca_mensal <- coletar_serie_sgs(433, "ipca_mensal", inicio_coleta)
selic_mensal <- coletar_serie_sgs(4189, "selic_anualizada", inicio_coleta)

juros_inflacao_mensal <- ipca_mensal |>
  inner_join(selic_mensal, by = "date", relationship = "one-to-one") |>
  transmute(
    mes = date,
    inflacao_anualizada = ((1 + ipca_mensal / 100)^12 - 1) * 100,
    selic_anualizada
  ) |>
  arrange(mes)

write_csv(
  mutate(juros_inflacao_mensal, data_coleta = data_coleta),
  here("dados", "brutos", paste0("ipca_selic_desde_1994_coleta_", data_coleta, ".csv"))
)


# 3. Amostras ----

# 1: o mais próximo do artigo (Plano Real a 2019). 2: o artigo sem 1994-1998.
# 3 e 4: regime de metas até hoje e a amostra principal deste projeto
amostras <- tribble(
  ~amostra,                        ~inicio,                ~fim,
  "1. jul/1994 a dez/2019",        as.Date("1994-07-01"),  as.Date("2019-12-01"),
  "2. jul/1999 a dez/2019",        as.Date("1999-07-01"),  as.Date("2019-12-01"),
  "3. jul/1999 até hoje",          as.Date("1999-07-01"),  max(juros_inflacao_mensal$mes),
  "4. jan/2004 até hoje",          as.Date("2004-01-01"),  max(juros_inflacao_mensal$mes)
)


# 4. Testes ----

testar_amostra <- function(amostra, inicio, fim) {
  dados_amostra <- filter(juros_inflacao_mensal, between(mes, inicio, fim))

  # Raiz unitária em nível (ADF com constante; H0: raiz unitária)
  adf_inflacao <- ur.df(dados_amostra$inflacao_anualizada, type = "drift", lags = 12, selectlags = "AIC")
  adf_selic <- ur.df(dados_amostra$selic_anualizada, type = "drift", lags = 12, selectlags = "AIC")

  # Cointegração de Phillips-Ouliaris, estatística Pz (não depende de qual
  # variável fica à esquerda). H0: sem cointegração
  teste_cointegracao <- ca.po(
    as.matrix(dados_amostra[, c("inflacao_anualizada", "selic_anualizada")]),
    demean = "constant", type = "Pz"
  )

  # D-OLS: inflação sobre Selic, com 6 avanços e defasagens da variação da
  # Selic; erro-padrão de Newey-West
  dados_dols <- dados_amostra |>
    mutate(variacao_selic = selic_anualizada - lag(selic_anualizada))

  termos_dinamicos <- map(-defasagens_dols:defasagens_dols, \(deslocamento) {
    nome <- paste0("dsel_", if (deslocamento < 0) paste0("m", abs(deslocamento)) else deslocamento)
    valores <- if (deslocamento < 0) {
      lead(dados_dols$variacao_selic, abs(deslocamento))
    } else {
      lag(dados_dols$variacao_selic, deslocamento)
    }
    tibble(!!nome := valores)
  }) |>
    list_cbind()

  dados_dols <- bind_cols(dados_dols, termos_dinamicos) |> drop_na()

  modelo_dols <- lm(
    as.formula(paste(
      "inflacao_anualizada ~ selic_anualizada +",
      paste(names(termos_dinamicos), collapse = " + ")
    )),
    data = dados_dols
  )
  erro_padrao_dols <- sqrt(diag(NeweyWest(modelo_dols, lag = 12, prewhite = FALSE)))["selic_anualizada"]

  tibble(
    amostra = amostra,
    meses = nrow(dados_amostra),
    estatistica_adf_inflacao = round(adf_inflacao@teststat[1, "tau2"], 2),
    estatistica_adf_selic = round(adf_selic@teststat[1, "tau2"], 2),
    adf_critico_5 = adf_inflacao@cval["tau2", "5pct"],
    po_estatistica = round(teste_cointegracao@teststat, 2),
    po_critico_5 = teste_cointegracao@cval[1, "5pct"],
    cointegradas_5 = teste_cointegracao@teststat > teste_cointegracao@cval[1, "5pct"],
    beta_dols = round(coef(modelo_dols)["selic_anualizada"], 2),
    t_beta_dols = round(coef(modelo_dols)["selic_anualizada"] / erro_padrao_dols, 2)
  )
}

resultados_cointegracao <- pmap(amostras, testar_amostra) |> list_rbind()

print(resultados_cointegracao, width = Inf)

write_csv(
  resultados_cointegracao,
  here("outputs", "tabelas", "aproximacao_marques_carvalho.csv")
)


# 5. Gráfico ----

grafico_juros_inflacao <- juros_inflacao_mensal |>
  pivot_longer(c(inflacao_anualizada, selic_anualizada), names_to = "serie", values_to = "taxa") |>
  mutate(serie = dplyr::recode(
    serie,
    inflacao_anualizada = "IPCA mensal anualizado",
    selic_anualizada = "Selic"
  )) |>
  ggplot(aes(mes, taxa, colour = serie)) +
  geom_vline(xintercept = as.Date("1999-07-01"), linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.5) +
  coord_cartesian(ylim = c(-5, 70)) +
  labs(
    title = "Selic e IPCA desde 1994",
    subtitle = "Linha tracejada: início do regime de metas (jul/1999). Eixo cortado em 70%",
    x = NULL, y = "% ao ano", colour = NULL,
    caption = paste("Fonte: BCB/SGS (433 e 4189). Coleta:", data_coleta)
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_juros_inflacao)

ggsave(
  here("outputs", "graficos", "selic_ipca_desde_1994.png"),
  grafico_juros_inflacao, width = 8, height = 4.5, dpi = 300
)

sessionInfo()
