# =============================================================================
# Objetivo: repetir as projeções locais da especificação principal (choque
#           monetário puro, 2004 em diante) com medidas de inflação que excluem
#           preços administrados e itens voláteis
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, rbcb, seasonal, AER, sandwich, here
# Fontes de dados:
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
#   - BCB/SGS 11428: IPCA itens livres, variação mensal (%)
#   - BCB/SGS 11427: núcleo por exclusão, sem monitorados e alimentos no
#     domicílio, variação mensal (%)
#   - BCB/SGS 4466: núcleo de médias aparadas com suavização, variação
#     mensal (%)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(seasonal)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
inicio_coleta <- as.Date("1999-07-01")
horizontes <- 0:48

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)
nomes_controles <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)


# 2. Coleta ----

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

medidas_inflacao <- tribble(
  ~medida,                                    ~codigo_sgs,
  "IPCA itens livres",                         11428,
  "Núcleo por exclusão (EX0)",                 11427,
  "Núcleo de médias aparadas com suavização",  4466
)

inflacao_medidas_bruto <- medidas_inflacao |>
  mutate(dados = map(codigo_sgs, \(codigo) coletar_serie_sgs(codigo, "variacao_mensal", inicio_coleta))) |>
  unnest(dados)

write_csv(
  mutate(inflacao_medidas_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("ipca_livres_nucleos_coleta_", data_coleta, ".csv"))
)


# 3. Dessazonalização e índice de preços ----

# X-13 sem transformação logarítmica (há variações negativas); o índice de
# preços em log é a soma acumulada das variações dessazonalizadas
construir_log_preco <- function(dados_medida) {
  dados_medida <- arrange(dados_medida, date)

  serie_ts <- ts(
    dados_medida$variacao_mensal,
    start = c(year(min(dados_medida$date)), month(min(dados_medida$date))),
    frequency = 12
  )
  variacao_dessazonalizada <- as.numeric(final(seas(serie_ts, transform.function = "none")))

  tibble(
    mes = floor_date(dados_medida$date, "month"),
    log_preco_medida = cumsum(log(1 + variacao_dessazonalizada / 100))
  )
}

precos_por_medida <- inflacao_medidas_bruto |>
  nest(dados_medida = c(date, variacao_mensal)) |>
  mutate(precos = map(dados_medida, construir_log_preco)) |>
  dplyr::select(medida, precos) |>
  unnest(precos)


# 4. Projeções locais ----

# Mesma especificação do script 12, trocando só a variável de preço
estimar_projecao_local_iv <- function(nome_medida, variavel_juros, instrumento, horizonte) {
  dados_horizonte <- base_mensal |>
    left_join(
      filter(precos_por_medida, medida == nome_medida) |> dplyr::select(-medida),
      by = "mes", relationship = "one-to-one"
    ) |>
    arrange(mes) |>
    mutate(resposta = 100 * (lead(log_preco_medida, horizonte) - lag(log_preco_medida))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, nomes_controles)))

  termos_controle <- paste(nomes_controles, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~", variavel_juros, "+", termos_controle,
      "|", instrumento, "+", termos_controle
    )),
    data = dados_horizonte
  )
  erro_padrao <- sqrt(diag(NeweyWest(modelo_iv, lag = horizonte + 1, prewhite = FALSE)))[variavel_juros]
  efeito <- coef(modelo_iv)[variavel_juros]

  tibble(
    horizonte = horizonte,
    efeito = efeito,
    erro_padrao = erro_padrao,
    limite_inferior_68 = efeito - erro_padrao,
    limite_superior_68 = efeito + erro_padrao,
    limite_inferior_90 = efeito - 1.645 * erro_padrao,
    limite_superior_90 = efeito + 1.645 * erro_padrao
  )
}

regressoes <- tribble(
  ~regressao,                    ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",   "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12m, trajetória",       "variacao_di_12m",  "choque_trajetoria_monetario"
)

respostas_medidas <- expand_grid(
  medida = medidas_inflacao$medida, regressoes, horizonte = horizontes
) |>
  mutate(resultado = pmap(list(medida, variavel_juros, instrumento, horizonte), estimar_projecao_local_iv)) |>
  dplyr::select(medida, regressao, resultado) |>
  unnest(resultado)

respostas_medidas |>
  filter(horizonte %in% c(6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(medida, regressao, horizonte, efeito, estatistica_t) |>
  mutate(across(c(efeito, estatistica_t), \(valor) round(valor, 2))) |>
  arrange(regressao, medida, horizonte) |>
  print(n = Inf)

write_csv(
  respostas_medidas,
  here("outputs", "tabelas", "robustez_ipca_livres_nucleos.csv")
)


# 5. Gráfico ----

grafico_medidas <- ggplot(respostas_medidas, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.7) +
  facet_grid(regressao ~ medida, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Robustez: resposta de medidas de inflação a uma alta de 1 p.p. nos juros",
    subtitle = "Choque monetário puro, 2004 em diante. Faixas de 68% e 90%",
    x = "meses depois do choque", y = "% (variação acumulada do índice)",
    caption = paste("Fonte: BCB/SGS (11428, 11427, 4466), B3 e Yahoo Finance. Coleta:", data_coleta)
  ) +
  theme_minimal()

print(grafico_medidas)

ggsave(
  here("outputs", "graficos", "robustez_ipca_livres_nucleos.png"),
  grafico_medidas, width = 11, height = 6.5, dpi = 300
)

sessionInfo()
