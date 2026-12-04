# =============================================================================
# Objetivo: testes de robustez pré-registrados que ficaram pendentes
#   1. Notícias externas: surpresas limpas da variação dos juros americanos
#      (3 meses e 5 anos) na mesma janela
#   2. Surpresas limpas da informação pública prévia: expectativas de inflação
#      do Focus na véspera e suas revisões no mês anterior
#   3. 6 e 18 defasagens nos controles (principal: 12)
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, yfR, rb3, bizdays, AER, sandwich, here
# Fontes de dados:
#   - dados/tratados/fatores_surpresa_copom_decompostos.csv (script 11)
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
#   - dados/brutos/focus_ipca_anual_coleta_*.csv (script 14)
#   - Juros dos títulos americanos de 13 semanas (^IRX) e 5 anos (^FVX),
#     Yahoo Finance, via yfR
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 (só para o calendário de dias úteis da B3)
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(yfR)
library(rb3)
library(bizdays)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48

fatores_decompostos <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv"),
  show_col_types = FALSE
) |>
  mutate(data_depois = add.bizdays(data_evento, 1, "Brazil/B3"))


# 2. Juros americanos na janela de cada reunião ----

juros_americanos_bruto <- yf_get(
  tickers = c("^IRX", "^FVX"),
  first_date = min(fatores_decompostos$data_evento) - 10,
  last_date = data_coleta
)

write_csv(
  mutate(juros_americanos_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("juros_americanos_yahoo_coleta_", data_coleta, ".csv"))
)

juros_americanos <- juros_americanos_bruto |>
  dplyr::select(ticker, data = ref_date, taxa = price_close) |>
  mutate(ticker = dplyr::recode(ticker, "^IRX" = "eua_3m", "^FVX" = "eua_5a")) |>
  pivot_wider(names_from = ticker, values_from = taxa)

# Variação em pontos-base do fechamento do dia da decisão ao do dia útil
# seguinte. Se faltar o dado num dos dias (feriado nos EUA), usa o último
# fechamento disponível até aquela data
buscar_ultimo_fechamento <- function(data_alvo, coluna) {
  disponiveis <- juros_americanos |>
    filter(data <= data_alvo, !is.na(.data[[coluna]])) |>
    slice_max(data, n = 1, with_ties = FALSE)
  if (nrow(disponiveis) == 0) NA_real_ else disponiveis[[coluna]]
}

variacao_juros_americanos <- fatores_decompostos |>
  dplyr::select(data_evento, data_depois) |>
  mutate(
    variacao_eua_3m_pb = 100 * (map_dbl(data_depois, buscar_ultimo_fechamento, coluna = "eua_3m") -
      map_dbl(data_evento, buscar_ultimo_fechamento, coluna = "eua_3m")),
    variacao_eua_5a_pb = 100 * (map_dbl(data_depois, buscar_ultimo_fechamento, coluna = "eua_5a") -
      map_dbl(data_evento, buscar_ultimo_fechamento, coluna = "eua_5a"))
  ) |>
  dplyr::select(-data_depois)


# 3. Informação pública prévia (Focus) ----

arquivo_focus <- list.files(
  here("dados", "brutos"),
  pattern = "^focus_ipca_anual_coleta_.*\\.csv$",
  full.names = TRUE
) |>
  max()

expectativas_ipca <- read_csv(arquivo_focus, show_col_types = FALSE) |>
  filter(base == 0) |>
  transmute(
    data_pesquisa = as.Date(date),
    ano_referencia = as.integer(reference_date),
    mediana = median
  )

# Mediana da expectativa para o IPCA de um ano, na última pesquisa até uma data
buscar_expectativa <- function(data_limite, ano_referencia) {
  disponiveis <- expectativas_ipca |>
    filter(ano_referencia == !!ano_referencia, data_pesquisa < data_limite) |>
    slice_max(data_pesquisa, n = 1, with_ties = FALSE)
  if (nrow(disponiveis) == 0) NA_real_ else disponiveis$mediana
}

# Expectativas para o ano corrente e o seguinte na véspera, e revisão em
# relação a 30 dias antes
informacao_previa <- fatores_decompostos |>
  dplyr::select(data_evento) |>
  mutate(
    ano_corrente = year(data_evento),
    expectativa_ano_corrente = map2_dbl(data_evento, ano_corrente, buscar_expectativa),
    expectativa_ano_seguinte = map2_dbl(data_evento, ano_corrente + 1, buscar_expectativa),
    revisao_ano_corrente = expectativa_ano_corrente -
      map2_dbl(data_evento - 30, ano_corrente, buscar_expectativa),
    revisao_ano_seguinte = expectativa_ano_seguinte -
      map2_dbl(data_evento - 30, ano_corrente + 1, buscar_expectativa)
  ) |>
  dplyr::select(-ano_corrente)


# 4. Surpresas limpas ----

fatores_com_controles <- fatores_decompostos |>
  left_join(variacao_juros_americanos, by = "data_evento", relationship = "one-to-one") |>
  left_join(informacao_previa, by = "data_evento", relationship = "one-to-one")

# Resíduo de cada fator na regressão sobre os controles. Eventos com algum
# controle faltando ficam com NA e saem do instrumento (zero no mês)
limpar_fator <- function(dados, fator, controles) {
  formula_limpeza <- as.formula(paste(fator, "~", paste(controles, collapse = " + ")))
  regressao_limpeza <- lm(formula_limpeza, data = dados, na.action = na.exclude)

  cat(
    fator, "~", paste(controles, collapse = " + "),
    "| R2 =", round(summary(regressao_limpeza)$r.squared, 3),
    "| N =", nobs(regressao_limpeza), "\n"
  )

  as.numeric(residuals(regressao_limpeza))
}

# Separação do efeito informação pelo Ibovespa, como no script 11
separar_monetario <- function(fator, retorno_ibov) {
  if_else(!is.na(fator) & !is.na(retorno_ibov) & fator * retorno_ibov < 0, fator, 0)
}

controles_externos <- c("variacao_eua_3m_pb", "variacao_eua_5a_pb")
controles_focus <- c(
  "expectativa_ano_corrente", "expectativa_ano_seguinte",
  "revisao_ano_corrente", "revisao_ano_seguinte"
)

fatores_limpos <- fatores_com_controles |>
  mutate(
    nivel_externo = limpar_fator(fatores_com_controles, "fator_nivel_pb", controles_externos),
    trajetoria_externo = limpar_fator(fatores_com_controles, "fator_trajetoria_pb", controles_externos),
    nivel_focus = limpar_fator(fatores_com_controles, "fator_nivel_pb", controles_focus),
    trajetoria_focus = limpar_fator(fatores_com_controles, "fator_trajetoria_pb", controles_focus),
    across(
      c(nivel_externo, trajetoria_externo, nivel_focus, trajetoria_focus),
      \(fator) separar_monetario(fator, retorno_ibov),
      .names = "{.col}_monetario"
    )
  )

write_csv(fatores_limpos, here("dados", "tratados", "fatores_surpresa_limpos.csv"))

choques_limpos_mensais <- fatores_limpos |>
  mutate(mes = floor_date(data_evento, "month")) |>
  summarise(
    across(ends_with("_monetario"), \(fator) sum(fator, na.rm = TRUE) / 100),
    .by = mes
  ) |>
  rename_with(\(nome) paste0("choque_", nome), -mes)


# 5. Base mensal com defasagens extras ----

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
) |>
  left_join(choques_limpos_mensais, by = "mes", relationship = "one-to-one") |>
  mutate(across(starts_with("choque_"), \(choque) replace_na(choque, 0))) |>
  arrange(mes)

variaveis_controle <- c(
  "inflacao_mensal", "variacao_selic", "variacao_di_12m",
  "variacao_cambio", "variacao_atividade"
)

# Defasagens 13 a 18, para a especificação com 18 defasagens
defasagens_extras <- expand_grid(variavel = variaveis_controle, defasagem = 13:18) |>
  pmap(\(variavel, defasagem) {
    tibble(!!paste0(variavel, "_l", defasagem) := lag(base_mensal[[variavel]], defasagem))
  }) |>
  list_cbind()

base_mensal <- bind_cols(base_mensal, defasagens_extras)

montar_controles <- function(numero_defasagens) {
  expand_grid(variavel = variaveis_controle, defasagem = 1:numero_defasagens) |>
    mutate(nome = paste0(variavel, "_l", defasagem)) |>
    pull(nome)
}


# 6. Projeções locais ----

estimar_projecao_local_iv <- function(variavel_juros, instrumento, numero_defasagens, horizonte) {
  controles <- montar_controles(numero_defasagens)

  dados_horizonte <- base_mensal |>
    mutate(resposta = 100 * (lead(log_preco, horizonte) - lag(log_preco))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, controles)))

  termos_controle <- paste(controles, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~", variavel_juros, "+", termos_controle, "|", instrumento, "+", termos_controle
    )),
    data = dados_horizonte
  )
  modelo_primeiro_estagio <- lm(
    as.formula(paste(variavel_juros, "~", instrumento, "+", termos_controle)),
    data = dados_horizonte
  )

  erro_padrao <- sqrt(diag(NeweyWest(modelo_iv, lag = horizonte + 1, prewhite = FALSE)))[variavel_juros]
  erro_padrao_primeiro <- sqrt(diag(NeweyWest(
    modelo_primeiro_estagio, lag = horizonte + 1, prewhite = FALSE
  )))[instrumento]
  efeito <- coef(modelo_iv)[variavel_juros]

  tibble(
    horizonte = horizonte,
    efeito = efeito,
    erro_padrao = erro_padrao,
    limite_inferior_68 = efeito - erro_padrao,
    limite_superior_68 = efeito + erro_padrao,
    limite_inferior_90 = efeito - 1.645 * erro_padrao,
    limite_superior_90 = efeito + 1.645 * erro_padrao,
    f_efetivo = (coef(modelo_primeiro_estagio)[instrumento] / erro_padrao_primeiro)^2
  )
}

especificacoes <- tribble(
  ~regressao, ~especificacao,                       ~variavel_juros,   ~instrumento,                                ~numero_defasagens,
  "A",        "1. Principal",                       "variacao_selic",  "choque_nivel_monetario",                    12,
  "A",        "2. Sem notícias externas",           "variacao_selic",  "choque_nivel_externo_monetario",            12,
  "A",        "3. Sem informação prévia (Focus)",   "variacao_selic",  "choque_nivel_focus_monetario",              12,
  "A",        "4. 6 defasagens",                    "variacao_selic",  "choque_nivel_monetario",                    6,
  "A",        "5. 18 defasagens",                   "variacao_selic",  "choque_nivel_monetario",                    18,
  "B",        "1. Principal",                       "variacao_di_12m", "choque_trajetoria_monetario",               12,
  "B",        "2. Sem notícias externas",           "variacao_di_12m", "choque_trajetoria_externo_monetario",       12,
  "B",        "3. Sem informação prévia (Focus)",   "variacao_di_12m", "choque_trajetoria_focus_monetario",         12,
  "B",        "4. 6 defasagens",                    "variacao_di_12m", "choque_trajetoria_monetario",               6,
  "B",        "5. 18 defasagens",                   "variacao_di_12m", "choque_trajetoria_monetario",               18
) |>
  mutate(regressao = dplyr::recode(
    regressao,
    "A" = "A: Selic, choque de nível",
    "B" = "B: DI 12 meses, choque de trajetória"
  ))

respostas_pendentes <- expand_grid(especificacoes, horizonte = horizontes) |>
  mutate(resultado = pmap(
    list(variavel_juros, instrumento, numero_defasagens, horizonte),
    estimar_projecao_local_iv
  )) |>
  dplyr::select(regressao, especificacao, resultado) |>
  unnest(resultado)

respostas_pendentes |>
  filter(horizonte %in% c(6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(regressao, especificacao, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  arrange(regressao, especificacao, horizonte) |>
  print(n = Inf)

write_csv(
  respostas_pendentes,
  here("outputs", "tabelas", "robustez_pendente.csv")
)


# 7. Gráfico ----

grafico_pendente <- ggplot(respostas_pendentes, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.7) +
  facet_grid(regressao ~ especificacao, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Robustez pendente: resposta do nível de preços a uma alta de 1 p.p. nos juros",
    subtitle = "Choque monetário puro, 2004 em diante. Faixas de 68% e 90%",
    x = "meses depois do choque", y = "% (variação acumulada do IPCA)",
    caption = "Fonte: B3, BCB (SGS e Focus), IBGE e Yahoo Finance (Ibovespa e juros americanos)"
  ) +
  theme_minimal()

print(grafico_pendente)

ggsave(
  here("outputs", "graficos", "robustez_pendente.png"),
  grafico_pendente, width = 15, height = 6.5, dpi = 300
)

sessionInfo()
