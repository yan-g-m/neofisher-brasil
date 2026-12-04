# =============================================================================
# Objetivo: investigar a origem da alta de preços de curto prazo
#   1. Expectativas de inflação para os próximos 12 meses (Focus): se sobem
#      depois do choque, é um ponto a favor do mecanismo neofisheriano
#   2. Câmbio na janela da surpresa: uma alta de juros monetária valoriza o
#      real; juros subindo com o real desvalorizando indicam choque de risco
#      (fiscal ou externo). A Regressão B é reestimada separando as surpresas
#      pelos dois padrões
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, rbcb, yfR, rb3, bizdays, AER, sandwich, here
# Fontes de dados:
#   - BCB, Focus: expectativas do IPCA para os próximos 12 meses, via rbcb
#   - Dólar em reais (BRL=X), Yahoo Finance, via yfR
#   - dados/tratados/fatores_surpresa_copom_decompostos.csv (script 11)
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 (só para o calendário de dias úteis da B3)
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(rbcb)
library(yfR)
library(rb3)
library(bizdays)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48
numero_defasagens <- 12

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)
nomes_controles_base <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)

fatores_decompostos <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv"),
  show_col_types = FALSE
)


# 2. Expectativas de inflação para os próximos 12 meses ----

expectativas_12m_bruto <- get_twelve_months_inflation_expectations("IPCA", start_date = "2002-01-01")

write_csv(
  mutate(expectativas_12m_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("focus_ipca_12_meses_coleta_", data_coleta, ".csv"))
)

# Os nomes das colunas podem vir em português (API) ou em inglês (rbcb)
print(names(expectativas_12m_bruto))

escolher_coluna <- function(dados, candidatos) {
  disponiveis <- intersect(candidatos, names(dados))
  if (length(disponiveis) == 0) stop("Coluna não encontrada: ", paste(candidatos, collapse = " / "))
  disponiveis[1]
}

# Série suavizada, base com todos os respondentes, média mensal da mediana
coluna_suavizada <- escolher_coluna(expectativas_12m_bruto, c("Suavizada", "smoothed"))

expectativa_12m_mensal <- expectativas_12m_bruto |>
  transmute(
    data_pesquisa = as.Date(.data[[escolher_coluna(expectativas_12m_bruto, c("Data", "date"))]]),
    suavizada = .data[[coluna_suavizada]],
    mediana = .data[[escolher_coluna(expectativas_12m_bruto, c("Mediana", "median"))]],
    base_calculo = .data[[escolher_coluna(expectativas_12m_bruto, c("baseCalculo", "base"))]]
  ) |>
  filter(suavizada %in% c("S", "Sim", "TRUE", TRUE), base_calculo == 0) |>
  mutate(mes = floor_date(data_pesquisa, "month")) |>
  summarise(expectativa_12m = mean(mediana), .by = mes)

cat("Meses com expectativa para 12 meses:", nrow(expectativa_12m_mensal), "\n")

base_expectativa_12m <- base_mensal |>
  left_join(expectativa_12m_mensal, by = "mes", relationship = "one-to-one") |>
  arrange(mes) |>
  mutate(variacao_expectativa_12m = expectativa_12m - lag(expectativa_12m))

defasagens_expectativa <- map(1:numero_defasagens, \(defasagem) {
  tibble(!!paste0("variacao_expectativa_12m_l", defasagem) := lag(base_expectativa_12m$variacao_expectativa_12m, defasagem))
}) |>
  list_cbind()

base_expectativa_12m <- bind_cols(base_expectativa_12m, defasagens_expectativa)


# 3. Câmbio na janela das surpresas ----

dolar_bruto <- yf_get(
  tickers = "BRL=X",
  first_date = min(fatores_decompostos$data_evento) - 10,
  last_date = data_coleta
)

write_csv(
  mutate(dolar_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("dolar_reais_yahoo_coleta_", data_coleta, ".csv"))
)

dolar_fechamento <- dolar_bruto |>
  dplyr::select(data = ref_date, dolar = price_close) |>
  filter(!is.na(dolar))

buscar_ultimo_dolar <- function(data_alvo) {
  disponiveis <- filter(dolar_fechamento, data <= data_alvo) |>
    slice_max(data, n = 1, with_ties = FALSE)
  if (nrow(disponiveis) == 0) NA_real_ else disponiveis$dolar
}

# Janela de dois dias (fechamento da véspera ao do dia útil seguinte à
# decisão): o horário do fechamento do câmbio no Yahoo não coincide com o da
# B3, e a janela maior garante que o anúncio fique dentro dela
fatores_com_cambio <- fatores_decompostos |>
  mutate(
    data_vespera = add.bizdays(data_evento, -1, "Brazil/B3"),
    data_depois = add.bizdays(data_evento, 1, "Brazil/B3"),
    variacao_dolar = 100 * log(
      map_dbl(data_depois, buscar_ultimo_dolar) / map_dbl(data_vespera, buscar_ultimo_dolar)
    ),
    # Surpresa monetária de trajetória dividida pelo sinal do câmbio:
    # juros e dólar em sentidos opostos = padrão monetário (o real se valoriza
    # quando os juros sobem); no mesmo sentido = padrão de choque de risco
    trajetoria_cambio_monetario = if_else(
      !is.na(variacao_dolar) & trajetoria_monetario_pb * variacao_dolar < 0,
      trajetoria_monetario_pb, 0
    ),
    trajetoria_cambio_risco = if_else(
      !is.na(variacao_dolar) & trajetoria_monetario_pb * variacao_dolar >= 0,
      trajetoria_monetario_pb, 0
    )
  )

fatores_com_cambio |>
  filter(trajetoria_monetario_pb != 0) |>
  summarise(
    eventos = n(),
    sem_cambio = sum(is.na(variacao_dolar)),
    padrao_monetario = mean(trajetoria_cambio_monetario != 0),
    padrao_risco = mean(trajetoria_cambio_risco != 0),
    variancia_padrao_risco = sum(trajetoria_cambio_risco^2) / sum(trajetoria_monetario_pb^2)
  ) |>
  mutate(across(where(is.double), \(valor) round(valor, 2))) |>
  print()

write_csv(fatores_com_cambio, here("dados", "tratados", "fatores_surpresa_com_cambio.csv"))

choques_cambio_mensais <- fatores_com_cambio |>
  mutate(mes = floor_date(data_evento, "month")) |>
  summarise(
    choque_trajetoria_cambio_monetario = sum(trajetoria_cambio_monetario) / 100,
    choque_trajetoria_cambio_risco = sum(trajetoria_cambio_risco) / 100,
    .by = mes
  )

base_expectativa_12m <- base_expectativa_12m |>
  left_join(choques_cambio_mensais, by = "mes", relationship = "one-to-one") |>
  mutate(across(starts_with("choque_trajetoria_cambio"), \(choque) replace_na(choque, 0)))


# 4. Projeções locais ----

# Resposta: escala x (variável em t+h menos variável em t-1)
estimar_projecao_local_iv <- function(variavel_resposta, escala, variavel_juros,
                                      instrumento, controles, horizonte) {
  dados_horizonte <- base_expectativa_12m |>
    mutate(resposta = escala * (lead(.data[[variavel_resposta]], horizonte) - lag(.data[[variavel_resposta]]))) |>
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

controles_expectativa <- c(nomes_controles_base, names(defasagens_expectativa))

especificacoes <- tribble(
  ~teste,                                   ~painel,                                         ~variavel_resposta,  ~escala, ~variavel_juros,    ~instrumento,                          ~controles,
  "1. Expectativa 12 meses (p.p.)",         "A: Selic, choque de nível",                     "expectativa_12m",   1,       "variacao_selic",   "choque_nivel_monetario",              list(controles_expectativa),
  "1. Expectativa 12 meses (p.p.)",         "B: DI 12m, trajetória",                         "expectativa_12m",   1,       "variacao_di_12m",  "choque_trajetoria_monetario",         list(controles_expectativa),
  "2. Nível de preços (%)",                 "B: trajetória, padrão monetário no câmbio",     "log_preco",         100,     "variacao_di_12m",  "choque_trajetoria_cambio_monetario",  list(nomes_controles_base),
  "2. Nível de preços (%)",                 "B: trajetória, padrão de risco no câmbio",      "log_preco",         100,     "variacao_di_12m",  "choque_trajetoria_cambio_risco",      list(nomes_controles_base)
)

respostas_curto_prazo <- expand_grid(especificacoes, horizonte = horizontes) |>
  mutate(resultado = pmap(
    list(variavel_resposta, escala, variavel_juros, instrumento, controles, horizonte),
    \(variavel_resposta, escala, variavel_juros, instrumento, controles, horizonte) {
      # A coluna de controles pode chegar como vetor ou como lista com um vetor
      vetor_controles <- if (is.character(controles)) controles else controles[[1]]
      estimar_projecao_local_iv(
        variavel_resposta, escala, variavel_juros, instrumento, vetor_controles, horizonte
      )
    }
  )) |>
  dplyr::select(teste, painel, resultado) |>
  unnest(resultado)

respostas_curto_prazo |>
  filter(horizonte %in% c(0, 3, 6, 12, 24, 36)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(teste, painel, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  respostas_curto_prazo,
  here("outputs", "tabelas", "expectativas_curto_prazo_e_cambio.csv")
)


# 5. Gráfico ----

grafico_curto_prazo <- ggplot(respostas_curto_prazo, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ paste(teste, painel, sep = "\n"), ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Origem da alta de preços de curto prazo",
    subtitle = "Choque monetário puro, 2004 em diante. Faixas de 68% e 90%",
    x = "meses depois do choque", y = NULL,
    caption = "Fonte: BCB (Focus e SGS), B3, IBGE e Yahoo Finance (Ibovespa e dólar)"
  ) +
  theme_minimal()

print(grafico_curto_prazo)

ggsave(
  here("outputs", "graficos", "expectativas_curto_prazo_e_cambio.png"),
  grafico_curto_prazo, width = 10, height = 7, dpi = 300
)

sessionInfo()
