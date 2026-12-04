# =============================================================================
# Objetivo: separar o choque monetário do efeito informação em cada surpresa
#           do Copom, pelo sinal do Ibovespa na mesma janela. Juros sobem e
#           bolsa cai: choque monetário. Juros e bolsa sobem juntos: o mercado
#           leu a decisão como informação do Copom sobre a economia
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, yfR, rb3, bizdays, here
# Fontes de dados:
#   - dados/tratados/fatores_surpresa_copom.csv (script 10)
#   - Ibovespa diário (^BVSP), Yahoo Finance, via yfR
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 (só para o calendário de dias úteis da B3)
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(yfR)
library(rb3)
library(bizdays)
library(here)

data_coleta <- Sys.Date()


# 2. Fatores e janelas ----

fatores_principais <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom.csv"),
  show_col_types = FALSE
) |>
  filter(amostra == "principal_2004") |>
  mutate(data_depois = add.bizdays(data_evento, 1, "Brazil/B3"))


# 3. Ibovespa ----

ibovespa_bruto <- yf_get(
  tickers = "^BVSP",
  first_date = min(fatores_principais$data_evento) - 10,
  last_date = data_coleta
)

write_csv(
  mutate(ibovespa_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("ibovespa_yahoo_coleta_", data_coleta, ".csv"))
)

ibovespa_fechamento <- ibovespa_bruto |>
  dplyr::select(data = ref_date, fechamento_ibov = price_close)


# 4. Classificação das surpresas ----

# Retorno do Ibovespa na mesma janela da surpresa (%, log)
fatores_com_ibovespa <- fatores_principais |>
  left_join(
    rename(ibovespa_fechamento, fechamento_antes = fechamento_ibov),
    by = c("data_evento" = "data"), relationship = "many-to-one"
  ) |>
  left_join(
    rename(ibovespa_fechamento, fechamento_depois = fechamento_ibov),
    by = c("data_depois" = "data"), relationship = "many-to-one"
  ) |>
  mutate(retorno_ibov = 100 * log(fechamento_depois / fechamento_antes))

cat(
  "Eventos sem retorno do Ibovespa:",
  sum(is.na(fatores_com_ibovespa$retorno_ibov)), "\n"
)

# Cada fator é atribuído inteiro a um dos componentes: monetário quando juros
# e bolsa andam em sentidos opostos, informação quando andam no mesmo sentido.
# Eventos sem retorno do Ibovespa ficam fora dos dois componentes (zero)
separar_componentes <- function(fator, retorno_ibov) {
  sentido_oposto <- !is.na(retorno_ibov) & fator * retorno_ibov < 0
  mesmo_sentido <- !is.na(retorno_ibov) & fator * retorno_ibov >= 0

  tibble(
    monetario = if_else(sentido_oposto, fator, 0),
    informacao = if_else(mesmo_sentido, fator, 0)
  )
}

componentes_nivel <- separar_componentes(
  fatores_com_ibovespa$fator_nivel_pb, fatores_com_ibovespa$retorno_ibov
)
componentes_trajetoria <- separar_componentes(
  fatores_com_ibovespa$fator_trajetoria_pb, fatores_com_ibovespa$retorno_ibov
)

fatores_decompostos <- fatores_com_ibovespa |>
  transmute(
    data_evento, numero_reuniao, retorno_ibov,
    fator_nivel_pb, fator_trajetoria_pb,
    nivel_monetario_pb = componentes_nivel$monetario,
    nivel_informacao_pb = componentes_nivel$informacao,
    trajetoria_monetario_pb = componentes_trajetoria$monetario,
    trajetoria_informacao_pb = componentes_trajetoria$informacao
  )


# 5. Conferências ----

# Proporção de eventos e da variância de cada fator atribuída a cada
# componente
fatores_decompostos |>
  summarise(
    eventos_nivel_monetario = mean(nivel_monetario_pb != 0),
    eventos_nivel_informacao = mean(nivel_informacao_pb != 0),
    variancia_nivel_monetario = sum(nivel_monetario_pb^2) / sum(fator_nivel_pb^2),
    eventos_trajetoria_monetario = mean(trajetoria_monetario_pb != 0),
    eventos_trajetoria_informacao = mean(trajetoria_informacao_pb != 0),
    variancia_trajetoria_monetario = sum(trajetoria_monetario_pb^2) / sum(fator_trajetoria_pb^2)
  ) |>
  pivot_longer(everything(), names_to = "medida", values_to = "proporcao") |>
  mutate(proporcao = round(proporcao, 2)) |>
  print()

# Reunião de 31/08/2011 e as maiores surpresas de trajetória, com sua
# classificação
fatores_decompostos |>
  filter(data_evento == as.Date("2011-08-31") | abs(fator_trajetoria_pb) >= 30) |>
  dplyr::select(
    data_evento, retorno_ibov, fator_nivel_pb, nivel_monetario_pb,
    fator_trajetoria_pb, trajetoria_monetario_pb
  ) |>
  mutate(across(where(is.numeric), \(valor) round(valor, 1))) |>
  print()


# 6. Base tratada ----

write_csv(
  fatores_decompostos,
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv")
)

sessionInfo()
