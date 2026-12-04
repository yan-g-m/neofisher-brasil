# =============================================================================
# Objetivo: verificar até que ano o pacote rb3 consegue baixar preços de ajuste
#           diários dos contratos futuros de DI (DI1) da B3. O resultado define
#           o início da amostra da base de surpresas do Copom
# Autor:    Yan Galante Maestre
# Data:     2026-11-30
# Dependências: tidyverse, rb3, bizdays, here
# Fontes de dados: B3, preços de ajuste de contratos futuros (via rb3)
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 definida antes de carregar o pacote, como ele exige;
# os arquivos baixados da B3 ficam guardados junto dos dados brutos
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
dir.create(pasta_cache_rb3, recursive = TRUE, showWarnings = FALSE)
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(rb3)
library(bizdays)
library(here)

data_checagem <- Sys.Date()


# 2. Datas de teste ----

# Um dia útil por ano (o primeiro dia útil de julho), de 1999 até o ano atual.
# Basta para saber em quais anos a B3 ainda entrega os dados
datas_teste <- seq(as.Date("1999-07-01"), data_checagem, by = "1 year") |>
  following("Brazil/B3")


# 3. Tentativa de download ----

# Cada data é baixada separadamente: se uma falhar, as outras continuam
baixar_ajustes_com_seguranca <- function(data_referencia) {
  resultado <- tryCatch(
    {
      fetch_marketdata("b3-futures-settlement-prices", refdate = data_referencia)
      "ok"
    },
    error = function(erro) conditionMessage(erro)
  )

  tibble(data_referencia = data_referencia, status_download = resultado)
}

status_downloads <- map(datas_teste, baixar_ajustes_com_seguranca) |>
  list_rbind()

print(status_downloads, n = Inf)


# 4. O que chegou de DI1 ----

contratos_di1_por_data <- futures_get() |>
  filter(commodity == "DI1") |>
  collect() |>
  count(refdate, name = "contratos_di1")

cobertura_di1 <- status_downloads |>
  left_join(
    contratos_di1_por_data,
    by = c("data_referencia" = "refdate"),
    relationship = "one-to-one"
  ) |>
  mutate(
    contratos_di1 = replace_na(contratos_di1, 0),
    tem_dados_di1 = contratos_di1 > 0
  )

print(cobertura_di1, n = Inf)

primeira_data_com_dados <- cobertura_di1 |>
  filter(tem_dados_di1) |>
  summarise(primeira_data = min(data_referencia)) |>
  pull(primeira_data)

cat(
  "\nPrimeira data testada com contratos DI1:",
  format(primeira_data_com_dados), "\n"
)

write_csv(
  mutate(cobertura_di1, data_checagem = data_checagem),
  here("outputs", "tabelas", "cobertura_di1_rb3.csv")
)


# 5. Sessão ----

sessionInfo()
