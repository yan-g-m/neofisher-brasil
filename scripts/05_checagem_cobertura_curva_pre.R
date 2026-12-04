# =============================================================================
# Objetivo: verificar até que ano o pacote rb3 consegue baixar a curva
#           referencial PRE (DI x pré) da B3. O template de preços de ajuste dos
#           futuros só entrega as sessões mais recentes (script 04), então esta
#           é a alternativa para montar o histórico de surpresas do Copom
# Autor:    Yan Galante Maestre
# Data:     2026-11-30
# Dependências: tidyverse, rb3, bizdays, here
# Fontes de dados: B3, taxas referenciais (curva PRE), via rb3
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 definida antes de carregar o pacote, como ele exige
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
dir.create(pasta_cache_rb3, recursive = TRUE, showWarnings = FALSE)
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(rb3)
library(bizdays)
library(here)

data_checagem <- Sys.Date()


# 2. Datas de teste ----

# Um dia útil por ano (o primeiro dia útil de julho), de 1999 até o ano atual
datas_teste <- seq(as.Date("1999-07-01"), data_checagem, by = "1 year") |>
  following("Brazil/B3")


# 3. Tentativa de download ----

# Cada data é baixada separadamente; os avisos também são guardados, porque o
# rb3 pode falhar sem gerar erro
baixar_curva_pre_com_seguranca <- function(data_referencia) {
  avisos_capturados <- character()

  resultado <- withCallingHandlers(
    tryCatch(
      {
        fetch_marketdata(
          "b3-reference-rates",
          refdate = data_referencia,
          curve_name = "PRE"
        )
        "ok"
      },
      error = function(erro) conditionMessage(erro)
    ),
    warning = function(aviso) {
      avisos_capturados <<- c(avisos_capturados, conditionMessage(aviso))
      invokeRestart("muffleWarning")
    }
  )

  tibble(
    data_referencia = data_referencia,
    status_download = resultado,
    avisos = paste(avisos_capturados, collapse = " | ")
  )
}

status_downloads_pre <- map(datas_teste, baixar_curva_pre_com_seguranca) |>
  list_rbind()


# 4. O que chegou da curva PRE ----

vertices_pre_por_data <- yc_brl_get() |>
  collect() |>
  count(refdate, name = "vertices_curva_pre")

cobertura_curva_pre <- status_downloads_pre |>
  left_join(
    vertices_pre_por_data,
    by = c("data_referencia" = "refdate"),
    relationship = "one-to-one"
  ) |>
  mutate(
    vertices_curva_pre = replace_na(vertices_curva_pre, 0),
    tem_dados_pre = vertices_curva_pre > 0
  )

print(dplyr::select(cobertura_curva_pre, -avisos), n = Inf)

# Mostra os avisos só das datas que não trouxeram dados
cobertura_curva_pre |>
  filter(!tem_dados_pre, avisos != "") |>
  dplyr::select(data_referencia, avisos) |>
  print(n = Inf)

write_csv(
  mutate(cobertura_curva_pre, data_checagem = data_checagem),
  here("outputs", "tabelas", "cobertura_curva_pre_rb3.csv")
)


# 5. Sessão ----

sessionInfo()
