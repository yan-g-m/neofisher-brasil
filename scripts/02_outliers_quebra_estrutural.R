# =============================================================================
# Objetivo: detectar outliers (aditivos, mudanças de nível e transitórios) em
#           Selic e IPCA 12m e refazer o teste de raiz unitária permitindo uma
#           quebra estrutural endógena (Zivot-Andrews)
# Autor:    Yan Galante Maestre
# Data:     2026-11-29
# Dependências: tidyverse, urca, tsoutliers, here
# Fontes de dados: dados/tratados/selic_ipca_mensal.csv, gerado pelo script
#   01_selic_ipca_raiz_unitaria.R (BCB/SGS 4189 e 13522, coleta 2026-11-29)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(urca)
library(tsoutliers)
library(here)


# 2. Dados ----

selic_ipca_mensal <- read_csv(
  here("dados", "tratados", "selic_ipca_mensal.csv"),
  show_col_types = FALSE
)

inicio_amostra <- c(
  year(min(selic_ipca_mensal$data)),
  month(min(selic_ipca_mensal$data))
)

selic_ts <- ts(selic_ipca_mensal$selic_anualizada, start = inicio_amostra, frequency = 12)
ipca_12m_ts <- ts(selic_ipca_mensal$ipca_12_meses, start = inicio_amostra, frequency = 12)


# 3. Detecção de outliers ----

# Procura três tipos: AO (pico isolado de um mês), LS (mudança permanente de
# nível) e TC (choque que se dissipa aos poucos). O modelo ARIMA de base é
# escolhido automaticamente
detectar_outliers <- function(serie_ts, nome_serie) {
  modelo_outliers <- tso(serie_ts, types = c("AO", "LS", "TC"))

  if (nrow(modelo_outliers$outliers) == 0) {
    return(tibble(serie = nome_serie, data = as.Date(NA), tipo = NA_character_,
                  efeito_estimado = NA_real_, estatistica_t = NA_real_))
  }

  modelo_outliers$outliers |>
    as_tibble() |>
    transmute(
      serie = nome_serie,
      data = selic_ipca_mensal$data[ind],
      tipo = as.character(type),
      efeito_estimado = round(coefhat, 2),
      estatistica_t = round(tstat, 2)
    )
}

outliers_selic <- detectar_outliers(selic_ts, "Selic")
outliers_ipca_12m <- detectar_outliers(ipca_12m_ts, "IPCA 12m")

outliers_encontrados <- bind_rows(outliers_selic, outliers_ipca_12m)
print(outliers_encontrados, n = Inf)

write_csv(
  outliers_encontrados,
  here("outputs", "tabelas", "outliers_selic_ipca.csv")
)

# Série corrigida só dos outliers aditivos (AO). Mudanças de nível (LS) não são
# removidas: elas são justamente as quebras que o Zivot-Andrews deve avaliar, e
# retirá-las empurraria o teste artificialmente para a estacionariedade
selic_sem_ao <- tso(selic_ts, types = "AO")$yadj
ipca_12m_sem_ao <- tso(ipca_12m_ts, types = "AO")$yadj


# 4. Zivot-Andrews ----

# H0: raiz unitária sem quebra. H1: estacionária com uma quebra de intercepto
# em data desconhecida, escolhida pelo próprio teste. O ur.za não seleciona
# defasagens sozinho, então o teste roda com 3, 6 e 12 como robustez
testar_zivot_andrews <- function(serie, nome_serie, versao, defasagens) {
  teste_za <- ur.za(as.numeric(serie), model = "intercept", lag = defasagens)

  tibble(
    serie = nome_serie,
    versao = versao,
    defasagens = defasagens,
    estatistica = round(teste_za@teststat, 3),
    valor_critico_5 = teste_za@cval[2],
    rejeita_raiz_unitaria_5 = teste_za@teststat < teste_za@cval[2],
    data_quebra = selic_ipca_mensal$data[teste_za@bpoint]
  )
}

versoes_series <- tibble(
  serie = list(selic_ts, selic_sem_ao, ipca_12m_ts, ipca_12m_sem_ao),
  nome_serie = c("Selic", "Selic", "IPCA 12m", "IPCA 12m"),
  versao = rep(c("original", "sem outliers aditivos"), times = 2)
)

combinacoes_teste <- expand_grid(versoes_series, defasagens = c(3, 6, 12))

resultados_zivot_andrews <- pmap(
  combinacoes_teste,
  \(serie, nome_serie, versao, defasagens) {
    testar_zivot_andrews(serie, nome_serie, versao, defasagens)
  }
) |>
  list_rbind()

print(resultados_zivot_andrews, n = Inf)

write_csv(
  resultados_zivot_andrews,
  here("outputs", "tabelas", "zivot_andrews_selic_ipca.csv")
)


# 5. Gráfico ----

# Marca os outliers encontrados (pontos) e as quebras do Zivot-Andrews com 6
# defasagens na série original (linhas tracejadas)
selic_ipca_longo <- selic_ipca_mensal |>
  pivot_longer(
    c(selic_anualizada, ipca_12_meses),
    names_to = "serie", values_to = "taxa"
  ) |>
  mutate(serie = dplyr::recode(serie, selic_anualizada = "Selic", ipca_12_meses = "IPCA 12m"))

pontos_outliers <- outliers_encontrados |>
  filter(!is.na(data)) |>
  left_join(selic_ipca_longo, by = c("serie", "data"), relationship = "many-to-one")

quebras_zivot_andrews <- resultados_zivot_andrews |>
  filter(versao == "original", defasagens == 6)

grafico_outliers_quebras <- ggplot(selic_ipca_longo, aes(data, taxa)) +
  geom_line(colour = "grey40", linewidth = 0.6) +
  geom_point(data = pontos_outliers, aes(colour = tipo), size = 2.5) +
  geom_vline(
    data = quebras_zivot_andrews, aes(xintercept = data_quebra),
    linetype = "dashed", colour = "firebrick"
  ) +
  facet_wrap(~serie, ncol = 1, scales = "free_y") +
  labs(
    title = "Outliers detectados e quebra estimada pelo Zivot-Andrews",
    subtitle = "Linha tracejada: quebra na série original (6 defasagens)",
    x = NULL, y = "% ao ano", colour = "Tipo de outlier",
    caption = "Fonte: BCB/SGS (séries 4189 e 13522). Coleta: 2026-11-29"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_outliers_quebras)

ggsave(
  here("outputs", "graficos", "outliers_quebras_selic_ipca.png"),
  grafico_outliers_quebras, width = 8, height = 6, dpi = 300
)


# 6. Sessão ----

sessionInfo()
