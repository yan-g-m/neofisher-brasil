# =============================================================================
# Objetivo: refazer a resposta das expectativas de longo prazo (script 14)
#           usando o desvio da expectativa para t+3 em relação à meta de
#           inflação já conhecida para aquele ano. Remove o efeito mecânico das
#           reduções da meta (4,5% para 3% entre 2019 e 2024)
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, AER, sandwich, here
# Fontes de dados:
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
#   - dados/brutos/focus_ipca_anual_coleta_*.csv (script 14)
#   - Metas para a inflação e datas das decisões do CMN: tabela histórica do
#     BCB (até 2021), notícias da decisão de 24/06/2021 e Voto 55/2022-CMN
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(AER)
library(sandwich)
library(here)

inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48
numero_defasagens <- 12

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)
nomes_controles_base <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)

arquivo_focus <- list.files(
  here("dados", "brutos"),
  pattern = "^focus_ipca_anual_coleta_.*\\.csv$",
  full.names = TRUE
) |>
  max()

expectativas_ipca_bruto <- read_csv(arquivo_focus, show_col_types = FALSE)


# 2. Metas para a inflação ----

# Meta de cada ano e data da decisão do CMN. As datas de 2022 e 2023 não foram
# conferidas uma a uma e usam o prazo legal (30 de junho do ano da decisão).
# Anos de 2026 em diante herdam a última meta anunciada (3%), pela regra abaixo
# A meta de 2004 foi decidida em 2002 (3,75%) e revista em 2003 (5,5%): as duas
# decisões ficam na tabela, e vale a mais recente em cada data
metas_inflacao <- tribble(
  ~ano_meta, ~data_decisao,          ~meta,
  2003,      as.Date("2002-06-27"),  4.00,
  2004,      as.Date("2002-06-27"),  3.75,
  2004,      as.Date("2003-06-25"),  5.50,
  2005,      as.Date("2003-06-25"),  4.50,
  2006,      as.Date("2004-06-30"),  4.50,
  2007,      as.Date("2005-06-23"),  4.50,
  2008,      as.Date("2006-06-29"),  4.50,
  2009,      as.Date("2007-06-26"),  4.50,
  2010,      as.Date("2008-07-01"),  4.50,
  2011,      as.Date("2009-06-30"),  4.50,
  2012,      as.Date("2010-06-22"),  4.50,
  2013,      as.Date("2011-06-30"),  4.50,
  2014,      as.Date("2012-06-28"),  4.50,
  2015,      as.Date("2013-06-28"),  4.50,
  2016,      as.Date("2014-06-25"),  4.50,
  2017,      as.Date("2015-06-25"),  4.50,
  2018,      as.Date("2016-06-30"),  4.50,
  2019,      as.Date("2017-06-28"),  4.25,
  2020,      as.Date("2017-06-28"),  4.00,
  2021,      as.Date("2018-06-26"),  3.75,
  2022,      as.Date("2019-06-30"),  3.50,
  2023,      as.Date("2020-06-30"),  3.25,
  2024,      as.Date("2021-06-24"),  3.00,
  2025,      as.Date("2022-06-23"),  3.00
)

# Meta conhecida numa data para um ano de referência: a decisão mais recente
# para aquele ano, se já houver; se não, a meta do ano mais distante já
# decidido. Sem nenhuma decisão até a data, devolve NA
buscar_meta_conhecida <- function(data_consulta, ano_referencia) {
  metas_decididas <- metas_inflacao |>
    filter(data_decisao <= data_consulta) |>
    slice_max(data_decisao, by = ano_meta)

  if (nrow(metas_decididas) == 0) return(NA_real_)

  if (ano_referencia %in% metas_decididas$ano_meta) {
    metas_decididas$meta[metas_decididas$ano_meta == ano_referencia]
  } else {
    metas_decididas$meta[which.max(metas_decididas$ano_meta)]
  }
}


# 3. Desvio da expectativa em relação à meta ----

expectativas_t3 <- expectativas_ipca_bruto |>
  filter(base == 0, as.integer(reference_date) == year(date) + 3) |>
  mutate(ano_referencia = as.integer(reference_date))

metas_por_data <- expectativas_t3 |>
  distinct(date, ano_referencia) |>
  mutate(meta_conhecida = map2_dbl(date, ano_referencia, buscar_meta_conhecida))

desvio_mensal <- expectativas_t3 |>
  left_join(metas_por_data, by = c("date", "ano_referencia"), relationship = "many-to-one") |>
  mutate(mes = floor_date(date, "month")) |>
  summarise(
    expectativa_ipca_t3 = mean(median),
    meta_conhecida_t3 = mean(meta_conhecida),
    desvio_expectativa_meta = mean(median - meta_conhecida),
    .by = mes
  )

# Conferência: expectativa, meta conhecida e desvio, uma linha por ano
desvio_mensal |>
  filter(month(mes) == 12) |>
  mutate(across(where(is.numeric), \(valor) round(valor, 2))) |>
  print(n = Inf)

base_desvio <- base_mensal |>
  left_join(desvio_mensal, by = "mes", relationship = "one-to-one") |>
  arrange(mes) |>
  mutate(variacao_desvio = desvio_expectativa_meta - lag(desvio_expectativa_meta))

defasagens_desvio <- map(1:numero_defasagens, \(defasagem) {
  tibble(!!paste0("variacao_desvio_l", defasagem) := lag(base_desvio$variacao_desvio, defasagem))
}) |>
  list_cbind()

base_desvio <- bind_cols(base_desvio, defasagens_desvio)
controles_desvio <- c(nomes_controles_base, names(defasagens_desvio))


# 4. Projeções locais ----

estimar_projecao_local_iv <- function(variavel_juros, instrumento, horizonte) {
  dados_horizonte <- base_desvio |>
    mutate(resposta = lead(desvio_expectativa_meta, horizonte) - lag(desvio_expectativa_meta)) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, controles_desvio)))

  termos_controle <- paste(controles_desvio, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~", variavel_juros, "+", termos_controle,
      "|", instrumento, "+", termos_controle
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

regressoes <- tribble(
  ~regressao,                               ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "variacao_di_12m",  "choque_trajetoria_monetario"
)

respostas_desvio <- expand_grid(regressoes, horizonte = horizontes) |>
  mutate(resultado = pmap(list(variavel_juros, instrumento, horizonte), estimar_projecao_local_iv)) |>
  dplyr::select(regressao, resultado) |>
  unnest(resultado)

respostas_desvio |>
  filter(horizonte %in% c(0, 6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(regressao, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  respostas_desvio,
  here("outputs", "tabelas", "projecoes_locais_iv_desvio_expectativa_meta.csv")
)

grafico_desvio <- ggplot(respostas_desvio, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~regressao, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 6)) +
  labs(
    title = "Resposta do desvio da expectativa t+3 em relação à meta a uma alta de 1 p.p. nos juros",
    subtitle = "Focus, mediana, menos a meta já conhecida. Choque monetário puro, 2004 em diante",
    x = "meses depois do choque", y = "p.p.",
    caption = "Fonte: BCB (Focus e metas do CMN), B3 e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_desvio)

ggsave(
  here("outputs", "graficos", "projecoes_locais_iv_desvio_expectativa_meta.png"),
  grafico_desvio, width = 8, height = 6.5, dpi = 300
)

sessionInfo()
