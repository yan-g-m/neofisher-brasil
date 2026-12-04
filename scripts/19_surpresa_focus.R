# =============================================================================
# Objetivo: medida alternativa de surpresa (robustez pré-registrada): decisão
#           do Copom menos a mediana esperada no Focus para aquela reunião, na
#           véspera. Compara com a surpresa de nível da curva PRE e reestima a
#           Regressão A com ela como instrumento
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, rbcb, AER, sandwich, here
# Fontes de dados:
#   - BCB, Focus: expectativas da Selic por reunião do Copom, via rbcb
#   - dados/tratados/eventos_politica_monetaria.csv (script 07)
#   - dados/brutos/meta_selic_sgs432_coleta_*.csv (script 07)
#   - dados/tratados/fatores_surpresa_copom_decompostos.csv (script 11)
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
horizontes <- 0:48


# 2. Expectativas da Selic por reunião ----

expectativas_selic_bruto <- get_selic_market_expectations(start_date = "2000-01-01")

write_csv(
  mutate(expectativas_selic_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("focus_selic_reuniao_coleta_", data_coleta, ".csv"))
)

# Os nomes das colunas podem vir em português (API) ou em inglês (rbcb):
# escolhe o nome disponível para cada campo
print(names(expectativas_selic_bruto))

escolher_coluna <- function(candidatos) {
  disponiveis <- intersect(candidatos, names(expectativas_selic_bruto))
  if (length(disponiveis) == 0) stop("Coluna não encontrada: ", paste(candidatos, collapse = " / "))
  disponiveis[1]
}

expectativas_selic <- expectativas_selic_bruto |>
  transmute(
    data_pesquisa = as.Date(.data[[escolher_coluna(c("Data", "date"))]]),
    reuniao = .data[[escolher_coluna(c("Reuniao", "meeting"))]],
    mediana_esperada = .data[[escolher_coluna(c("Mediana", "median"))]],
    base_calculo = .data[[escolher_coluna(c("baseCalculo", "base"))]]
  ) |>
  filter(base_calculo == 0)

cat(
  "Cobertura do Focus por reunião:",
  format(min(expectativas_selic$data_pesquisa)), "a",
  format(max(expectativas_selic$data_pesquisa)), "\n"
)
print(head(distinct(expectativas_selic, reuniao), 5))


# 3. Surpresa pelo Focus ----

# Código da reunião no Focus: "R<ordem no ano>/<ano>"
reunioes_ordinarias <- read_csv(
  here("dados", "tratados", "eventos_politica_monetaria.csv"),
  show_col_types = FALSE
) |>
  filter(tipo_evento == "reunião ordinária") |>
  arrange(data_evento) |>
  group_by(ano = year(data_evento)) |>
  mutate(reuniao = paste0("R", row_number(), "/", ano)) |>
  ungroup()

# Meta decidida: a meta vigente uma semana depois da decisão. O dia seguinte
# não serve: quando é feriado (Corpus Christi, 7 de setembro), a série diária
# ainda registra a meta antiga naquela data
arquivo_meta_selic <- list.files(
  here("dados", "brutos"),
  pattern = "^meta_selic_sgs432_coleta_.*\\.csv$",
  full.names = TRUE
) |>
  max()

meta_selic_diaria <- read_csv(arquivo_meta_selic, show_col_types = FALSE) |>
  dplyr::select(data, meta_selic) |>
  arrange(data)

buscar_meta_decidida <- function(data_evento) {
  meta_selic_diaria$meta_selic[meta_selic_diaria$data >= data_evento + 7][1]
}

# Expectativa: mediana da última pesquisa antes do dia da decisão
buscar_mediana_vespera <- function(codigo_reuniao, data_evento) {
  expectativas_reuniao <- expectativas_selic |>
    filter(reuniao == codigo_reuniao, data_pesquisa < data_evento) |>
    slice_max(data_pesquisa, n = 1, with_ties = FALSE)

  if (nrow(expectativas_reuniao) == 0) NA_real_ else expectativas_reuniao$mediana_esperada
}

surpresas_focus <- reunioes_ordinarias |>
  mutate(
    meta_decidida = map_dbl(data_evento, buscar_meta_decidida),
    mediana_vespera = map2_dbl(reuniao, data_evento, buscar_mediana_vespera),
    surpresa_focus_pb = (meta_decidida - mediana_vespera) * 100
  ) |>
  filter(!is.na(surpresa_focus_pb))

cat(
  "Reuniões com surpresa pelo Focus:", nrow(surpresas_focus),
  "| de", format(min(surpresas_focus$data_evento)),
  "a", format(max(surpresas_focus$data_evento)), "\n"
)

# Confere o mapeamento das reuniões com casos conhecidos: em 31/08/2011 o
# mercado esperava manutenção e o Copom cortou 0,5 p.p.
surpresas_focus |>
  filter(abs(surpresa_focus_pb) >= 20 | data_evento == as.Date("2011-08-31")) |>
  dplyr::select(data_evento, reuniao, meta_decidida, mediana_vespera, surpresa_focus_pb) |>
  print(n = Inf)


# 4. Comparação com a surpresa de nível da curva PRE ----

fatores_decompostos <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv"),
  show_col_types = FALSE
)

comparacao_surpresas <- surpresas_focus |>
  inner_join(
    dplyr::select(fatores_decompostos, data_evento, fator_nivel_pb, retorno_ibov),
    by = "data_evento", relationship = "one-to-one"
  )

cat(
  "\nCorrelação surpresa Focus x fator de nível (curva PRE):",
  round(cor(comparacao_surpresas$surpresa_focus_pb, comparacao_surpresas$fator_nivel_pb), 2),
  "| reuniões:", nrow(comparacao_surpresas), "\n\n"
)

# Mesmo critério do script 11 para separar o efeito informação
comparacao_surpresas <- comparacao_surpresas |>
  mutate(
    surpresa_focus_monetaria_pb = if_else(
      !is.na(retorno_ibov) & surpresa_focus_pb * retorno_ibov < 0,
      surpresa_focus_pb, 0
    )
  )

write_csv(
  comparacao_surpresas,
  here("dados", "tratados", "surpresas_copom_focus.csv")
)


# 5. Regressão A com a surpresa do Focus ----

choques_focus_mensais <- comparacao_surpresas |>
  mutate(mes = floor_date(data_evento, "month")) |>
  summarise(
    choque_focus = sum(surpresa_focus_pb) / 100,
    choque_focus_monetario = sum(surpresa_focus_monetaria_pb) / 100,
    .by = mes
  )

inicio_amostra_focus <- floor_date(min(comparacao_surpresas$data_evento), "month")

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
) |>
  left_join(choques_focus_mensais, by = "mes", relationship = "one-to-one") |>
  mutate(across(c(choque_focus, choque_focus_monetario), \(choque) replace_na(choque, 0)))

nomes_controles <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)

estimar_projecao_local_iv <- function(instrumento, horizonte) {
  dados_horizonte <- base_mensal |>
    mutate(resposta = 100 * (lead(log_preco, horizonte) - lag(log_preco))) |>
    filter(mes >= inicio_amostra_focus) |>
    drop_na(resposta, all_of(c("variacao_selic", instrumento, nomes_controles)))

  termos_controle <- paste(nomes_controles, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~ variacao_selic +", termos_controle, "|", instrumento, "+", termos_controle
    )),
    data = dados_horizonte
  )
  modelo_primeiro_estagio <- lm(
    as.formula(paste("variacao_selic ~", instrumento, "+", termos_controle)),
    data = dados_horizonte
  )

  erro_padrao <- sqrt(diag(NeweyWest(modelo_iv, lag = horizonte + 1, prewhite = FALSE)))["variacao_selic"]
  erro_padrao_primeiro <- sqrt(diag(NeweyWest(
    modelo_primeiro_estagio, lag = horizonte + 1, prewhite = FALSE
  )))[instrumento]
  efeito <- coef(modelo_iv)["variacao_selic"]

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

respostas_focus <- expand_grid(
  instrumento = c("choque_focus", "choque_focus_monetario"),
  horizonte = horizontes
) |>
  mutate(resultado = map2(instrumento, horizonte, estimar_projecao_local_iv)) |>
  dplyr::select(instrumento, resultado) |>
  unnest(resultado) |>
  mutate(versao = if_else(instrumento == "choque_focus", "total", "monetário puro"))

respostas_focus |>
  filter(horizonte %in% c(0, 6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(versao, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  respostas_focus,
  here("outputs", "tabelas", "projecoes_locais_iv_surpresa_focus.csv")
)

grafico_focus <- ggplot(respostas_focus, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~versao, ncol = 2) +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Regressão A com a surpresa medida pelo Focus",
    subtitle = paste0(
      "Resposta do nível de preços a uma alta de 1 p.p. na Selic, ",
      format(inicio_amostra_focus, "%m/%Y"), " em diante. Faixas de 68% e 90%"
    ),
    x = "meses depois do choque", y = "% (variação acumulada do IPCA)",
    caption = "Fonte: BCB (Focus e SGS), IBGE e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_focus)

ggsave(
  here("outputs", "graficos", "projecoes_locais_iv_surpresa_focus.png"),
  grafico_focus, width = 9, height = 4.5, dpi = 300
)

sessionInfo()
