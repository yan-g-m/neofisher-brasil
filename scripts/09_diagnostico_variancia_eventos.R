# =============================================================================
# Objetivo: verificar, ano a ano, se as variações diárias da curva PRE nos dias
#           de Copom se destacam das variações nos demais dias. Onde não se
#           destacam, a janela de um dia não isola a decisão e a surpresa é
#           dominada por outras notícias. O resultado define o início da
#           amostra principal da base de surpresas
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, rb3, bizdays, here
# Fontes de dados:
#   - dados/tratados/eventos_politica_monetaria.csv (script 07)
#   - B3, taxas referenciais (curva PRE), via rb3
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

data_coleta <- Sys.Date()

prazos_alvo <- c(taxa_1m = 21, taxa_3m = 63, taxa_12m = 252)


# 2. Janelas de Copom e janelas de controle ----

eventos_principais <- read_csv(
  here("dados", "tratados", "eventos_politica_monetaria.csv"),
  show_col_types = FALSE
) |>
  filter(evento_principal)

# Janela de Copom: do fechamento do dia da decisão ao do dia útil seguinte
janelas_copom <- eventos_principais |>
  transmute(
    data_evento,
    tipo_janela = "Copom",
    data_antes = data_evento,
    data_depois = add.bizdays(data_evento, 1, "Brazil/B3")
  )

# Janelas de controle: as cinco janelas de um dia útil que terminam no dia da
# decisão (de t-5 para t-4 até de t-1 para t). Nenhuma contém o anúncio, que
# sai depois do fechamento de t
janelas_controle <- eventos_principais |>
  dplyr::select(data_evento) |>
  crossing(defasagem = 1:5) |>
  transmute(
    data_evento,
    tipo_janela = "controle",
    data_antes = add.bizdays(data_evento, -defasagem, "Brazil/B3"),
    data_depois = add.bizdays(data_evento, -defasagem + 1, "Brazil/B3")
  )

# Exclui janelas de controle que comecem no dia de outra decisão, porque elas
# conteriam aquele anúncio
janelas_controle <- janelas_controle |>
  filter(!(data_antes %in% janelas_copom$data_antes))

todas_janelas <- bind_rows(janelas_copom, janelas_controle)


# 3. Curvas PRE ----

datas_curvas <- sort(unique(c(todas_janelas$data_antes, todas_janelas$data_depois)))

# Download das curvas que faltam no cache (cerca de 1.200 datas novas; pode
# levar 25 a 30 minutos)
fetch_marketdata("b3-reference-rates", refdate = datas_curvas, curve_name = "PRE")

interpolar_flat_forward <- function(dias_uteis_vertices, taxas_vertices, dias_uteis_alvo) {
  log_fator_vertices <- dias_uteis_vertices / 252 * log(1 + taxas_vertices)

  log_fator_alvo <- approx(
    x = dias_uteis_vertices,
    y = log_fator_vertices,
    xout = dias_uteis_alvo,
    rule = 1
  )$y

  exp(log_fator_alvo * 252 / dias_uteis_alvo) - 1
}

taxas_prazo_fixo <- yc_brl_get() |>
  filter(refdate %in% datas_curvas) |>
  collect() |>
  mutate(dias_uteis = bizdays(refdate, forward_date, "Brazil/B3")) |>
  filter(dias_uteis > 0) |>
  arrange(refdate, dias_uteis) |>
  reframe(
    prazo = names(prazos_alvo),
    taxa = interpolar_flat_forward(dias_uteis, r_252, prazos_alvo),
    .by = refdate
  )


# 4. Variações diárias ----

variacoes_janelas <- todas_janelas |>
  crossing(prazo = names(prazos_alvo)) |>
  left_join(
    rename(taxas_prazo_fixo, taxa_antes = taxa),
    by = c("data_antes" = "refdate", "prazo"),
    relationship = "many-to-one"
  ) |>
  left_join(
    rename(taxas_prazo_fixo, taxa_depois = taxa),
    by = c("data_depois" = "refdate", "prazo"),
    relationship = "many-to-one"
  ) |>
  mutate(
    variacao_pb = (taxa_depois - taxa_antes) * 10000,
    ano = year(data_evento)
  ) |>
  filter(!is.na(variacao_pb))


# 5. Razão de variâncias por ano ----

# Razão = variância nos dias de Copom / variância nos dias de controle. Perto
# de 1: os dias de Copom não se destacam. O teste F supõe normalidade, que
# variações de juros não seguem; o p-valor serve só como referência
calcular_razao_variancias <- function(variacoes) {
  variacoes_copom <- variacoes$variacao_pb[variacoes$tipo_janela == "Copom"]
  variacoes_controle <- variacoes$variacao_pb[variacoes$tipo_janela == "controle"]

  tibble(
    n_copom = length(variacoes_copom),
    n_controle = length(variacoes_controle),
    desvio_copom_pb = sd(variacoes_copom),
    desvio_controle_pb = sd(variacoes_controle),
    razao_variancias = var(variacoes_copom) / var(variacoes_controle),
    p_valor_f = var.test(
      variacoes_copom, variacoes_controle, alternative = "greater"
    )$p.value
  )
}

razao_por_ano <- variacoes_janelas |>
  group_by(prazo, ano) |>
  group_modify(\(variacoes, chave) calcular_razao_variancias(variacoes)) |>
  ungroup() |>
  mutate(
    prazo = factor(prazo, levels = names(prazos_alvo)),
    across(c(desvio_copom_pb, desvio_controle_pb, razao_variancias), \(valor) round(valor, 2)),
    p_valor_f = round(p_valor_f, 3)
  ) |>
  arrange(prazo, ano)

razao_por_ano |>
  filter(prazo == "taxa_3m") |>
  print(n = Inf)

write_csv(
  mutate(razao_por_ano, data_coleta = data_coleta),
  here("outputs", "tabelas", "razao_variancias_copom_por_ano.csv")
)


# 6. Gráfico ----

grafico_razao_variancias <- razao_por_ano |>
  ggplot(aes(ano, razao_variancias, colour = prazo)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.5) +
  scale_y_log10() +
  labs(
    title = "Variância das variações da curva PRE: dias de Copom / demais dias",
    subtitle = "Linha tracejada: razão 1 (dias de Copom não se destacam). Escala logarítmica",
    x = NULL, y = "razão de variâncias", colour = "Prazo",
    caption = paste("Fonte: B3 (curva PRE, via rb3) e BCB. Coleta:", data_coleta)
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_razao_variancias)

ggsave(
  here("outputs", "graficos", "razao_variancias_copom_por_ano.png"),
  grafico_razao_variancias, width = 8, height = 4.5, dpi = 300
)

sessionInfo()
