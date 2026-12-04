# =============================================================================
# Objetivo: construir as surpresas de política monetária por prazo (etapa 1 da
#           base de surpresas). Para cada evento do Copom, mede a variação das
#           taxas da curva PRE da B3 entre o dia da decisão e o dia útil
#           seguinte, nos prazos de 1, 3, 6, 12 e 24 meses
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

# Prazos fixos em dias úteis: 1, 3, 6, 12 e 24 meses
prazos_alvo <- c(
  surpresa_1m = 21, surpresa_3m = 63, surpresa_6m = 126,
  surpresa_12m = 252, surpresa_24m = 504
)


# 2. Eventos e janelas ----

eventos_politica_monetaria <- read_csv(
  here("dados", "tratados", "eventos_politica_monetaria.csv"),
  show_col_types = FALSE
)

# O Copom divulga a decisão depois do fechamento do mercado: a janela vai do
# fechamento do dia da decisão ao fechamento do dia útil seguinte
janelas_eventos <- eventos_politica_monetaria |>
  mutate(
    data_antes = data_evento,
    data_depois = add.bizdays(data_evento, 1, "Brazil/B3")
  )


# 3. Curvas PRE das datas necessárias ----

datas_curvas <- sort(unique(c(janelas_eventos$data_antes, janelas_eventos$data_depois)))

# Download das curvas (cerca de 480 datas; pode levar alguns minutos). Datas já
# baixadas ficam no cache e não são baixadas de novo
fetch_marketdata("b3-reference-rates", refdate = datas_curvas, curve_name = "PRE")

curvas_pre_eventos <- yc_brl_get() |>
  filter(refdate %in% datas_curvas) |>
  collect()

# Confere se as colunas usadas abaixo existem com esses nomes
stopifnot(all(c("refdate", "forward_date", "r_252") %in% names(curvas_pre_eventos)))

# Prazo de cada vértice em dias úteis, contado da data de referência da curva
curvas_pre_eventos <- curvas_pre_eventos |>
  mutate(dias_uteis = bizdays(refdate, forward_date, "Brazil/B3")) |>
  filter(dias_uteis > 0)

datas_sem_curva <- setdiff(datas_curvas, unique(curvas_pre_eventos$refdate))
cat("Datas sem curva PRE:", length(datas_sem_curva), "\n")
if (length(datas_sem_curva) > 0) print(as.Date(datas_sem_curva))


# 4. Interpolação flat-forward ----

# Interpola linearmente o log do fator de juros entre vértices vizinhos, o que
# equivale a supor taxa a termo constante entre eles. Taxas em base 252, na
# forma decimal (0,14 = 14% a.a.). Fora do intervalo dos vértices, devolve NA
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

# Taxas nos prazos fixos para cada curva diária
taxas_prazo_fixo <- curvas_pre_eventos |>
  arrange(refdate, dias_uteis) |>
  reframe(
    prazo = names(prazos_alvo),
    taxa = interpolar_flat_forward(dias_uteis, r_252, prazos_alvo),
    .by = refdate
  )


# 5. Surpresas ----

# Surpresa = taxa no fechamento do dia útil seguinte menos taxa no fechamento
# do dia da decisão, em pontos-base
surpresas_longas <- janelas_eventos |>
  dplyr::select(data_evento, numero_reuniao, tipo_evento, evento_principal, data_antes, data_depois) |>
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
  mutate(surpresa_pb = (taxa_depois - taxa_antes) * 10000)

surpresas_copom_por_prazo <- surpresas_longas |>
  dplyr::select(data_evento, numero_reuniao, tipo_evento, evento_principal, prazo, surpresa_pb) |>
  pivot_wider(names_from = prazo, values_from = surpresa_pb) |>
  relocate(all_of(names(prazos_alvo)), .after = evento_principal) |>
  arrange(data_evento)


# 6. Conferências ----

cat("\nEventos:", nrow(surpresas_copom_por_prazo), "\n")

# Eventos sem surpresa calculada em algum prazo
surpresas_copom_por_prazo |>
  filter(if_any(all_of(names(prazos_alvo)), is.na)) |>
  print(n = Inf)

# Estatísticas descritivas por prazo, em pontos-base
surpresas_copom_por_prazo |>
  pivot_longer(all_of(names(prazos_alvo)), names_to = "prazo", values_to = "surpresa_pb") |>
  group_by(prazo) |>
  summarise(
    n = sum(!is.na(surpresa_pb)),
    media = mean(surpresa_pb, na.rm = TRUE),
    desvio_padrao = sd(surpresa_pb, na.rm = TRUE),
    p01 = quantile(surpresa_pb, 0.01, na.rm = TRUE),
    mediana = median(surpresa_pb, na.rm = TRUE),
    p99 = quantile(surpresa_pb, 0.99, na.rm = TRUE)
  ) |>
  mutate(prazo = factor(prazo, levels = names(prazos_alvo))) |>
  arrange(prazo) |>
  print()

# As 10 maiores surpresas no prazo de 3 meses, para conferir com episódios
# conhecidos
surpresas_copom_por_prazo |>
  slice_max(abs(surpresa_3m), n = 10) |>
  dplyr::select(data_evento, numero_reuniao, tipo_evento, surpresa_1m, surpresa_3m, surpresa_12m) |>
  print()


# 7. Gráfico ----

grafico_surpresas_3m <- surpresas_copom_por_prazo |>
  ggplot(aes(data_evento, surpresa_3m, colour = tipo_evento)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_segment(aes(xend = data_evento, yend = 0), linewidth = 0.4) +
  geom_point(size = 1.2) +
  labs(
    title = "Surpresas de política monetária no prazo de 3 meses",
    subtitle = "Variação da curva PRE entre o dia da decisão do Copom e o dia útil seguinte",
    x = NULL, y = "pontos-base", colour = NULL,
    caption = paste("Fonte: B3 (curva PRE, via rb3) e BCB. Coleta:", data_coleta)
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_surpresas_3m)

ggsave(
  here("outputs", "graficos", "surpresas_copom_3m.png"),
  grafico_surpresas_3m, width = 8, height = 4.5, dpi = 300
)


# 8. Base tratada ----

write_csv(
  mutate(surpresas_copom_por_prazo, data_coleta = data_coleta),
  here("dados", "tratados", "surpresas_copom_por_prazo.csv")
)

sessionInfo()
