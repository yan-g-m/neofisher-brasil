# =============================================================================
# Objetivo: resumir as surpresas por prazo em dois fatores (etapa 2 da base de
#           surpresas): nível (decisão da reunião) e trajetória (notícia sobre
#           os juros futuros, sem efeito sobre o prazo de 1 mês)
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, here
# Fontes de dados: dados/tratados/surpresas_copom_por_prazo.csv (script 08)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(here)

colunas_surpresa <- c(
  "surpresa_1m", "surpresa_3m", "surpresa_6m", "surpresa_12m", "surpresa_24m"
)

# Só reuniões ordinárias com surpresa nos cinco prazos
surpresas_reunioes_ordinarias <- read_csv(
  here("dados", "tratados", "surpresas_copom_por_prazo.csv"),
  show_col_types = FALSE
) |>
  filter(evento_principal) |>
  drop_na(all_of(colunas_surpresa))


# 2. Função de extração e rotação dos fatores ----

estimar_fatores_surpresa <- function(surpresas) {
  matriz_surpresas <- as.matrix(surpresas[, colunas_surpresa])

  # Componentes principais das surpresas padronizadas; os dois primeiros,
  # reescalados para variância unitária
  componentes <- prcomp(matriz_surpresas, center = TRUE, scale. = TRUE)
  dois_componentes <- scale(componentes$x[, 1:2])

  # Rotação: o fator de trajetória é a combinação dos dois componentes com
  # carga zero sobre a surpresa de 1 mês; o de nível é a combinação
  # ortogonal a ele
  cargas_1m <- coef(lm(matriz_surpresas[, "surpresa_1m"] ~ dois_componentes))[2:3]
  direcao_nivel <- cargas_1m / sqrt(sum(cargas_1m^2))
  direcao_trajetoria <- c(-direcao_nivel[2], direcao_nivel[1])

  fator_nivel_bruto <- as.numeric(dois_componentes %*% direcao_nivel)
  fator_trajetoria_bruto <- as.numeric(dois_componentes %*% direcao_trajetoria)

  # Escala: o nível move a surpresa de 1 mês um a um; a trajetória move a de
  # 12 meses um a um. Unidade dos dois fatores: pontos-base, com sinal
  # positivo = aperto
  escala_nivel <- coef(lm(matriz_surpresas[, "surpresa_1m"] ~ fator_nivel_bruto))[2]
  escala_trajetoria <- coef(lm(matriz_surpresas[, "surpresa_12m"] ~ fator_trajetoria_bruto))[2]

  fatores <- surpresas |>
    dplyr::select(data_evento, numero_reuniao) |>
    mutate(
      fator_nivel_pb = fator_nivel_bruto * escala_nivel,
      fator_trajetoria_pb = fator_trajetoria_bruto * escala_trajetoria
    )

  variancia_explicada <- tibble(
    componente = paste0("CP", seq_along(componentes$sdev)),
    proporcao_variancia = round(componentes$sdev^2 / sum(componentes$sdev^2), 3)
  )

  list(fatores = fatores, variancia_explicada = variancia_explicada)
}


# 3. Estimação nas duas amostras ----

# Principal: 2004 em diante (diagnóstico de variância, script 09).
# Robustez: abril de 2000 em diante
resultado_principal <- surpresas_reunioes_ordinarias |>
  filter(data_evento >= as.Date("2004-01-01")) |>
  estimar_fatores_surpresa()

resultado_amostra_completa <- estimar_fatores_surpresa(surpresas_reunioes_ordinarias)

fatores_surpresa_copom <- bind_rows(
  mutate(resultado_principal$fatores, amostra = "principal_2004"),
  mutate(resultado_amostra_completa$fatores, amostra = "completa_2000")
)


# 4. Conferências (amostra principal) ----

# Quanto cada componente explica: os dois primeiros devem somar mais de 90%
print(resultado_principal$variancia_explicada)

fatores_principais <- resultado_principal$fatores

# Correlação entre os fatores: deve ser praticamente zero
cat(
  "\nCorrelação nível x trajetória:",
  round(cor(fatores_principais$fator_nivel_pb, fatores_principais$fator_trajetoria_pb), 3),
  "\n\n"
)

# Efeito de cada fator sobre cada prazo: a trajetória deve ter efeito zero no
# prazo de 1 mês e crescente nos prazos longos
efeitos_por_prazo <- map(
  colunas_surpresa,
  \(coluna) {
    regressao <- lm(
      surpresas_reunioes_ordinarias |>
        filter(data_evento >= as.Date("2004-01-01")) |>
        pull(all_of(coluna)) ~
        fatores_principais$fator_nivel_pb + fatores_principais$fator_trajetoria_pb
    )

    tibble(
      prazo = coluna,
      efeito_nivel = round(coef(regressao)[2], 2),
      efeito_trajetoria = round(coef(regressao)[3], 2),
      r2 = round(summary(regressao)$r.squared, 3)
    )
  }
) |>
  list_rbind()

print(efeitos_por_prazo)

# Reunião de 31/08/2011: corte inesperado, deve aparecer como surpresa de
# nível negativa
fatores_principais |>
  filter(data_evento == as.Date("2011-08-31")) |>
  print()


# 5. Gráfico ----

grafico_fatores <- fatores_principais |>
  pivot_longer(
    c(fator_nivel_pb, fator_trajetoria_pb),
    names_to = "fator", values_to = "pontos_base"
  ) |>
  mutate(
    fator = dplyr::recode(
      fator,
      fator_nivel_pb = "Nível (decisão da reunião)",
      fator_trajetoria_pb = "Trajetória (juros futuros)"
    )
  ) |>
  ggplot(aes(data_evento, pontos_base)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_segment(aes(xend = data_evento, yend = 0), linewidth = 0.4, colour = "grey30") +
  geom_point(size = 1, colour = "grey30") +
  facet_wrap(~fator, ncol = 1) +
  labs(
    title = "Fatores de surpresa de política monetária do Copom, 2004 em diante",
    x = NULL, y = "pontos-base",
    caption = "Fonte: B3 (curva PRE, via rb3) e BCB"
  ) +
  theme_minimal()

print(grafico_fatores)

ggsave(
  here("outputs", "graficos", "fatores_surpresa_copom.png"),
  grafico_fatores, width = 8, height = 6, dpi = 300
)


# 6. Base tratada ----

write_csv(
  fatores_surpresa_copom,
  here("dados", "tratados", "fatores_surpresa_copom.csv")
)

sessionInfo()
