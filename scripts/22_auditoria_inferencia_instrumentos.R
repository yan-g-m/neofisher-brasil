# =============================================================================
# Objetivo: checagens da auditoria econométrica sobre os instrumentos das
#           projeções locais (choque monetário puro, 2004 em diante)
#   1. Forma reduzida: resposta dos preços diretamente ao choque
#   2. F efetivo comparado ao valor crítico de Montiel Olea-Pflueger
#   3. Intervalos de Anderson-Rubin para as Regressões A e B
#   4. Autocorrelação e previsibilidade dos choques
#   5. Projeções locais com defasagens do próprio instrumento como controle
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, AER, sandwich, here
# Fontes de dados: dados/tratados/base_mensal_projecoes_locais.csv (script 12)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(AER)
library(sandwich)
library(here)

inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48
horizontes_resumo <- c(0, 3, 6, 12, 18, 24, 36, 48)
numero_defasagens <- 12

# Valor crítico do F efetivo para viés de no máximo 10% do viés de MQO, teste
# a 5%, um instrumento
valor_critico_f_efetivo <- 23.1

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)

nomes_controles <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)

regressoes <- tribble(
  ~regressao,                               ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "variacao_di_12m",  "choque_trajetoria_monetario"
)


# 2. Funções ----

montar_dados_horizonte <- function(dados, variaveis, controles, horizonte) {
  dados |>
    mutate(resposta = 100 * (lead(log_preco, horizonte) - lag(log_preco))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variaveis, controles)))
}

erro_padrao_hac <- function(modelo, coeficiente, horizonte) {
  sqrt(diag(NeweyWest(modelo, lag = horizonte + 1, prewhite = FALSE)))[coeficiente]
}

# Forma reduzida: preços sobre o choque, sem passar pela variável de juros
estimar_forma_reduzida <- function(instrumento, horizonte) {
  dados_horizonte <- montar_dados_horizonte(base_mensal, instrumento, nomes_controles, horizonte)

  modelo <- lm(
    as.formula(paste("resposta ~", instrumento, "+", paste(nomes_controles, collapse = " + "))),
    data = dados_horizonte
  )

  efeito <- coef(modelo)[instrumento]
  erro_padrao <- erro_padrao_hac(modelo, instrumento, horizonte)

  tibble(
    efeito_forma_reduzida = efeito,
    estatistica_t_forma_reduzida = efeito / erro_padrao
  )
}

# F efetivo: com um instrumento, quadrado da estatística t robusta do
# instrumento no primeiro estágio
calcular_f_efetivo <- function(variavel_juros, instrumento, horizonte) {
  dados_horizonte <- montar_dados_horizonte(
    base_mensal, c(variavel_juros, instrumento), nomes_controles, horizonte
  )

  primeiro_estagio <- lm(
    as.formula(paste(variavel_juros, "~", instrumento, "+", paste(nomes_controles, collapse = " + "))),
    data = dados_horizonte
  )

  (coef(primeiro_estagio)[instrumento] /
    erro_padrao_hac(primeiro_estagio, instrumento, horizonte))^2
}

# Intervalo de Anderson-Rubin a 90%: reúne os efeitos candidatos b0 para os
# quais o choque não explica (resposta - b0 x juros). Válido com instrumento
# fraco
calcular_intervalo_anderson_rubin <- function(variavel_juros, instrumento, horizonte,
                                              grade_efeitos = seq(-20, 20, by = 0.05)) {
  dados_horizonte <- montar_dados_horizonte(
    base_mensal, c(variavel_juros, instrumento), nomes_controles, horizonte
  )
  termos_controle <- paste(nomes_controles, collapse = " + ")

  aceito <- map_lgl(grade_efeitos, \(efeito_candidato) {
    dados_teste <- mutate(
      dados_horizonte,
      resposta_ajustada = resposta - efeito_candidato * .data[[variavel_juros]]
    )

    modelo_teste <- lm(
      as.formula(paste("resposta_ajustada ~", instrumento, "+", termos_controle)),
      data = dados_teste
    )

    abs(coef(modelo_teste)[instrumento] / erro_padrao_hac(modelo_teste, instrumento, horizonte)) < 1.645
  })

  efeitos_aceitos <- grade_efeitos[aceito]

  tibble(
    limite_inferior_ar_90 = if (length(efeitos_aceitos) == 0) NA_real_ else min(efeitos_aceitos),
    limite_superior_ar_90 = if (length(efeitos_aceitos) == 0) NA_real_ else max(efeitos_aceitos),
    zero_no_intervalo = 0 %in% round(efeitos_aceitos, 2),
    ilimitado = aceito[1] | aceito[length(aceito)],
    conjunto_desconexo = length(efeitos_aceitos) > 0 && any(diff(which(aceito)) > 1)
  )
}


# 3. Forma reduzida, F efetivo e Anderson-Rubin ----

diagnostico_instrumentos <- expand_grid(regressoes, horizonte = horizontes_resumo) |>
  mutate(
    forma_reduzida = map2(instrumento, horizonte, estimar_forma_reduzida),
    f_efetivo = pmap_dbl(list(variavel_juros, instrumento, horizonte), calcular_f_efetivo),
    instrumento_forte = f_efetivo >= valor_critico_f_efetivo,
    anderson_rubin = pmap(list(variavel_juros, instrumento, horizonte), calcular_intervalo_anderson_rubin)
  ) |>
  dplyr::select(regressao, horizonte, forma_reduzida, f_efetivo, instrumento_forte, anderson_rubin) |>
  unnest(c(forma_reduzida, anderson_rubin))

diagnostico_instrumentos |>
  mutate(across(where(is.double), \(valor) round(valor, 2))) |>
  print(n = Inf, width = Inf)

write_csv(
  diagnostico_instrumentos,
  here("outputs", "tabelas", "auditoria_forma_reduzida_anderson_rubin.csv")
)


# 4. Autocorrelação e previsibilidade dos choques ----

# Um choque bem medido não deve ter autocorrelação nem ser previsto pelas
# condições macroeconômicas anteriores
choques_amostra <- base_mensal |>
  filter(mes >= inicio_amostra_principal) |>
  drop_na(all_of(nomes_controles))

diagnostico_choques <- regressoes |>
  mutate(resultado = map(instrumento, \(nome_choque) {
    serie_choque <- choques_amostra[[nome_choque]]

    teste_ljung_box <- Box.test(serie_choque, lag = 12, type = "Ljung-Box")

    modelo_previsibilidade <- lm(
      as.formula(paste(nome_choque, "~", paste(nomes_controles, collapse = " + "))),
      data = choques_amostra
    )
    teste_previsibilidade <- linearHypothesis(
      modelo_previsibilidade,
      nomes_controles,
      vcov. = NeweyWest(modelo_previsibilidade, lag = 12, prewhite = FALSE),
      test = "F"
    )

    tibble(
      p_valor_ljung_box_12 = teste_ljung_box$p.value,
      r2_previsibilidade = summary(modelo_previsibilidade)$r.squared,
      p_valor_previsibilidade_hac = teste_previsibilidade[2, "Pr(>F)"]
    )
  })) |>
  unnest(resultado)

diagnostico_choques |>
  dplyr::select(regressao, p_valor_ljung_box_12, r2_previsibilidade, p_valor_previsibilidade_hac) |>
  mutate(across(where(is.double), \(valor) round(valor, 3))) |>
  print(width = Inf)

write_csv(
  diagnostico_choques,
  here("outputs", "tabelas", "auditoria_autocorrelacao_previsibilidade_choques.csv")
)


# 5. Projeções locais com defasagens do instrumento ----

# Se o choque tiver autocorrelação, choques passados contaminam a resposta
# atribuída ao choque de hoje; controlar por eles remove esse canal
defasagens_choques <- expand_grid(
  variavel = regressoes$instrumento,
  defasagem = 1:numero_defasagens
) |>
  pmap(\(variavel, defasagem) {
    tibble(!!paste0(variavel, "_lag", defasagem) := lag(base_mensal[[variavel]], defasagem))
  }) |>
  list_cbind()

base_com_defasagens_choque <- bind_cols(base_mensal, defasagens_choques)

estimar_projecao_local_iv_defasagens_choque <- function(variavel_juros, instrumento, horizonte) {
  controles <- c(nomes_controles, paste0(instrumento, "_lag", 1:numero_defasagens))

  dados_horizonte <- montar_dados_horizonte(
    base_com_defasagens_choque, c(variavel_juros, instrumento), controles, horizonte
  )
  termos_controle <- paste(controles, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~", variavel_juros, "+", termos_controle, "|", instrumento, "+", termos_controle
    )),
    data = dados_horizonte
  )

  efeito <- coef(modelo_iv)[variavel_juros]

  tibble(
    horizonte = horizonte,
    efeito = efeito,
    estatistica_t = efeito / erro_padrao_hac(modelo_iv, variavel_juros, horizonte)
  )
}

respostas_defasagens_choque <- expand_grid(regressoes, horizonte = horizontes) |>
  mutate(resultado = pmap(
    list(variavel_juros, instrumento, horizonte),
    estimar_projecao_local_iv_defasagens_choque
  )) |>
  dplyr::select(regressao, resultado) |>
  unnest(resultado)

respostas_defasagens_choque |>
  filter(horizonte %in% horizontes_resumo) |>
  mutate(across(c(efeito, estatistica_t), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  respostas_defasagens_choque,
  here("outputs", "tabelas", "auditoria_projecoes_locais_defasagens_choque.csv")
)

sessionInfo()
