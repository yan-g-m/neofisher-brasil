# =============================================================================
# Objetivo:
#   1. Estimar a resposta das expectativas de inflação de longo prazo (Focus,
#      ano t+3) a choques de política monetária, por projeções locais com
#      variável instrumental (Resposta 2 da especificação)
#   2. Calcular intervalos de Anderson-Rubin para a resposta do nível de
#      preços na Regressão A, válidos mesmo com instrumento fraco
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, rbcb, AER, sandwich, here
# Fontes de dados:
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
#   - BCB, Focus: expectativas anuais de mercado para o IPCA, via rbcb
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48
numero_defasagens <- 12

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)

nomes_controles_base <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)


# 2. Expectativas de inflação de longo prazo ----

expectativas_ipca_bruto <- get_annual_market_expectations(
  "IPCA", start_date = "2003-01-01"
)

write_csv(
  mutate(expectativas_ipca_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("focus_ipca_anual_coleta_", data_coleta, ".csv"))
)

# Confere os nomes das colunas usadas abaixo
print(names(expectativas_ipca_bruto))
stopifnot(all(c("date", "reference_date", "median", "base") %in% names(expectativas_ipca_bruto)))

# Mediana das expectativas para o IPCA do ano t+3 (horizonte longo, além do
# alcance da política corrente), base de cálculo com todos os respondentes,
# média mensal
expectativa_longo_prazo_mensal <- expectativas_ipca_bruto |>
  filter(base == 0, as.integer(reference_date) == year(date) + 3) |>
  mutate(mes = floor_date(date, "month")) |>
  summarise(expectativa_ipca_t3 = mean(median), .by = mes)

base_expectativas <- base_mensal |>
  left_join(expectativa_longo_prazo_mensal, by = "mes", relationship = "one-to-one") |>
  arrange(mes) |>
  mutate(variacao_expectativa = expectativa_ipca_t3 - lag(expectativa_ipca_t3))

cat(
  "Meses com expectativa t+3 a partir de 2004:",
  sum(!is.na(base_expectativas$expectativa_ipca_t3[base_expectativas$mes >= inicio_amostra_principal])),
  "\n"
)

# Defasagens da variação da expectativa, como controle adicional
defasagens_expectativa <- map(1:numero_defasagens, \(defasagem) {
  tibble(!!paste0("variacao_expectativa_l", defasagem) := lag(base_expectativas$variacao_expectativa, defasagem))
}) |>
  list_cbind()

base_expectativas <- bind_cols(base_expectativas, defasagens_expectativa)


# 3. Projeções locais genéricas ----

# Resposta: escala x (variável em t+h menos variável em t-1). Para o nível de
# preços, escala 100 sobre o log (%); para a expectativa, escala 1 (p.p.)
montar_dados_horizonte <- function(dados, variavel_resposta, escala, variavel_juros,
                                   instrumento, controles, horizonte) {
  dados |>
    mutate(resposta = escala * (lead(.data[[variavel_resposta]], horizonte) - lag(.data[[variavel_resposta]]))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, controles)))
}

estimar_projecao_local_iv <- function(dados, variavel_resposta, escala, variavel_juros,
                                      instrumento, controles, horizonte) {
  dados_horizonte <- montar_dados_horizonte(
    dados, variavel_resposta, escala, variavel_juros, instrumento, controles, horizonte
  )
  termos_controle <- paste(controles, collapse = " + ")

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


# 4. Resposta das expectativas de longo prazo ----

controles_expectativa <- c(nomes_controles_base, names(defasagens_expectativa))

regressoes <- tribble(
  ~regressao,                               ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "variacao_di_12m",  "choque_trajetoria_monetario"
)

respostas_expectativas <- expand_grid(regressoes, horizonte = horizontes) |>
  mutate(
    resultado = pmap(
      list(variavel_juros, instrumento, horizonte),
      \(variavel_juros, instrumento, horizonte) {
        estimar_projecao_local_iv(
          base_expectativas, "expectativa_ipca_t3", 1,
          variavel_juros, instrumento, controles_expectativa, horizonte
        )
      }
    )
  ) |>
  dplyr::select(regressao, resultado) |>
  unnest(resultado)

respostas_expectativas |>
  filter(horizonte %in% c(0, 3, 6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(regressao, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  respostas_expectativas,
  here("outputs", "tabelas", "projecoes_locais_iv_expectativas_t3.csv")
)

grafico_expectativas <- ggplot(respostas_expectativas, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~regressao, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 6)) +
  labs(
    title = "Resposta da expectativa de inflação para t+3 a uma alta de 1 p.p. nos juros",
    subtitle = "Focus, mediana. Choque monetário puro, 2004 em diante. Faixas de 68% e 90%",
    x = "meses depois do choque", y = "p.p. (variação da expectativa)",
    caption = "Fonte: BCB (Focus), B3 e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_expectativas)

ggsave(
  here("outputs", "graficos", "projecoes_locais_iv_expectativas_t3.png"),
  grafico_expectativas, width = 8, height = 6.5, dpi = 300
)


# 5. Intervalos de Anderson-Rubin (Regressão A, nível de preços) ----

# Para cada valor candidato b0 do efeito, regride (resposta - b0 x juros) no
# instrumento e nos controles e testa se o coeficiente do instrumento é zero,
# com erro-padrão de Newey-West. O intervalo de 90% reúne os b0 não
# rejeitados a 10%. Se os extremos da grade forem aceitos, o intervalo é
# ilimitado naquele lado
calcular_intervalo_anderson_rubin <- function(horizonte, grade_efeitos = seq(-40, 40, by = 0.1)) {
  dados_horizonte <- montar_dados_horizonte(
    base_mensal, "log_preco", 100, "variacao_selic", "choque_nivel_monetario",
    nomes_controles_base, horizonte
  )
  termos_controle <- paste(nomes_controles_base, collapse = " + ")

  aceito <- map_lgl(grade_efeitos, \(efeito_candidato) {
    dados_teste <- mutate(dados_horizonte, resposta_ajustada = resposta - efeito_candidato * variacao_selic)

    modelo_teste <- lm(
      as.formula(paste("resposta_ajustada ~ choque_nivel_monetario +", termos_controle)),
      data = dados_teste
    )
    erro_padrao <- sqrt(diag(NeweyWest(modelo_teste, lag = horizonte + 1, prewhite = FALSE)))["choque_nivel_monetario"]

    abs(coef(modelo_teste)["choque_nivel_monetario"] / erro_padrao) < 1.645
  })

  efeitos_aceitos <- grade_efeitos[aceito]

  tibble(
    horizonte = horizonte,
    limite_inferior_ar_90 = if (length(efeitos_aceitos) == 0) NA_real_ else min(efeitos_aceitos),
    limite_superior_ar_90 = if (length(efeitos_aceitos) == 0) NA_real_ else max(efeitos_aceitos),
    ilimitado = aceito[1] | aceito[length(aceito)],
    conjunto_desconexo = length(efeitos_aceitos) > 0 &&
      any(diff(which(aceito)) > 1)
  )
}

intervalos_anderson_rubin <- map(c(6, 12, 24, 36, 48), calcular_intervalo_anderson_rubin) |>
  list_rbind()

print(intervalos_anderson_rubin)

write_csv(
  intervalos_anderson_rubin,
  here("outputs", "tabelas", "anderson_rubin_regressao_a.csv")
)

sessionInfo()
