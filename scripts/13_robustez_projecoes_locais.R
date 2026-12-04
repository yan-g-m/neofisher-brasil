# =============================================================================
# Objetivo: testes de robustez das projeções locais com o choque monetário
#           puro (pré-registrados no documento de especificação)
#   1. Principal: amostra a partir de 2004, resposta medida de t-1 a t+h
#   2. Surpresas zeradas nos anos de ruído alto (2008, 2020, 2021)
#   3. Amostra a partir de 2009
#   4. Resposta medida a partir do mês seguinte ao choque (de t a t+h)
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, AER, sandwich, here
# Fontes de dados: dados/tratados/base_mensal_projecoes_locais.csv (script 12)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(AER)
library(sandwich)
library(here)

horizontes <- 0:48
anos_ruido_alto <- c(2008, 2020, 2021)

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)

nomes_controles <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)

# Versão da base com as surpresas zeradas nos anos de ruído alto
base_sem_anos_ruidosos <- base_mensal |>
  mutate(across(
    c(choque_nivel_monetario, choque_trajetoria_monetario),
    \(choque) if_else(year(mes) %in% anos_ruido_alto, 0, choque)
  ))


# 2. Função de estimação ----

# Mesma estimação do script 12, com três opções: base de dados, início da
# amostra e mês de partida da resposta ("anterior": de t-1 a t+h;
# "choque": de t a t+h, que exclui a inflação do próprio mês da reunião)
estimar_projecao_local_iv <- function(dados, variavel_juros, instrumento, horizonte,
                                      inicio_amostra, partida_resposta) {
  defasagem_partida <- if (partida_resposta == "anterior") 1 else 0

  dados_horizonte <- dados |>
    mutate(resposta = 100 * (lead(log_preco, horizonte) - lag(log_preco, defasagem_partida))) |>
    filter(mes >= inicio_amostra) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, nomes_controles)))

  termos_controle <- paste(nomes_controles, collapse = " + ")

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


# 3. Especificações ----

regressoes <- tribble(
  ~regressao,                               ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "variacao_di_12m",  "choque_trajetoria_monetario"
)

versoes_robustez <- tribble(
  ~especificacao,                    ~dados,                          ~inicio_amostra,        ~partida_resposta,
  "1. Principal",                    list(base_mensal),               as.Date("2004-01-01"),  "anterior",
  "2. Sem 2008, 2020 e 2021",        list(base_sem_anos_ruidosos),    as.Date("2004-01-01"),  "anterior",
  "3. A partir de 2009",             list(base_mensal),               as.Date("2009-01-01"),  "anterior",
  "4. Resposta a partir de t",       list(base_mensal),               as.Date("2004-01-01"),  "choque"
)

# Na especificação 4, o horizonte 0 é identicamente zero e fica de fora
respostas_robustez <- expand_grid(regressoes, versoes_robustez, horizonte = horizontes) |>
  filter(!(partida_resposta == "choque" & horizonte == 0)) |>
  mutate(
    resultado = pmap(
      list(dados, variavel_juros, instrumento, horizonte, inicio_amostra, partida_resposta),
      \(dados, variavel_juros, instrumento, horizonte, inicio_amostra, partida_resposta) {
        estimar_projecao_local_iv(
          dados[[1]], variavel_juros, instrumento, horizonte,
          inicio_amostra, partida_resposta
        )
      }
    )
  ) |>
  dplyr::select(regressao, especificacao, resultado) |>
  unnest(resultado)


# 4. Resultados ----

respostas_robustez |>
  filter(horizonte %in% c(0, 6, 12, 24, 36, 48)) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(regressao, especificacao, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  arrange(regressao, especificacao, horizonte) |>
  print(n = Inf)

write_csv(
  respostas_robustez,
  here("outputs", "tabelas", "robustez_projecoes_locais.csv")
)


# 5. Gráfico ----

grafico_robustez <- ggplot(respostas_robustez, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.7) +
  facet_grid(regressao ~ especificacao, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Robustez: resposta do nível de preços a uma alta de 1 p.p. nos juros",
    subtitle = "Choque monetário puro. Faixas de 68% e 90%",
    x = "meses depois do choque", y = "% (variação acumulada do IPCA)",
    caption = "Fonte: B3, BCB, IBGE e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_robustez)

ggsave(
  here("outputs", "graficos", "robustez_projecoes_locais.png"),
  grafico_robustez, width = 13, height = 6.5, dpi = 300
)

sessionInfo()
