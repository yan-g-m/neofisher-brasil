# =============================================================================
# Objetivo: estimar a resposta do nível de preços a choques de política
#           monetária por projeções locais com variável instrumental (LP-IV)
#   - Regressão A: variação da meta Selic instrumentada pelo fator de nível
#   - Regressão B: variação da taxa DI de 12 meses instrumentada pelo fator de
#     trajetória
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, rbcb, rb3, bizdays, AER, sandwich, here
# Fontes de dados:
#   - dados/tratados/fatores_surpresa_copom_decompostos.csv (script 11)
#   - dados/tratados/selic_ipca_mensal_dessaz.csv (script 03)
#   - dados/brutos/meta_selic_sgs432_coleta_*.csv (script 07)
#   - BCB/SGS 1: dólar PTAX venda, diário
#   - BCB/SGS 24364: IBC-Br com ajuste sazonal, mensal
#   - B3: curva PRE no último dia útil de cada mês, via rb3
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 definida antes de carregar o pacote, como ele exige
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(rbcb)
library(rb3)
library(bizdays)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
inicio_dados <- as.Date("2003-01-01")
horizontes <- 0:48
numero_defasagens <- 12


# 2. Funções auxiliares ----

# A API do SGS às vezes devolve erro temporário (502, 503); tenta de novo
# até cinco vezes, com espera crescente, antes de desistir
baixar_janela_sgs <- function(codigo_sgs, inicio, fim, tentativas = 5) {
  for (tentativa in seq_len(tentativas)) {
    resultado <- tryCatch(
      get_series(codigo_sgs, start_date = inicio, end_date = fim),
      error = \(erro) erro
    )
    if (!inherits(resultado, "error")) return(resultado)

    message(
      "SGS ", codigo_sgs, ": falha na tentativa ", tentativa,
      " (", conditionMessage(resultado), "). Nova tentativa em ",
      10 * tentativa, " segundos"
    )
    Sys.sleep(10 * tentativa)
  }
  stop(resultado)
}

# A API do SGS recusa consultas com mais de 10 anos; coleta em janelas de 9 anos
coletar_serie_sgs <- function(codigo_sgs, nome_serie, data_inicial,
                              data_final = Sys.Date()) {
  inicios_janelas <- seq(data_inicial, data_final, by = "9 years")
  finais_janelas <- c(inicios_janelas[-1] - 1, data_final)

  map2(
    inicios_janelas, finais_janelas,
    \(inicio, fim) baixar_janela_sgs(codigo_sgs, inicio, fim)
  ) |>
    list_rbind() |>
    setNames(c("date", nome_serie)) |>
    distinct(date, .keep_all = TRUE)
}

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


# 3. Choques mensais ----

# Soma das surpresas das reuniões de cada mês; meses sem reunião recebem zero.
# Convertidos de pontos-base para pontos percentuais. Choques totais e
# componentes monetários puros (script 11)
choques_mensais <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv"),
  show_col_types = FALSE
) |>
  mutate(mes = floor_date(data_evento, "month")) |>
  summarise(
    choque_nivel = sum(fator_nivel_pb) / 100,
    choque_trajetoria = sum(fator_trajetoria_pb) / 100,
    choque_nivel_monetario = sum(nivel_monetario_pb) / 100,
    choque_trajetoria_monetario = sum(trajetoria_monetario_pb) / 100,
    .by = mes
  )


# 4. Variáveis macroeconômicas mensais ----

# Nível de preços: índice construído a partir do IPCA mensal dessazonalizado
precos_mensais <- read_csv(
  here("dados", "tratados", "selic_ipca_mensal_dessaz.csv"),
  show_col_types = FALSE
) |>
  arrange(data) |>
  transmute(
    mes = floor_date(data, "month"),
    log_preco = cumsum(log((1 + ipca_anualizado_dessaz / 100)^(1 / 12)))
  )

# Meta Selic no último dia de cada mês (arquivo bruto mais recente do script 07)
arquivo_meta_selic <- list.files(
  here("dados", "brutos"),
  pattern = "^meta_selic_sgs432_coleta_.*\\.csv$",
  full.names = TRUE
) |>
  max()

meta_selic_mensal <- read_csv(arquivo_meta_selic, show_col_types = FALSE) |>
  mutate(mes = floor_date(data, "month")) |>
  slice_max(data, by = mes) |>
  dplyr::select(mes, meta_selic)

# Câmbio: média mensal da PTAX de venda
cambio_mensal <- coletar_serie_sgs(1, "ptax_venda", inicio_dados) |>
  mutate(mes = floor_date(date, "month")) |>
  summarise(log_cambio = log(mean(ptax_venda)), .by = mes)

# Atividade: IBC-Br com ajuste sazonal
atividade_mensal <- coletar_serie_sgs(24364, "ibc_br", inicio_dados) |>
  transmute(mes = floor_date(date, "month"), log_ibc_br = log(ibc_br))

# Taxa DI de 12 meses no último dia útil de cada mês
ultimos_dias_uteis <- seq(inicio_dados, floor_date(Sys.Date(), "month") - 1, by = "month") |>
  map(\(mes) preceding(ceiling_date(mes, "month") - 1, "Brazil/B3")) |>
  list_c()

fetch_marketdata("b3-reference-rates", refdate = ultimos_dias_uteis, curve_name = "PRE")

di_12m_mensal <- yc_brl_get() |>
  filter(refdate %in% ultimos_dias_uteis) |>
  collect() |>
  mutate(dias_uteis = bizdays(refdate, forward_date, "Brazil/B3")) |>
  filter(dias_uteis > 0) |>
  arrange(refdate, dias_uteis) |>
  summarise(di_12m = 100 * interpolar_flat_forward(dias_uteis, r_252, 252), .by = refdate) |>
  transmute(mes = floor_date(refdate, "month"), di_12m)


# 5. Base mensal ----

base_mensal <- tibble(mes = seq(inicio_dados, max(precos_mensais$mes), by = "month")) |>
  left_join(precos_mensais, by = "mes", relationship = "one-to-one") |>
  left_join(meta_selic_mensal, by = "mes", relationship = "one-to-one") |>
  left_join(cambio_mensal, by = "mes", relationship = "one-to-one") |>
  left_join(atividade_mensal, by = "mes", relationship = "one-to-one") |>
  left_join(di_12m_mensal, by = "mes", relationship = "one-to-one") |>
  left_join(choques_mensais, by = "mes", relationship = "one-to-one") |>
  arrange(mes) |>
  mutate(
    across(starts_with("choque_"), \(choque) replace_na(choque, 0)),
    inflacao_mensal = 100 * (log_preco - lag(log_preco)),
    variacao_selic = meta_selic - lag(meta_selic),
    variacao_di_12m = di_12m - lag(di_12m),
    variacao_cambio = 100 * (log_cambio - lag(log_cambio)),
    variacao_atividade = 100 * (log_ibc_br - lag(log_ibc_br))
  )

# Confere lacunas nas variáveis usadas
base_mensal |>
  filter(mes >= inicio_amostra_principal) |>
  summarise(across(
    c(inflacao_mensal, variacao_selic, variacao_di_12m, variacao_cambio, variacao_atividade),
    \(coluna) sum(is.na(coluna))
  )) |>
  print()

# Defasagens 1 a 12 das variáveis de controle
variaveis_controle <- c(
  "inflacao_mensal", "variacao_selic", "variacao_di_12m",
  "variacao_cambio", "variacao_atividade"
)

defasagens <- expand_grid(variavel = variaveis_controle, defasagem = 1:numero_defasagens) |>
  pmap(\(variavel, defasagem) {
    tibble(!!paste0(variavel, "_l", defasagem) := lag(base_mensal[[variavel]], defasagem))
  }) |>
  list_cbind()

base_mensal <- bind_cols(base_mensal, defasagens)
nomes_controles <- names(defasagens)

write_csv(base_mensal, here("dados", "tratados", "base_mensal_projecoes_locais.csv"))


# 6. Projeções locais com variável instrumental ----

# Em cada horizonte h: variação acumulada do nível de preços de t-1 a t+h (%)
# sobre a variável de juros em t (p.p.), instrumentada pelo choque, com 12
# defasagens dos controles. Erro-padrão de Newey-West com h+1 defasagens,
# porque a sobreposição dos horizontes gera autocorrelação de ordem h.
# F efetivo: com um instrumento, é o quadrado da estatística t robusta do
# instrumento no primeiro estágio
estimar_projecao_local_iv <- function(variavel_juros, instrumento, horizonte) {
  dados_horizonte <- base_mensal |>
    mutate(resposta = 100 * (lead(log_preco, horizonte) - lag(log_preco))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, nomes_controles)))

  termos_controle <- paste(nomes_controles, collapse = " + ")

  formula_iv <- as.formula(paste(
    "resposta ~", variavel_juros, "+", termos_controle,
    "|", instrumento, "+", termos_controle
  ))
  formula_primeiro_estagio <- as.formula(paste(
    variavel_juros, "~", instrumento, "+", termos_controle
  ))

  modelo_iv <- ivreg(formula_iv, data = dados_horizonte)
  modelo_primeiro_estagio <- lm(formula_primeiro_estagio, data = dados_horizonte)

  erro_padrao <- sqrt(diag(NeweyWest(modelo_iv, lag = horizonte + 1, prewhite = FALSE)))[variavel_juros]
  erro_padrao_primeiro <- sqrt(diag(NeweyWest(
    modelo_primeiro_estagio, lag = horizonte + 1, prewhite = FALSE
  )))[instrumento]

  efeito <- coef(modelo_iv)[variavel_juros]

  tibble(
    horizonte = horizonte,
    efeito = efeito,
    erro_padrao = erro_padrao,
    limite_inferior_68 = efeito - 1 * erro_padrao,
    limite_superior_68 = efeito + 1 * erro_padrao,
    limite_inferior_90 = efeito - 1.645 * erro_padrao,
    limite_superior_90 = efeito + 1.645 * erro_padrao,
    f_efetivo = (coef(modelo_primeiro_estagio)[instrumento] / erro_padrao_primeiro)^2,
    observacoes = nobs(modelo_iv)
  )
}

# Quatro especificações: regressões A e B, com o choque total (preliminar) e
# com o componente monetário puro (efeito informação separado pelo Ibovespa)
especificacoes <- tribble(
  ~regressao,                               ~versao_choque,      ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "total",             "variacao_selic",   "choque_nivel",
  "A: Selic, choque de nível",              "monetário puro",    "variacao_selic",   "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "total",             "variacao_di_12m",  "choque_trajetoria",
  "B: DI 12 meses, choque de trajetória",   "monetário puro",    "variacao_di_12m",  "choque_trajetoria_monetario"
)

respostas_preco <- especificacoes |>
  crossing(horizonte = horizontes) |>
  mutate(
    resultado = pmap(
      list(variavel_juros, instrumento, horizonte),
      estimar_projecao_local_iv
    )
  ) |>
  dplyr::select(regressao, versao_choque, resultado) |>
  unnest(resultado)

respostas_preco |>
  filter(horizonte %in% c(0, 6, 12, 24, 36, 48)) |>
  dplyr::select(regressao, versao_choque, horizonte, efeito, erro_padrao, f_efetivo) |>
  mutate(across(c(efeito, erro_padrao, f_efetivo), \(valor) round(valor, 2))) |>
  arrange(regressao, versao_choque, horizonte) |>
  print(n = Inf)

write_csv(
  respostas_preco,
  here("outputs", "tabelas", "projecoes_locais_iv_nivel_precos.csv")
)


# 7. Gráfico ----

grafico_respostas <- ggplot(respostas_preco, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.8) +
  facet_grid(regressao ~ versao_choque, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Resposta do nível de preços a uma alta de 1 p.p. nos juros",
    subtitle = "Projeções locais com variável instrumental, 2004 em diante. Faixas de 68% e 90%",
    x = "meses depois do choque", y = "% (variação acumulada do IPCA)",
    caption = "Fonte: B3, BCB, IBGE e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_respostas)

ggsave(
  here("outputs", "graficos", "projecoes_locais_iv_nivel_precos.png"),
  grafico_respostas, width = 10, height = 6.5, dpi = 300
)

sessionInfo()
