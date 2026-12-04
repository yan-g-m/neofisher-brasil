# =============================================================================
# Objetivo: testar se a alta de preços depois de choques de trajetória vem de
#           notícias que caem na mesma janela da reunião do Copom, e não da
#           política monetária (teste adicional, fora do pré-registro)
#   1. Divulgações do IBGE na janela (IPCA, IPCA-15, PIB): exclusão das
#      reuniões afetadas. O calendário da API do IBGE só cobre 2017 em diante
#   2. Notícias globais (VIX, petróleo, juros americanos): limpeza das
#      surpresas, porque essas variáveis não reagem ao Copom
#   3. Dias de notícia forte nos EUA (juro de 5 anos com variação de 10 pb ou
#      mais na janela, o que inclui as superquartas com surpresa do Fed):
#      exclusão das reuniões afetadas
#   4. Resposta dos preços monitorados (administrados), suspeitos de concentrar
#      a alta de curto prazo
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, jsonlite, rbcb, yfR, rb3, bizdays, seasonal, AER,
#               sandwich, here
# Fontes de dados:
#   - dados/tratados/fatores_surpresa_copom_decompostos.csv (script 11)
#   - dados/tratados/base_mensal_projecoes_locais.csv (script 12)
#   - dados/brutos/juros_americanos_yahoo_coleta_*.csv (script 20)
#   - IBGE, API de calendário de divulgações (v3)
#   - BCB/SGS 4449 (IPCA preços monitorados), variação mensal
#   - Yahoo Finance: VIX (^VIX) e petróleo WTI (CL=F), via yfR
# =============================================================================


# 1. Configuração ----

# Pasta de cache do rb3 (só para o calendário de dias úteis da B3)
pasta_cache_rb3 <- here::here("dados", "brutos", "rb3_cache")
options(rb3.cachedir = pasta_cache_rb3)

library(tidyverse)
library(jsonlite)
library(rbcb)
library(yfR)
library(rb3)
library(bizdays)
library(seasonal)
library(AER)
library(sandwich)
library(here)

data_coleta <- Sys.Date()
inicio_amostra_principal <- as.Date("2004-01-01")
horizontes <- 0:48
horizontes_resumo <- c(0, 3, 6, 12, 18, 24, 36)
limiar_noticia_eua_pb <- 10

# Códigos das pesquisas no calendário do IBGE. Os títulos impressos na
# seção 3 servem para conferir se cada código corresponde à pesquisa certa
pesquisas_ibge <- tribble(
  ~divulgacao, ~codigo_ibge,
  "IPCA",      9256,
  "IPCA-15",   9260,
  "PIB",       9300
)

fatores_decompostos <- read_csv(
  here("dados", "tratados", "fatores_surpresa_copom_decompostos.csv"),
  show_col_types = FALSE
) |>
  mutate(data_depois = add.bizdays(data_evento, 1, "Brazil/B3"))

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)
nomes_controles <- grep("_l[0-9]+$", names(base_mensal), value = TRUE)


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

# Calendário de divulgações de uma pesquisa do IBGE, página por página. Se a
# API falhar, devolve uma tabela vazia e avisa: os outros testes seguem
baixar_calendario_ibge <- function(divulgacao, codigo_ibge) {
  divulgacoes <- list()
  pagina <- 1

  repeat {
    url <- paste0(
      "https://servicodados.ibge.gov.br/api/v3/calendario/", codigo_ibge,
      "?qtd=100&page=", pagina
    )
    resposta <- tryCatch(fromJSON(url), error = \(erro) erro)

    if (inherits(resposta, "error")) {
      message("Calendário do IBGE (", divulgacao, "): falha na página ", pagina,
              " (", conditionMessage(resposta), ")")
      break
    }

    itens <- if (is.data.frame(resposta)) resposta else resposta$items
    if (is.null(itens) || length(itens) == 0 || nrow(itens) == 0) break

    divulgacoes[[pagina]] <- as_tibble(itens)

    total_paginas <- resposta$totalPages
    if (is.null(total_paginas) || pagina >= total_paginas) break
    pagina <- pagina + 1
  }

  if (length(divulgacoes) == 0) {
    return(tibble(divulgacao = character(), titulo = character(), data_divulgacao = as.Date(character())))
  }

  divulgacoes <- bind_rows(divulgacoes)
  coluna_data <- grep("data_divulgacao|dataDivulgacao", names(divulgacoes), value = TRUE)[1]
  coluna_titulo <- grep("^titulo$|^title$", names(divulgacoes), value = TRUE)[1]

  if (is.na(coluna_data)) {
    message("Calendário do IBGE (", divulgacao, "): coluna de data não encontrada. Colunas: ",
            paste(names(divulgacoes), collapse = ", "))
    return(tibble(divulgacao = character(), titulo = character(), data_divulgacao = as.Date(character())))
  }

  tibble(
    divulgacao = divulgacao,
    titulo = if (is.na(coluna_titulo)) NA_character_ else divulgacoes[[coluna_titulo]],
    data_divulgacao = as.Date(parse_date_time(
      divulgacoes[[coluna_data]],
      orders = c("dmY HMS", "dmY HM", "dmY", "Ymd HMS", "Ymd")
    ))
  )
}

# Separação do efeito informação pelo Ibovespa, como no script 11
separar_monetario <- function(fator, retorno_ibov) {
  if_else(!is.na(fator) & !is.na(retorno_ibov) & fator * retorno_ibov < 0, fator, 0)
}

# Resíduo de um fator na regressão sobre variáveis da janela. Eventos sem
# alguma dessas variáveis ficam com NA e saem do instrumento (zero no mês)
limpar_fator <- function(dados, fator, controles) {
  regressao_limpeza <- lm(
    as.formula(paste(fator, "~", paste(controles, collapse = " + "))),
    data = dados, na.action = na.exclude
  )

  cat(
    fator, "~", paste(controles, collapse = " + "),
    "| R2 =", round(summary(regressao_limpeza)$r.squared, 3),
    "| N =", nobs(regressao_limpeza), "\n"
  )

  as.numeric(residuals(regressao_limpeza))
}


# 3. Divulgações do IBGE na janela ----

calendario_ibge <- pmap(pesquisas_ibge, baixar_calendario_ibge) |>
  list_rbind()

write_csv(
  mutate(calendario_ibge, data_coleta = data_coleta),
  here("dados", "brutos", paste0("calendario_ibge_coleta_", data_coleta, ".csv"))
)

# Conferência: cobertura de cada pesquisa e exemplos de títulos
calendario_ibge |>
  summarise(
    divulgacoes = n(),
    primeira = min(data_divulgacao, na.rm = TRUE),
    ultima = max(data_divulgacao, na.rm = TRUE),
    exemplo_titulo = first(titulo),
    .by = divulgacao
  ) |>
  print(width = Inf)

# O IBGE divulga às 9h. O Copom anuncia depois do fechamento do dia t, então
# só uma divulgação no dia útil seguinte cai dentro da janela
divulgacoes_na_janela <- fatores_decompostos |>
  dplyr::select(data_evento, data_depois) |>
  left_join(
    calendario_ibge,
    by = c("data_depois" = "data_divulgacao"),
    relationship = "many-to-many"
  ) |>
  filter(!is.na(divulgacao)) |>
  summarise(divulgacoes_janela = paste(sort(unique(divulgacao)), collapse = " + "), .by = data_evento)

cat("\nReuniões com divulgação do IBGE na janela:", nrow(divulgacoes_na_janela), "\n")
print(count(divulgacoes_na_janela, divulgacoes_janela))

# Cobertura do calendário: reuniões anteriores à primeira divulgação baixada
# não podem ser checadas
inicio_cobertura_ibge <- if (nrow(calendario_ibge) > 0) min(calendario_ibge$data_divulgacao, na.rm = TRUE) else NA
cat(
  "Reuniões fora da cobertura do calendário (não checadas):",
  sum(is.na(inicio_cobertura_ibge) | fatores_decompostos$data_evento < inicio_cobertura_ibge), "\n\n"
)


# 4. Notícias globais na janela ----

arquivo_juros_americanos <- list.files(
  here("dados", "brutos"),
  pattern = "^juros_americanos_yahoo_coleta_.*\\.csv$",
  full.names = TRUE
) |>
  max()

juros_americanos <- read_csv(arquivo_juros_americanos, show_col_types = FALSE) |>
  dplyr::select(ticker, data = ref_date, valor = price_close)

mercados_globais_bruto <- yf_get(
  tickers = c("^VIX", "CL=F"),
  first_date = min(fatores_decompostos$data_evento) - 10,
  last_date = data_coleta
)

write_csv(
  mutate(mercados_globais_bruto, data_coleta = data_coleta),
  here("dados", "brutos", paste0("vix_petroleo_yahoo_coleta_", data_coleta, ".csv"))
)

mercados_globais <- bind_rows(
  juros_americanos,
  dplyr::select(mercados_globais_bruto, ticker, data = ref_date, valor = price_close)
) |>
  filter(!is.na(valor))

# Último valor disponível até uma data (feriados nos EUA)
buscar_ultimo_valor <- function(data_alvo, codigo) {
  disponiveis <- mercados_globais |>
    filter(ticker == codigo, data <= data_alvo) |>
    slice_max(data, n = 1, with_ties = FALSE)
  if (nrow(disponiveis) == 0) NA_real_ else disponiveis$valor
}

variacao_mercados_globais <- fatores_decompostos |>
  dplyr::select(data_evento, data_depois) |>
  mutate(
    variacao_eua_5a_pb = 100 * (map_dbl(data_depois, buscar_ultimo_valor, codigo = "^FVX") -
      map_dbl(data_evento, buscar_ultimo_valor, codigo = "^FVX")),
    variacao_eua_3m_pb = 100 * (map_dbl(data_depois, buscar_ultimo_valor, codigo = "^IRX") -
      map_dbl(data_evento, buscar_ultimo_valor, codigo = "^IRX")),
    variacao_vix = map_dbl(data_depois, buscar_ultimo_valor, codigo = "^VIX") -
      map_dbl(data_evento, buscar_ultimo_valor, codigo = "^VIX"),
    variacao_petroleo_pct = 100 * log(
      map_dbl(data_depois, buscar_ultimo_valor, codigo = "CL=F") /
        map_dbl(data_evento, buscar_ultimo_valor, codigo = "CL=F")
    ),
    noticia_forte_eua = abs(variacao_eua_5a_pb) >= limiar_noticia_eua_pb
  ) |>
  dplyr::select(-data_depois)

cat(
  "\nReuniões com notícia forte nos EUA (juro de 5 anos variando",
  limiar_noticia_eua_pb, "pb ou mais):",
  sum(variacao_mercados_globais$noticia_forte_eua, na.rm = TRUE), "\n\n"
)


# 5. Versões do instrumento ----

fatores_com_noticias <- fatores_decompostos |>
  left_join(divulgacoes_na_janela, by = "data_evento", relationship = "one-to-one") |>
  left_join(variacao_mercados_globais, by = "data_evento", relationship = "one-to-one") |>
  mutate(
    divulgacao_ibge_janela = !is.na(divulgacoes_janela)
  )

controles_globais <- c("variacao_eua_3m_pb", "variacao_eua_5a_pb", "variacao_vix", "variacao_petroleo_pct")

fatores_versoes <- fatores_com_noticias |>
  mutate(
    # 1. Sem as reuniões com divulgação do IBGE na janela
    nivel_sem_ibge = if_else(divulgacao_ibge_janela, 0, nivel_monetario_pb),
    trajetoria_sem_ibge = if_else(divulgacao_ibge_janela, 0, trajetoria_monetario_pb),
    # 2. Limpos das notícias globais
    nivel_limpo_global = separar_monetario(
      limpar_fator(fatores_com_noticias, "fator_nivel_pb", controles_globais), retorno_ibov
    ),
    trajetoria_limpo_global = separar_monetario(
      limpar_fator(fatores_com_noticias, "fator_trajetoria_pb", controles_globais), retorno_ibov
    ),
    # 3. Sem as reuniões com notícia forte nos EUA
    nivel_sem_noticia_eua = if_else(coalesce(noticia_forte_eua, FALSE), 0, nivel_monetario_pb),
    trajetoria_sem_noticia_eua = if_else(coalesce(noticia_forte_eua, FALSE), 0, trajetoria_monetario_pb),
    # 4. Tudo junto: limpos das notícias globais, sem divulgações do IBGE nem
    # notícia forte nos EUA
    trajetoria_tudo = if_else(
      divulgacao_ibge_janela | coalesce(noticia_forte_eua, FALSE), 0,
      separar_monetario(
        limpar_fator(fatores_com_noticias, "fator_trajetoria_pb", controles_globais),
        retorno_ibov
      )
    )
  )

write_csv(fatores_versoes, here("dados", "tratados", "fatores_surpresa_noticias_janela.csv"))

choques_versoes_mensais <- fatores_versoes |>
  mutate(mes = floor_date(data_evento, "month")) |>
  summarise(
    across(
      c(starts_with("nivel_sem"), starts_with("nivel_limpo"),
        starts_with("trajetoria_sem"), starts_with("trajetoria_limpo"), trajetoria_tudo),
      \(fator) sum(fator, na.rm = TRUE) / 100
    ),
    .by = mes
  ) |>
  rename_with(\(nome) paste0("choque_", nome), -mes)


# 6. Preços monitorados ----

# X-13 sem transformação logarítmica (há variações negativas); o índice de
# preços em log é a soma acumulada das variações dessazonalizadas
precos_monitorados <- coletar_serie_sgs(4449, "variacao_mensal", as.Date("1999-07-01")) |>
  arrange(date)

write_csv(
  mutate(precos_monitorados, data_coleta = data_coleta),
  here("dados", "brutos", paste0("ipca_monitorados_coleta_", data_coleta, ".csv"))
)

serie_monitorados <- ts(
  precos_monitorados$variacao_mensal,
  start = c(year(min(precos_monitorados$date)), month(min(precos_monitorados$date))),
  frequency = 12
)

log_preco_monitorados <- tibble(
  mes = floor_date(precos_monitorados$date, "month"),
  log_preco_monitorados = cumsum(log(
    1 + as.numeric(final(seas(serie_monitorados, transform.function = "none"))) / 100
  ))
)


# 7. Projeções locais ----

base_testes <- base_mensal |>
  left_join(choques_versoes_mensais, by = "mes", relationship = "one-to-one") |>
  left_join(log_preco_monitorados, by = "mes", relationship = "one-to-one") |>
  mutate(across(starts_with("choque_"), \(choque) replace_na(choque, 0))) |>
  arrange(mes)

estimar_projecao_local_iv <- function(variavel_preco, variavel_juros, instrumento, horizonte) {
  dados_horizonte <- base_testes |>
    mutate(resposta = 100 * (lead(.data[[variavel_preco]], horizonte) - lag(.data[[variavel_preco]]))) |>
    filter(mes >= inicio_amostra_principal) |>
    drop_na(resposta, all_of(c(variavel_juros, instrumento, nomes_controles)))

  termos_controle <- paste(nomes_controles, collapse = " + ")

  modelo_iv <- ivreg(
    as.formula(paste(
      "resposta ~", variavel_juros, "+", termos_controle, "|", instrumento, "+", termos_controle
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
    limite_inferior_90 = efeito - 1.645 * erro_padrao,
    limite_superior_90 = efeito + 1.645 * erro_padrao,
    f_efetivo = (coef(modelo_primeiro_estagio)[instrumento] / erro_padrao_primeiro)^2
  )
}

especificacoes <- tribble(
  ~regressao,       ~teste,                                   ~variavel_preco,          ~variavel_juros,    ~instrumento,
  "B: trajetória",  "0. Principal",                           "log_preco",              "variacao_di_12m",  "choque_trajetoria_monetario",
  "B: trajetória",  "1. Sem divulgações do IBGE na janela",   "log_preco",              "variacao_di_12m",  "choque_trajetoria_sem_ibge",
  "B: trajetória",  "2. Limpo de notícias globais",           "log_preco",              "variacao_di_12m",  "choque_trajetoria_limpo_global",
  "B: trajetória",  "3. Sem notícia forte nos EUA",           "log_preco",              "variacao_di_12m",  "choque_trajetoria_sem_noticia_eua",
  "B: trajetória",  "4. Todas as limpezas juntas",            "log_preco",              "variacao_di_12m",  "choque_trajetoria_tudo",
  "B: trajetória",  "5. Resposta: preços monitorados",        "log_preco_monitorados",  "variacao_di_12m",  "choque_trajetoria_monetario",
  "A: nível",       "0. Principal",                           "log_preco",              "variacao_selic",   "choque_nivel_monetario",
  "A: nível",       "1. Sem divulgações do IBGE na janela",   "log_preco",              "variacao_selic",   "choque_nivel_sem_ibge",
  "A: nível",       "2. Limpo de notícias globais",           "log_preco",              "variacao_selic",   "choque_nivel_limpo_global",
  "A: nível",       "3. Sem notícia forte nos EUA",           "log_preco",              "variacao_selic",   "choque_nivel_sem_noticia_eua",
  "A: nível",       "5. Resposta: preços monitorados",        "log_preco_monitorados",  "variacao_selic",   "choque_nivel_monetario"
)

respostas_noticias <- expand_grid(especificacoes, horizonte = horizontes) |>
  mutate(resultado = pmap(
    list(variavel_preco, variavel_juros, instrumento, horizonte),
    estimar_projecao_local_iv
  )) |>
  dplyr::select(regressao, teste, resultado) |>
  unnest(resultado)

respostas_noticias |>
  filter(horizonte %in% horizontes_resumo) |>
  mutate(estatistica_t = efeito / erro_padrao) |>
  dplyr::select(regressao, teste, horizonte, efeito, estatistica_t, f_efetivo) |>
  mutate(across(c(efeito, estatistica_t, f_efetivo), \(valor) round(valor, 2))) |>
  arrange(regressao, teste, horizonte) |>
  print(n = Inf)

write_csv(
  respostas_noticias,
  here("outputs", "tabelas", "contaminacao_noticias_na_janela.csv")
)


# 8. Gráfico ----

grafico_noticias <- respostas_noticias |>
  filter(regressao == "B: trajetória") |>
  ggplot(aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.7) +
  facet_wrap(~teste, ncol = 4, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(
    title = "Choque de trajetória: a alta de preços vem de notícias na mesma janela?",
    subtitle = "Resposta a uma alta de 1 p.p. na DI de 12 meses, choque monetário puro, 2004 em diante. Faixa de 90%",
    x = "meses depois do choque", y = "% (variação acumulada do índice de preços)",
    caption = "Fonte: B3, BCB (SGS e Focus), IBGE e Yahoo Finance"
  ) +
  theme_minimal()

print(grafico_noticias)

ggsave(
  here("outputs", "graficos", "contaminacao_noticias_na_janela.png"),
  grafico_noticias, width = 13, height = 7, dpi = 300
)

sessionInfo()
