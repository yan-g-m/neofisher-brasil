# =============================================================================
# Objetivo: substituir o IPCA acumulado em 12 meses pelo IPCA mensal
#           dessazonalizado e anualizado, e repetir a bateria de testes de
#           raiz unitária (ADF, PP, KPSS, Zivot-Andrews) e de outliers
# Autor:    Yan Galante Maestre
# Data:     2026-11-29
# Dependências: tidyverse, rbcb, urca, tsoutliers, seasonal, here
# Fontes de dados (BCB/SGS, coleta registrada na base salva):
#   - 433: IPCA, variação mensal (%)
#   - Selic: dados/tratados/selic_ipca_mensal.csv (script 01)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(urca)
library(tsoutliers)
library(seasonal)
library(here)

inicio_regime_metas <- as.Date("1999-07-01")
data_coleta <- Sys.Date()


# 2. Coleta do IPCA mensal ----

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

ipca_mensal_bruto <- coletar_serie_sgs(433, "ipca_mensal", inicio_regime_metas) |>
  mutate(data_coleta = data_coleta)

arquivo_bruto <- here(
  "dados", "brutos",
  paste0("ipca_mensal_sgs_coleta_", data_coleta, ".csv")
)
if (!file.exists(arquivo_bruto)) write_csv(ipca_mensal_bruto, arquivo_bruto)


# 3. Dessazonalização e anualização ----

ipca_mensal <- ipca_mensal_bruto |>
  rename(data = date) |>
  filter(!is.na(ipca_mensal)) |>
  arrange(data)

ipca_mensal_ts <- ts(
  ipca_mensal$ipca_mensal,
  start = c(year(min(ipca_mensal$data)), month(min(ipca_mensal$data))),
  frequency = 12
)

# X-13ARIMA-SEATS sem transformação logarítmica: a variação mensal assume
# valores negativos (deflação), o que impede o modelo multiplicativo
modelo_x13_ipca <- seas(ipca_mensal_ts, transform.function = "none")

# Anualiza a variação mensal dessazonalizada: ((1 + m/100)^12 - 1) * 100
ipca_mensal_dessaz <- ipca_mensal |>
  mutate(
    ipca_mensal_dessazonalizado = as.numeric(final(modelo_x13_ipca)),
    ipca_anualizado_dessaz = ((1 + ipca_mensal_dessazonalizado / 100)^12 - 1) * 100
  )

# Junta com a Selic tratada no script 01
selic_mensal <- read_csv(
  here("dados", "tratados", "selic_ipca_mensal.csv"),
  show_col_types = FALSE
) |>
  dplyr::select(data, selic_anualizada)

selic_ipca_dessaz <- selic_mensal |>
  inner_join(
    dplyr::select(ipca_mensal_dessaz, data, ipca_anualizado_dessaz),
    by = "data", relationship = "one-to-one"
  )

cat(
  "Amostra:", format(min(selic_ipca_dessaz$data)), "a",
  format(max(selic_ipca_dessaz$data)), "|", nrow(selic_ipca_dessaz), "meses\n"
)

write_csv(
  selic_ipca_dessaz,
  here("dados", "tratados", "selic_ipca_mensal_dessaz.csv")
)


# 4. Gráfico ----

grafico_selic_ipca_dessaz <- selic_ipca_dessaz |>
  pivot_longer(
    c(selic_anualizada, ipca_anualizado_dessaz),
    names_to = "serie", values_to = "taxa"
  ) |>
  mutate(
    serie = dplyr::recode(
      serie,
      selic_anualizada = "Selic (% a.a.)",
      ipca_anualizado_dessaz = "IPCA mensal dessazonalizado, anualizado (%)"
    )
  ) |>
  ggplot(aes(data, taxa, colour = serie)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Selic e IPCA mensal dessazonalizado no regime de metas",
    x = NULL, y = "% ao ano", colour = NULL,
    caption = paste("Fonte: BCB/SGS (séries 4189 e 433). Coleta:", data_coleta)
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_selic_ipca_dessaz)

ggsave(
  here("outputs", "graficos", "selic_ipca_mensal_dessaz.png"),
  grafico_selic_ipca_dessaz, width = 8, height = 4.5, dpi = 300
)


# 5. Outliers no IPCA dessazonalizado ----

ipca_anualizado_ts <- ts(
  selic_ipca_dessaz$ipca_anualizado_dessaz,
  start = c(year(min(selic_ipca_dessaz$data)), month(min(selic_ipca_dessaz$data))),
  frequency = 12
)

modelo_outliers_ipca <- tso(ipca_anualizado_ts, types = c("AO", "LS", "TC"))

outliers_ipca_dessaz <- modelo_outliers_ipca$outliers |>
  as_tibble() |>
  transmute(
    data = selic_ipca_dessaz$data[ind],
    tipo = as.character(type),
    efeito_estimado = round(coefhat, 2),
    estatistica_t = round(tstat, 2)
  )

print(outliers_ipca_dessaz, n = Inf)

write_csv(
  outliers_ipca_dessaz,
  here("outputs", "tabelas", "outliers_ipca_mensal_dessaz.csv")
)

# Versão corrigida só dos outliers aditivos, pelo mesmo motivo do script 02:
# mudanças de nível são quebras e devem continuar na série testada
ipca_anualizado_sem_ao <- tso(ipca_anualizado_ts, types = "AO")$yadj


# 6. Testes de raiz unitária ----

testar_raiz_unitaria <- function(serie_temporal, versao) {
  teste_adf <- ur.df(serie_temporal, type = "drift", lags = 12, selectlags = "AIC")
  teste_pp <- ur.pp(serie_temporal, type = "Z-tau", model = "constant", lags = "long")
  teste_kpss <- ur.kpss(serie_temporal, type = "mu", lags = "long")

  tibble(
    versao = versao,
    teste = c("ADF", "PP", "KPSS"),
    hipotese_nula = c("raiz unitária", "raiz unitária", "estacionária"),
    estatistica = c(
      teste_adf@teststat[1, "tau2"],
      teste_pp@teststat,
      teste_kpss@teststat
    ),
    valor_critico_5 = c(
      teste_adf@cval["tau2", "5pct"],
      teste_pp@cval[1, "5pct"],
      teste_kpss@cval[1, "5pct"]
    )
  ) |>
    mutate(
      rejeita_h0_5 = if_else(
        teste == "KPSS",
        estatistica > valor_critico_5,
        estatistica < valor_critico_5
      ),
      across(c(estatistica, valor_critico_5), \(valor) round(valor, 3))
    )
}

resultados_raiz_unitaria_ipca <- bind_rows(
  testar_raiz_unitaria(as.numeric(ipca_anualizado_ts), "nível"),
  testar_raiz_unitaria(as.numeric(ipca_anualizado_sem_ao), "nível sem outliers aditivos"),
  testar_raiz_unitaria(diff(as.numeric(ipca_anualizado_ts)), "1ª diferença")
)

print(resultados_raiz_unitaria_ipca, n = Inf)

write_csv(
  resultados_raiz_unitaria_ipca,
  here("outputs", "tabelas", "raiz_unitaria_ipca_mensal_dessaz.csv")
)


# 7. Zivot-Andrews ----

testar_zivot_andrews <- function(serie, versao, defasagens) {
  teste_za <- ur.za(as.numeric(serie), model = "intercept", lag = defasagens)

  tibble(
    versao = versao,
    defasagens = defasagens,
    estatistica = round(teste_za@teststat, 3),
    valor_critico_5 = teste_za@cval[2],
    rejeita_raiz_unitaria_5 = teste_za@teststat < teste_za@cval[2],
    data_quebra = selic_ipca_dessaz$data[teste_za@bpoint]
  )
}

versoes_ipca <- tibble(
  serie = list(ipca_anualizado_ts, ipca_anualizado_sem_ao),
  versao = c("original", "sem outliers aditivos")
)

resultados_zivot_andrews_ipca <- expand_grid(versoes_ipca, defasagens = c(3, 6, 12)) |>
  pmap(\(serie, versao, defasagens) testar_zivot_andrews(serie, versao, defasagens)) |>
  list_rbind()

print(resultados_zivot_andrews_ipca, n = Inf)

write_csv(
  resultados_zivot_andrews_ipca,
  here("outputs", "tabelas", "zivot_andrews_ipca_mensal_dessaz.csv")
)


# 8. Sessão ----

sessionInfo()
