# =============================================================================
# Objetivo: coletar Selic e IPCA (Brasil, regime de metas) e testar a ordem
#           de integração das duas séries (ADF, PP e KPSS)
# Autor:    Yan Galante Maestre
# Data:     2026-11-29
# Dependências: tidyverse, rbcb, urca, here
# Fontes de dados (BCB/SGS, coleta registrada em cada base salva):
#   - 4189:  Selic acumulada no mês, anualizada base 252 (% a.a.)
#   - 13522: IPCA acumulado em 12 meses (%)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(rbcb)
library(urca)
library(here)

dir.create(here("dados", "brutos"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("dados", "tratados"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "graficos"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tabelas"), recursive = TRUE, showWarnings = FALSE)

# Julho de 1999: primeiro mês completo do regime de metas de inflação
inicio_regime_metas <- as.Date("1999-07-01")
data_coleta <- Sys.Date()


# 2. Coleta ----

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

# A API do SGS recusa consultas com mais de 10 anos entre a data inicial e a
# final; por isso a coleta é feita em janelas de 9 anos e depois empilhada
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

selic_bruta <- coletar_serie_sgs(4189, "selic_anualizada", inicio_regime_metas)
ipca_12_meses_bruto <- coletar_serie_sgs(13522, "ipca_12_meses", inicio_regime_metas)

# Base bruta salva com a data da coleta no nome; nunca sobrescreve uma coleta
# anterior, porque o BCB pode revisar as séries
arquivo_bruto <- here(
  "dados", "brutos",
  paste0("selic_ipca_sgs_coleta_", data_coleta, ".csv")
)

selic_ipca_bruto <- selic_bruta |>
  full_join(ipca_12_meses_bruto, by = "date", relationship = "one-to-one") |>
  mutate(data_coleta = data_coleta)

if (!file.exists(arquivo_bruto)) write_csv(selic_ipca_bruto, arquivo_bruto)


# 3. Tratamento ----

# Mantém só meses com as duas séries observadas (o mês mais recente pode
# ainda não ter IPCA divulgado)
selic_ipca_mensal <- selic_ipca_bruto |>
  rename(data = date) |>
  filter(!is.na(selic_anualizada), !is.na(ipca_12_meses)) |>
  arrange(data)

cat(
  "Amostra:", format(min(selic_ipca_mensal$data)), "a",
  format(max(selic_ipca_mensal$data)), "|", nrow(selic_ipca_mensal), "meses\n"
)

# Confere lacunas na sequência mensal
meses_esperados <- seq(
  min(selic_ipca_mensal$data), max(selic_ipca_mensal$data), by = "month"
)
meses_faltantes <- setdiff(meses_esperados, selic_ipca_mensal$data)
cat("Meses faltantes:", length(meses_faltantes), "\n")

write_csv(
  selic_ipca_mensal,
  here("dados", "tratados", "selic_ipca_mensal.csv")
)


# 4. Gráfico ----

selic_ipca_longo <- selic_ipca_mensal |>
  pivot_longer(
    c(selic_anualizada, ipca_12_meses),
    names_to = "serie", values_to = "taxa"
  ) |>
  mutate(
    serie = dplyr::recode(
      serie,
      selic_anualizada = "Selic (% a.a.)",
      ipca_12_meses = "IPCA acumulado em 12 meses (%)"
    )
  )

grafico_selic_ipca <- ggplot(selic_ipca_longo, aes(data, taxa, colour = serie)) +
  geom_line(linewidth = 0.7) +
  labs(
    title = "Selic e IPCA no regime de metas",
    x = NULL, y = "% ao ano", colour = NULL,
    caption = paste("Fonte: BCB/SGS (séries 4189 e 13522). Coleta:", data_coleta)
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico_selic_ipca)

ggsave(
  here("outputs", "graficos", "selic_ipca_nivel.png"),
  grafico_selic_ipca, width = 8, height = 4.5, dpi = 300
)


# 5. Testes de raiz unitária ----

# ADF e PP têm raiz unitária como hipótese nula; KPSS tem estacionariedade.
# Constante sem tendência: nenhuma das duas taxas tem tendência determinística
# plausível no regime de metas
testar_raiz_unitaria <- function(serie_temporal, nome_serie, transformacao) {
  teste_adf <- ur.df(serie_temporal, type = "drift", lags = 12, selectlags = "AIC")
  teste_pp <- ur.pp(serie_temporal, type = "Z-tau", model = "constant", lags = "long")
  teste_kpss <- ur.kpss(serie_temporal, type = "mu", lags = "long")

  tibble(
    serie = nome_serie,
    transformacao = transformacao,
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
      )
    )
}

# Testa em nível e em primeira diferença: se a série for I(1), o nível não
# rejeita a raiz unitária e a diferença rejeita
resultados_raiz_unitaria <- bind_rows(
  testar_raiz_unitaria(selic_ipca_mensal$selic_anualizada, "Selic", "nível"),
  testar_raiz_unitaria(diff(selic_ipca_mensal$selic_anualizada), "Selic", "1ª diferença"),
  testar_raiz_unitaria(selic_ipca_mensal$ipca_12_meses, "IPCA 12m", "nível"),
  testar_raiz_unitaria(diff(selic_ipca_mensal$ipca_12_meses), "IPCA 12m", "1ª diferença")
) |>
  mutate(across(c(estatistica, valor_critico_5), \(valor) round(valor, 3)))

print(resultados_raiz_unitaria, n = Inf)

write_csv(
  resultados_raiz_unitaria,
  here("outputs", "tabelas", "testes_raiz_unitaria_selic_ipca.csv")
)


# 6. Sessão ----

sessionInfo()
