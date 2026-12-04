# =============================================================================
# Objetivo: estimar a resposta do nível de preços a choques de política
#           monetária com um VAR identificado por instrumento externo
#           (proxy-SVAR), como alternativa às projeções locais
#   - Especificação A: juros = meta Selic, instrumento = choque de nível puro
#   - Especificação B: juros = DI 12 meses, instrumento = choque de trajetória
#     puro
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: tidyverse, vars, sandwich, here
# Fontes de dados: dados/tratados/base_mensal_projecoes_locais.csv (script 12)
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(vars)
library(sandwich)
library(here)

set.seed(20261203)

defasagens_var <- 12
horizonte_maximo <- 48
repeticoes_bootstrap <- 500

base_mensal <- read_csv(
  here("dados", "tratados", "base_mensal_projecoes_locais.csv"),
  show_col_types = FALSE
)


# 2. Dados do VAR ----

# VAR em nível, com variáveis em log multiplicadas por 100: a resposta do
# preço sai diretamente em % acumulada, comparável às projeções locais.
# Começa em 2003 para que, com 12 defasagens, os resíduos comecem em 2004
montar_dados_var <- function(variavel_juros, instrumento) {
  base_mensal |>
    filter(mes >= as.Date("2003-01-01")) |>
    transmute(
      mes,
      preco = 100 * log_preco,
      juros = .data[[variavel_juros]],
      cambio = 100 * log_cambio,
      atividade = 100 * log_ibc_br,
      instrumento = .data[[instrumento]]
    ) |>
    drop_na()
}

variaveis_var <- c("preco", "juros", "cambio", "atividade")


# 3. Identificação e respostas ----

# Vetor de impacto: cada resíduo regredido no resíduo dos juros, usando o
# instrumento (MQ2E com um instrumento: razão de covariâncias). Normalizado
# para uma alta de 1 p.p. nos juros no impacto
calcular_impacto <- function(residuos, instrumento) {
  covariancia_juros <- cov(instrumento, residuos[, "juros"])
  apply(residuos, 2, \(residuo) cov(instrumento, residuo) / covariancia_juros)
}

# Respostas: matrizes de médias móveis do VAR aplicadas ao vetor de impacto
calcular_respostas <- function(modelo_var, impacto) {
  matrizes_mm <- Phi(modelo_var, nstep = horizonte_maximo)
  map(0:horizonte_maximo, \(h) as.numeric(matrizes_mm[, , h + 1] %*% impacto)) |>
    do.call(what = rbind) |>
    `colnames<-`(variaveis_var)
}

estimar_proxy_svar <- function(dados_var) {
  modelo_var <- VAR(dados_var[, variaveis_var], p = defasagens_var, type = "const")
  residuos <- residuals(modelo_var)
  instrumento_alinhado <- dados_var$instrumento[-(1:defasagens_var)]

  impacto <- calcular_impacto(residuos, instrumento_alinhado)

  list(
    modelo_var = modelo_var,
    residuos = residuos,
    instrumento = instrumento_alinhado,
    respostas = calcular_respostas(modelo_var, impacto)
  )
}

# F do primeiro estágio: resíduo dos juros no instrumento, erro-padrão robusto
calcular_f_primeiro_estagio <- function(residuos, instrumento) {
  primeiro_estagio <- lm(residuos[, "juros"] ~ instrumento)
  erro_padrao <- sqrt(diag(vcovHC(primeiro_estagio, type = "HC1")))["instrumento"]
  as.numeric((coef(primeiro_estagio)["instrumento"] / erro_padrao)^2)
}


# 4. Bootstrap ----

# Bootstrap selvagem: resíduos e instrumento multiplicados pelo mesmo sinal
# aleatório (+1 ou -1) em cada mês, preservando a correlação entre eles; os
# dados são reconstruídos pelos coeficientes do VAR e tudo é reestimado
simular_respostas_bootstrap <- function(estimativa, dados_var) {
  coeficientes <- Bcoef(estimativa$modelo_var)
  numero_variaveis <- length(variaveis_var)
  dados_originais <- as.matrix(dados_var[, variaveis_var])
  numero_residuos <- nrow(estimativa$residuos)

  map(seq_len(repeticoes_bootstrap), \(repeticao) {
    sinais <- sample(c(-1, 1), numero_residuos, replace = TRUE)
    residuos_simulados <- estimativa$residuos * sinais
    instrumento_simulado <- estimativa$instrumento * sinais

    dados_simulados <- dados_originais
    for (t in (defasagens_var + 1):nrow(dados_simulados)) {
      defasagens_empilhadas <- as.numeric(t(dados_simulados[(t - 1):(t - defasagens_var), ]))
      dados_simulados[t, ] <- coeficientes %*% c(defasagens_empilhadas, 1) +
        residuos_simulados[t - defasagens_var, ]
    }

    dados_simulados <- as_tibble(dados_simulados) |>
      mutate(instrumento = c(rep(0, defasagens_var), instrumento_simulado))

    tryCatch(
      estimar_proxy_svar(dados_simulados)$respostas[, "preco"],
      error = \(erro) rep(NA_real_, horizonte_maximo + 1)
    )
  }) |>
    do.call(what = cbind)
}


# 5. Estimação ----

especificacoes <- tribble(
  ~regressao,                               ~variavel_juros,    ~instrumento,
  "A: Selic, choque de nível",              "meta_selic",       "choque_nivel_monetario",
  "B: DI 12 meses, choque de trajetória",   "di_12m",           "choque_trajetoria_monetario"
)

resultados_proxy_svar <- pmap(especificacoes, \(regressao, variavel_juros, instrumento) {
  dados_var <- montar_dados_var(variavel_juros, instrumento)
  estimativa <- estimar_proxy_svar(dados_var)
  f_primeiro_estagio <- calcular_f_primeiro_estagio(estimativa$residuos, estimativa$instrumento)

  # Estabilidade: maior raiz abaixo de 1. Perto de 1, as respostas longas são
  # persistentes e pouco precisas (VAR em nível com séries I(1))
  maior_raiz <- max(roots(estimativa$modelo_var))
  respostas_bootstrap <- simular_respostas_bootstrap(estimativa, dados_var)

  cat(
    regressao, "| F do primeiro estágio:", round(f_primeiro_estagio, 1),
    "| maior raiz do VAR:", round(maior_raiz, 3), "\n"
  )

  tibble(
    regressao = regressao,
    horizonte = 0:horizonte_maximo,
    efeito = estimativa$respostas[, "preco"],
    resposta_juros = estimativa$respostas[, "juros"],
    limite_inferior_68 = apply(respostas_bootstrap, 1, quantile, 0.16, na.rm = TRUE),
    limite_superior_68 = apply(respostas_bootstrap, 1, quantile, 0.84, na.rm = TRUE),
    limite_inferior_90 = apply(respostas_bootstrap, 1, quantile, 0.05, na.rm = TRUE),
    limite_superior_90 = apply(respostas_bootstrap, 1, quantile, 0.95, na.rm = TRUE),
    f_primeiro_estagio = f_primeiro_estagio,
    maior_raiz = maior_raiz
  )
}) |>
  list_rbind()

resultados_proxy_svar |>
  filter(horizonte %in% c(0, 6, 12, 24, 36, 48)) |>
  dplyr::select(regressao, horizonte, efeito, limite_inferior_90, limite_superior_90, resposta_juros) |>
  mutate(across(where(is.numeric), \(valor) round(valor, 2))) |>
  print(n = Inf)

write_csv(
  resultados_proxy_svar,
  here("outputs", "tabelas", "proxy_svar_nivel_precos.csv")
)


# 6. Gráfico ----

grafico_proxy_svar <- ggplot(resultados_proxy_svar, aes(horizonte, efeito)) +
  geom_ribbon(aes(ymin = limite_inferior_90, ymax = limite_superior_90), fill = "grey85") +
  geom_ribbon(aes(ymin = limite_inferior_68, ymax = limite_superior_68), fill = "grey65") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~regressao, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 48, 6)) +
  labs(
    title = "Proxy-SVAR: resposta do nível de preços a uma alta de 1 p.p. nos juros",
    subtitle = paste0(
      "VAR(12) em nível, 2004 em diante. Bandas de 68% e 90% por bootstrap selvagem (",
      repeticoes_bootstrap, " repetições)"
    ),
    x = "meses depois do choque", y = "% (nível do IPCA)",
    caption = "Fonte: B3, BCB, IBGE e Yahoo Finance (Ibovespa)"
  ) +
  theme_minimal()

print(grafico_proxy_svar)

ggsave(
  here("outputs", "graficos", "proxy_svar_nivel_precos.png"),
  grafico_proxy_svar, width = 8, height = 6.5, dpi = 300
)

sessionInfo()
