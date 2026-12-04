# =============================================================================
# Objetivo: rodar todos os scripts do projeto na ordem, cada um numa sessão
#           de R nova, para que pacotes e objetos de um não interfiram no outro
# Autor:    Yan Galante Maestre
# Data:     2026-12-03
# Dependências: here
# Fontes de dados: as de cada script
# =============================================================================


# 1. Configuração ----

library(here)

# Checagens de cobertura da B3: não geram bases usadas depois. O script 06
# não é opcional: ele baixa os comunicados do Copom que o 07 lê
incluir_checagens_opcionais <- FALSE

# Para retomar depois de uma falha, sem refazer os anteriores: ponha aqui o
# número do script em que a execução parou (por exemplo, 7)
comecar_em <- 1
scripts_opcionais <- c(
  "04_checagem_cobertura_di1.R",
  "05_checagem_cobertura_curva_pre.R"
)

for (pasta in c(
  here("dados", "brutos"), here("dados", "tratados"),
  here("outputs", "tabelas"), here("outputs", "graficos")
)) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
}


# 2. Execução ----

scripts_projeto <- list.files(here("scripts"), pattern = "^[0-9]{2}_.*\\.R$")
scripts_projeto <- setdiff(scripts_projeto, "00_executar_tudo.R")

if (!incluir_checagens_opcionais) {
  scripts_projeto <- setdiff(scripts_projeto, scripts_opcionais)
}

scripts_projeto <- scripts_projeto[as.integer(substr(scripts_projeto, 1, 2)) >= comecar_em]

executavel_rscript <- file.path(R.home("bin"), "Rscript")

for (script in scripts_projeto) {
  cat("\n==== Rodando", script, "====\n")

  codigo_saida <- system2(
    executavel_rscript,
    args = shQuote(here("scripts", script))
  )

  # Para na primeira falha, porque os scripts seguintes dependem das bases
  if (codigo_saida != 0) {
    stop("O script ", script, " terminou com erro (código ", codigo_saida, ").")
  }
}

cat("\nTodos os scripts rodaram sem erro.\n")
