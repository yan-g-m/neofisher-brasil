# =============================================================================
# Objetivo: baixar a lista de comunicados do Copom pela API do BCB, salvar a
#           resposta bruta e inspecionar sua estrutura. Etapa 1 de 2: a etapa 2
#           extrai as datas das reuniões depois de conhecidos os nomes dos campos
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, jsonlite, here
# Fontes de dados: BCB, API de documentos do Copom (comunicados)
#   https://www.bcb.gov.br/api/servico/sitebcb/copom/comunicados
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(jsonlite)
library(here)

data_coleta <- Sys.Date()


# 2. Download da resposta bruta ----

# quantidade = 1000 pede todos os comunicados de uma vez (há menos de 300
# reuniões desde 1998)
url_comunicados_copom <- paste0(
  "https://www.bcb.gov.br/api/servico/sitebcb/copom/comunicados",
  "?quantidade=1000"
)

# A resposta é salva como veio, com a data da coleta no nome, antes de qualquer
# tratamento
arquivo_bruto_comunicados <- here(
  "dados", "brutos",
  paste0("copom_comunicados_api_coleta_", data_coleta, ".json")
)

if (!file.exists(arquivo_bruto_comunicados)) {
  download.file(url_comunicados_copom, arquivo_bruto_comunicados, mode = "wb")
}


# 3. Leitura e inspeção ----

comunicados_copom_bruto <- fromJSON(arquivo_bruto_comunicados)

# Estrutura geral: quais objetos vieram no primeiro nível da resposta
str(comunicados_copom_bruto, max.level = 1)

# Se houver uma tabela dentro da resposta, mostra suas colunas e as
# primeiras e últimas linhas
tabelas_na_resposta <- keep(comunicados_copom_bruto, is.data.frame)

walk2(
  tabelas_na_resposta, names(tabelas_na_resposta),
  \(tabela, nome) {
    cat("\n--- Objeto:", nome, "|", nrow(tabela), "linhas ---\n")
    glimpse(tabela)
    print(head(tabela, 3))
    print(tail(tabela, 3))
  }
)
