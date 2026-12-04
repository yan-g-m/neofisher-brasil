# =============================================================================
# Objetivo: extrair as datas das reuniões do Copom (etapa 2 de 2) e validar que
#           o campo dataReferencia da API é o dia da decisão, cruzando com as
#           mudanças da meta Selic diária
# Autor:    Yan Galante Maestre
# Data:     2026-12-02
# Dependências: tidyverse, jsonlite, rbcb, here
# Fontes de dados:
#   - BCB, API de comunicados do Copom (arquivo bruto salvo pelo script 06)
#   - BCB/SGS 432: meta Selic definida pelo Copom (% a.a.), diária
# =============================================================================


# 1. Configuração ----

library(tidyverse)
library(jsonlite)
library(rbcb)
library(here)

data_coleta <- Sys.Date()


# 2. Datas das reuniões ----

# Usa o arquivo bruto mais recente salvo pelo script 06
arquivo_bruto_comunicados <- list.files(
  here("dados", "brutos"),
  pattern = "^copom_comunicados_api_coleta_.*\\.json$",
  full.names = TRUE
) |>
  max()

# Correção da 94ª reunião: a API registra 18/03/2004, mas a decisão saiu em
# 17/03/2004 (documentos do BCB sobre a segunda sessão da reunião e notícia
# do BC de 17/03/2004)
# A 76ª reunião (14/10/2002) foi extraordinária
reunioes_copom <- fromJSON(arquivo_bruto_comunicados)$conteudo |>
  as_tibble() |>
  transmute(
    numero_reuniao = nro_reuniao,
    data_reuniao = as.Date(dataReferencia),
    titulo_comunicado = titulo
  ) |>
  mutate(
    data_reuniao = if_else(
      numero_reuniao == 94, as.Date("2004-03-17"), data_reuniao
    ),
    tipo_evento = if_else(
      numero_reuniao == 76, "reunião extraordinária", "reunião ordinária"
    ),
    dia_semana = wday(data_reuniao, label = TRUE, abbr = FALSE)
  ) |>
  arrange(data_reuniao)

# Confere se há reuniões repetidas ou faltando na sequência numérica
reunioes_faltando <- setdiff(
  seq(min(reunioes_copom$numero_reuniao), max(reunioes_copom$numero_reuniao)),
  reunioes_copom$numero_reuniao
)

cat(
  "Reuniões:", nrow(reunioes_copom),
  "| números repetidos:", sum(duplicated(reunioes_copom$numero_reuniao)),
  "| números faltando:", length(reunioes_faltando), "\n"
)

# Distribuição dos dias da semana: decisões costumam sair às quartas-feiras
print(count(reunioes_copom, dia_semana))


# 3. Meta Selic diária ----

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

meta_selic_diaria <- coletar_serie_sgs(
  432, "meta_selic", min(reunioes_copom$data_reuniao) - 30
) |>
  rename(data = date) |>
  arrange(data)

write_csv(
  mutate(meta_selic_diaria, data_coleta = data_coleta),
  here("dados", "brutos", paste0("meta_selic_sgs432_coleta_", data_coleta, ".csv"))
)

# Dias em que a meta passou a valer com um valor diferente do dia anterior
mudancas_meta_selic <- meta_selic_diaria |>
  mutate(meta_anterior = lag(meta_selic)) |>
  filter(!is.na(meta_anterior), meta_selic != meta_anterior) |>
  dplyr::select(data_vigencia = data, meta_anterior, meta_nova = meta_selic)


# 4. Validação cruzada ----

# Para cada mudança da meta, procura a reunião mais recente antes da vigência
# e mede a distância em dias corridos. Até 5 dias: cobre fim de semana e
# feriados prolongados (caso de abril de 2011)
validacao_datas <- mudancas_meta_selic |>
  mutate(
    data_reuniao = map(
      data_vigencia,
      \(vigencia) max(reunioes_copom$data_reuniao[reunioes_copom$data_reuniao < vigencia])
    ) |>
      list_c(),
    dias_ate_vigencia = as.numeric(data_vigencia - data_reuniao),
    data_compativel = between(dias_ate_vigencia, 1, 5)
  ) |>
  left_join(
    dplyr::select(reunioes_copom, data_reuniao, numero_reuniao),
    by = "data_reuniao", relationship = "many-to-one"
  )

cat(
  "\nMudanças da meta:", nrow(validacao_datas),
  "| compatíveis com dataReferencia = dia da decisão:",
  sum(validacao_datas$data_compativel), "\n"
)

# Casos que não se encaixam: precisam ser examinados um a um
validacao_datas |>
  filter(!data_compativel) |>
  print(n = Inf)


# 5. Base tratada de eventos de política monetária ----

# Uso do viés de redução em 07/07/2000, vigente em 10/07/2000 (notas da 49ª
# reunião do Copom). Fica marcado como evento especial: o horário do anúncio
# não é conhecido, então a janela de um dia pode não isolar a decisão
uso_vies_2000 <- tibble(
  numero_reuniao = NA_integer_,
  data_reuniao = as.Date("2000-07-07"),
  titulo_comunicado = "Uso do viés de redução da 48ª reunião: meta de 17,5% para 17% a.a.",
  tipo_evento = "uso do viés",
  dia_semana = wday(as.Date("2000-07-07"), label = TRUE, abbr = FALSE)
)

# A especificação principal usa só reuniões ordinárias; os eventos especiais
# entram como robustez
eventos_politica_monetaria <- bind_rows(reunioes_copom, uso_vies_2000) |>
  arrange(data_reuniao) |>
  rename(data_evento = data_reuniao) |>
  mutate(evento_principal = tipo_evento == "reunião ordinária")

print(count(eventos_politica_monetaria, tipo_evento))

write_csv(
  mutate(eventos_politica_monetaria, data_coleta_api = data_coleta),
  here("dados", "tratados", "eventos_politica_monetaria.csv")
)
