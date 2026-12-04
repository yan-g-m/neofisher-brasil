---
output:
  pdf_document: default
  html_document: default
---
# Juros altos elevam a inflação? Um teste da hipótese neofisheriana para o Brasil

Yan Galante Maestre · dezembro de 2026

## A pergunta

A visão convencional diz que o banco central sobe os juros para derrubar a inflação. A hipótese neofisheriana diz o contrário: se a alta de juros for persistente e crível, a inflação acaba **subindo**, porque no longo prazo o juro real volta ao seu nível de equilíbrio e a inflação esperada se ajusta aos juros nominais (equação de Fisher).

Este repositório testa essa hipótese com dados do Brasil de 2004 a 2026, usando as surpresas das decisões do Copom medidas na curva de juros futuros.

## A resposta curta

**Não há evidência do efeito neofisheriano no Brasil.** Nenhuma especificação mostra alta persistente da inflação ou das expectativas de inflação de longo prazo depois de um aperto monetário.

Há, porém, uma **alta de preços no primeiro ano** depois de surpresas sobre a trajetória futura dos juros. A estimativa do nível de preços sobe nos primeiros meses e fica estável depois de dois anos, sem tendência de alta; a partir de 18 meses ela não é estatisticamente diferente de zero. A alta aparece nos preços administrados e não nos preços livres. Ela também aparece nas reuniões em que o real se desvalorizou no mesmo dia; no grupo restante, o instrumento é fraco demais para concluir. Este trabalho não identifica a causa dessa alta.

## Principais resultados

| Resultado | Estimativa | Robustez |
|---|---|---|
| Choque de trajetória: nível de preços aos 6 meses | +0,8% por 1 p.p. de alta na DI de 12 meses (t = 2,8) | Instrumento forte (F efetivo de 24 a 26). Intervalo de Anderson-Rubin a 90%: +0,35% a +1,3%. Não significativo a partir de 18 meses; a estimativa fica estável depois de dois anos |
| Choque de trajetória: expectativa de inflação para 12 meses | +0,43 p.p. aos 12 meses (t = 1,9); não significativo depois de 24 meses | Teste adicional, definido depois dos primeiros resultados |
| Choque de trajetória: preços monitorados | +0,67% no mês do choque (t = 2,4) e +2,2% aos 6 meses (t = 2,6); não significativo aos 12 meses | Nos preços livres, a alta não é significativa (t = 0,65 aos 6 meses) |
| Choque de trajetória: separação pelo câmbio | 59% das surpresas (83% da variância) vieram com o real se desvalorizando; nesse grupo, +0,86% aos 6 meses (t = 3,4) | No outro grupo, instrumento fraco (F < 2): sem conclusão. Divisão descritiva, não identifica causa |
| Choque de nível: nível de preços no longo prazo | Negativo, não significativo | Instrumento fraco (F de 10 a 14). Anderson-Rubin limita um efeito positivo a no máximo +1,7% a +2,9% |
| Choque de nível: expectativas de inflação de longo prazo (Focus, t+3) | Caem, também medidas como desvio da meta | Sinal robusto; magnitude não confiável pelo instrumento fraco |

![Resposta do nível de preços](outputs/graficos/projecoes_locais_iv_nivel_precos.png)

## Método

1. **Surpresas do Copom.** Variação da curva de juros prefixada da B3 (curva PRE) entre o fechamento do dia da decisão e o do dia útil seguinte, nos prazos de 1, 3, 6, 12 e 24 meses. A amostra começa em 2004, depois de um diagnóstico de variância que mostra que antes disso o ruído diário domina as surpresas.
2. **Dois fatores.** Componentes principais rotacionados: um fator de **nível** (a surpresa na decisão do dia) e um de **trajetória** (a notícia sobre os juros futuros, que não move a taxa de 1 mês).
3. **Efeito informação.** Uma surpresa conta como choque monetário quando juros e Ibovespa andam em sentidos opostos no mesmo dia. Quando andam juntos, a regra trata a surpresa como informação do Copom sobre a economia, e ela sai da medida.
4. **Estimação.** Projeções locais com variável instrumental, mensais, de 0 a 48 meses. A surpresa instrumenta a variação dos juros. Há 12 defasagens de inflação, Selic, DI, câmbio e atividade como controles, e erros-padrão de Newey-West.
5. **Inferência robusta.** F efetivo comparado ao valor crítico de Montiel Olea-Pflueger, intervalos de Anderson-Rubin e forma reduzida.

As principais escolhas de robustez foram fixadas antes dos resultados, e os desvios estão documentados. Os testes dos scripts 21 a 23 foram definidos depois dos primeiros resultados e são tratados como adicionais.

## Robustez

O resultado do choque de trajetória se mantém com:
- os anos de ruído alto excluídos;
- a amostra a partir de 2009;
- a resposta medida a partir do mês do choque;
- surpresas limpas dos juros americanos e das expectativas do Focus da véspera;
- 6 e 18 defasagens;
- defasagens do próprio choque como controle;
- um VAR com instrumento externo (proxy-SVAR);
- exclusão das reuniões com divulgação do IBGE na janela (calendário disponível só a partir de 2017) ou com notícia forte nos EUA, e limpeza por VIX e petróleo.

A queda de longo prazo depois do choque de nível é frágil: some quando a surpresa é medida pelo Focus. Numa aproximação (não uma réplica exata) do teste de cointegração de Marques e Carvalho (2022), a associação positiva entre juros e inflação aparece nas amostras que começam em 1994 ou 1999 e desaparece na amostra a partir de 2004.

## Limitações

- **O choque permanente e crível da teoria nunca aconteceu.** Os choques de trajetória duram cerca de três anos. O teste não encontra o efeito para choques persistentes; não diz nada sobre choques permanentes.
- **A janela é de um dia, e não intradiária.** Notícias fiscais divulgadas no mesmo dia se misturam à decisão do Copom.
- **A regra da bolsa embute uma premissa convencional.** Ela supõe que um aperto derruba a bolsa no dia. A limpeza pelo Focus, que não usa essa premissa, dá o mesmo resultado.
- **O instrumento do choque de nível é fraco.** Para ele, só o sinal é interpretável.

## Como reproduzir

Testado com R 4.6 e RStudio. Os dados são baixados das APIs públicas do BCB (SGS e Focus), da B3 (via `rb3`) e do Yahoo Finance (via `yfR`).

```r
# 1. Abra o arquivo .Rproj no RStudio
# 2. Instale o renv e as versões exatas dos pacotes
install.packages("renv")
renv::restore()
# 3. Rode todos os scripts em ordem
source("scripts/00_executar_tudo.R")
```

O primeiro download das curvas da B3 pode levar cerca de 30 minutos. Depois disso, elas ficam em cache. As séries oficiais são revisadas, por isso cada base salva registra a data da coleta, e resultados obtidos em outra data podem diferir levemente.

### Ordem dos scripts

| Etapa | Scripts | O que fazem |
|---|---|---|
| Diagnóstico inicial | 01 a 03 | Raiz unitária, outliers e IPCA dessazonalizado |
| Checagens de dados | 04 e 05 | Cobertura histórica da curva da B3 (opcionais) |
| Surpresas | 06 a 11 | Comunicados do Copom, datas validadas, surpresas por prazo, diagnóstico de variância, fatores e efeito informação |
| Estimação principal | 12 | Projeções locais com variável instrumental |
| Robustez | 13 a 21 | Robustez pré-registrada, expectativas, Marques e Carvalho, núcleos, proxy-SVAR, surpresa pelo Focus, testes pendentes e câmbio |
| Auditoria | 22 e 23 | Forma reduzida, Anderson-Rubin, autocorrelação dos choques e contaminação por notícias na janela |

### Estrutura

```
dados/brutos/      dados como baixados, nunca editados
dados/tratados/    bases intermediárias, incluindo a série de surpresas do Copom
scripts/           scripts numerados na ordem de execução
outputs/tabelas/   resultados em CSV
outputs/graficos/  figuras
```

A série de surpresas do Copom (`dados/tratados/fatores_surpresa_copom_decompostos.csv`) pode ser reutilizada: nível e trajetória, total e monetária pura, por reunião, de 2004 a 2026.

## Referências principais

- Gürkaynak, R., Sack, B. e Swanson, E. (2005). Do actions speak louder than words? *International Journal of Central Banking*.
- Jarociński, M. e Karadi, P. (2020). Deconstructing monetary policy surprises: the role of information shocks. *American Economic Journal: Macroeconomics*.
- Jordà, Ò. (2005). Estimation and inference of impulse responses by local projections. *American Economic Review*.
- Marques, A. e Carvalho, A. (2022). *Quarterly Review of Economics and Finance*, 86.
- Mertens, K. e Ravn, M. (2013). The dynamic effects of personal and corporate income tax changes in the United States. *American Economic Review*.
- Montiel Olea, J. L. e Pflueger, C. (2013). A robust test for weak instruments. *Journal of Business & Economic Statistics*.
- Bocola, L., Dovis, A., Jørgensen, K. e Kirpalani, R. Monetary policy without an anchor. *ECB Working Paper* 3218.

## Licença

O código está sob licença MIT. Os dados de origem pertencem às respectivas fontes (BCB, B3, IBGE e Yahoo Finance) e seguem os termos de uso de cada uma.

