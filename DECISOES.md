# Decisões e anotações do trabalho

Todas as threads devem ler este arquivo antes de começar e registrar aqui as novas decisões.

## Análise exploratória

- Na análise exploratória, apenas explorar os dados com gráficos, sem ajustar ou comparar modelos.
- `tmax` e `rh` têm correlação linear (negativa); `rh` e `precip` também são correlacionadas.
  Em princípio, nenhuma delas é descartada como variável regressora.

## Precipitação (13/12/2026)

- `precip` volta a ser candidata a variável regressora (o plano anterior a deixava fora dos modelos).
- Os dados faltantes de `precip` serão trocados pela média das semanas observadas do mesmo mês nos outros anos.
  - São 77 semanas em 834 (9,2%), das quais 63 têm `clima_preenchido = 1`.
  - Limitação a citar: o valor é imputado, não observado, e reduz a variabilidade de `precip`.

## Gráfico da série temporal (13/12/2026)

- O gráfico 1 e a matriz de dispersão mostram o número de casos nas duas escalas: original e ln(casos + 1) (há semanas sem casos).
- Gráficos novos: boxplots por mês e autocorrelação de ln(casos + 1).
- A troca dos NA de `precip` já está feita em `analise_exploratoria.R`.

## Modelos de regressão (13/12/2026)

- Script: `regressao_dengue.R`. Amostra: 782 semanas (02/01/2011 a 21/12/2025).
- Binomial negativa (NB2), ligação log; Poisson só como contraste.
- Covariáveis: `tmax`, `rh5 = rh/5`, `pr = ln(1 + precip)`, harmônicos k = 1, 2 e `ylag = ln(1 + casos da semana anterior)`.
- Seleção backward por razão de verossimilhanças nas variáveis de clima (PS = 0,15); harmônicos testados em bloco.
- Modelo selecionado G: harmônicos + `ylag` + `tmax` (saem `rh5` e `pr`).
- Diagnóstico de resíduos ainda não foi feito.
