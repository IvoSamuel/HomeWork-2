# HomeWork-2 — TI0111 (Estatística para Engenheiros)

Resolução do Homework 2: variáveis aleatórias discretas (Binomial e Poisson) e contínuas (Normal), estimação por máxima verossimilhança, método de Box-Muller e regressão linear simples, aplicada a um serviço web simulado. Todos os dados são **simulados**; não há base de dados externa.

## Equipe

| Nome | Matrícula |
|------|-----------|
| Edmilson Oliveira Neto | 555982 |
| Denilson da Silva Pereira | 553539 |
| Gabriel Duarte Gomes | 568235 |
| (Ivo Samuel Rodrigues Pereira) | 552384 |

## Arquivos

| Arquivo | Descrição |
|---------|-----------|
| `q1.R` | Questão 1 — Distribuição Binomial de X, momentos, probabilidades e estimação de p por MLE |
| `q2.R` | Questão 2 — Aproximação de Poisson para alertas críticos |
| `q3.R` | Questão 3 — Temperatura da CPU (Normal) via Box-Muller e temperatura crítica Tcrit |
| `q4.R` | Questão 4 — Correlação de Pearson e regressão linear simples entre X e T |

## Parâmetros da equipe

- Maior matrícula: **M = 568235**
- Probabilidade: **p = 0,05 + (M mod 100) / 200 = 0,225**
- Tamanho do lote: **n = 50**
- Semente fixa: **set.seed(568235)**

## Como executar

```bash
Rscript q1.R
Rscript q2.R
Rscript q3.R
Rscript q4.R
```

- `q1.R` é autocontido.
- `q2.R`, `q3.R` e `q4.R` fazem `source("q1.R")` para obter os parâmetros da equipe.
- Cada script gera seu próprio PDF de figuras (`figuras_q1.pdf` … `figuras_q4.pdf`) e imprime um resumo numérico no console.

## Dependências

- R ≥ 4.0 (pacotes base `stats` e `graphics`)
- `knitr` (para formatar tabelas com `knitr::kable`)

```r
install.packages("knitr")
```

## Relatório final

O relatório consolidado (`main.pdf`) com as 4 questões está disponível separadamente. O código R não está incluído no apêndice do PDF; ele está aqui neste repositório.

 ˙ɐɹossǝɟoɹd opɐƃıɹqO
