# HomeWork-2 — TI0111 (Estatística para Engenheiros)

Resolução do Homework 2 sobre variáveis aleatórias,
estimação e regressão linear simples.

## Equipe

| Nome | Matrícula |
|---|---|
| Denilson da Silva Pereira | 553539 |
| Gabriel Duarte Gomes | 568235 |
| Ivo Samuel Rodrigues Pereira | 552384 |
| Edmilson Oliveira Neto | 555982 |

## Arquivos

| Arquivo | Descrição |
|---|---|
| q1.R | Distribuição Binomial e estimação de p |
| q2.R | Aproximação de Poisson |
| q3.R | Distribuição Normal e Box-Muller |
| q4.R | Correlação e regressão linear simples |

## Parâmetros da equipe

- Maior matrícula: M = 568235
- Probabilidade: p = 0,225
- Tamanho do lote: n = 50
- Semente: set.seed(568235)

## Dependências

- R
- Pacote knitr

Instalação do pacote:

    install.packages("knitr")

## Como executar

Na pasta do projeto, execute:

    Rscript q4.R

Esse comando executa as quatro questões sequencialmente.
A semente é definida uma única vez em q1.R, garantindo
a reprodutibilidade dos resultados.

Cada questão também pode ser executada individualmente,
carregando automaticamente as questões anteriores.

## Resultados

Os scripts apresentam os resultados numéricos no terminal
e geram os seguintes arquivos:

- figuras_q1.pdf
- figuras_q2.pdf
- figuras_q3.pdf
- figuras_q4.pdf

Todos os dados utilizados são simulados.

## Validação

Os quatro scripts foram testados com R 4.6.1.
Os resultados numéricos foram conferidos com o relatório.
