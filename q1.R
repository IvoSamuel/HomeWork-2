# =====================================================================
# Homework 2 — Questão 1
# Edmilson Oliveira Neto (555982)
# Equipe (matrículas): 555982, 552384, 568235, 553539
pdf("figuras_q1.pdf", width = 9, height = 4)

fmt  <- function(x, d = 4) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
fmtE <- function(x, d = 3) sub("\\.", ",", formatC(x, format = "e", digits = d))
sci  <- function(x, d = 2) {            # notação científica em LaTeX
  e <- floor(log10(abs(x))); paste0(fmt(x / 10^e, d), " \\times 10^{", e, "}")
}

# ---------------------------------------------------------------
# Parâmetros da equipe e semente (definida UMA única vez)
# ---------------------------------------------------------------
matriculas <- c(555982, 552384, 568235, 553539)
M  <- max(matriculas)                 # maior matrícula da equipe
p  <- 0.05 + (M %% 100) / 200         # equação (1)
n  <- 50                              # tamanho do lote
set.seed(568235)                      # semente fixa, usada em todo o trabalho

x   <- 0:n
pmf <- dbinom(x, n, p)      # PMF
cdf <- pbinom(x, n, p)      # CDF
m   <- n * p                # E(X)
v   <- n * p * (1 - p)      # Var(X)
c0  <- sqrt(v)              # SD(X)

par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
plot(x, pmf, type = "h", col = "red", lwd = 2,
     xlab = "x (requisições com processamento adicional)", ylab = expression(P[X](x)),
     main = "PMF de X")
points(x, pmf, pch = 19, col = "red", cex = 0.6)
abline(h = 0)
abline(v = m, lty = 2)
plot(x, cdf, type = "s", col = "blue", lwd = 1.5,
     xlab = "x", ylab = expression(F[X](x)), main = "CDF de X")
points(x, cdf, pch = 19, col = "blue", cex = 0.6)
abline(h = c(0, 1), col = "grey")
abline(v = m, lty = 2)

m_R  <- sum(x * pmf)                 # E(X) = soma de k P(X = k)
v_R  <- sum(x^2 * pmf) - m_R^2       # Var(X) = E(X^2) - [E(X)]^2
tab1 <- data.frame(
  Medida   = c("E(X)", "Var(X)", "SD(X)"),
  Teorico  = fmt(c(m, v, c0), 5),
  R        = fmt(c(m_R, v_R, sqrt(v_R)), 5))
knitr::kable(tab1, booktabs = TRUE, align = "lcc",
             col.names = c("Medida", "Fórmula da Binomial", "R: definição com dbinom()"),
             caption = "Momentos de X: fórmulas da Binomial versus definições aplicadas à PMF.")

manual <- function(k) choose(n, k) * p^k * (1 - p)^(n - k)   # PMF escrita pela fórmula
pa <- 1 - sum(manual(0:19));   pa_R <- 1 - pbinom(19, n, p)
pb <- sum(manual(31:42));      pb_R <- pbinom(42, n, p) - pbinom(30, n, p)
pc <- manual(31);              pc_R <- dbinom(31, n, p)
tab2 <- data.frame(
  Evento = c("(a) P(X >= 20)", "(b) P(30 < X < 43)", "(c) P(X = 31)"),
  Teo    = fmtE(c(pa, pb, pc), 4),
  R      = fmtE(c(pa_R, pb_R, pc_R), 4),
  Funcao = c("1 - pbinom(19, 50, p)", "pbinom(42,50,p) - pbinom(30,50,p)", "dbinom(31, 50, p)"))
knitr::kable(tab2, booktabs = TRUE, align = "lccl",
             col.names = c("Evento", "Fórmula da PMF", "R", "Função R"),
             caption = "Probabilidades pedidas: soma da PMF pela fórmula versus funções do R.")

amostra <- rbinom(n, size = 1, prob = p)   # 50 Bernoulli(p) i.i.d.
k       <- sum(amostra)
p_hat   <- k / n
# Verificação numérica com optimize(), como no slide de L18
minuslogL <- function(pp, x) -sum(dbinom(x, size = 1, prob = pp, log = TRUE))
p_num   <- optimize(minuslogL, interval = c(0, 1), x = amostra)$minimum
ep      <- sqrt(p_hat * (1 - p_hat) / n)              # erro padrão (L18)
ic95    <- p_hat + c(-1, 1) * 1.96 * ep               # intervalo de 95% (L19)

pp <- seq(0.01, 0.6, length.out = 400)
par(mar = c(4.2, 4.2, 1, 1))
plot(pp, -sapply(pp, minuslogL, x = amostra), type = "l", lwd = 2, col = "blue",
     xlab = "p", ylab = "Log-verossimilhança")
abline(v = p_hat, col = "blue"); abline(v = p, lty = 2, col = "red")
legend("bottomright", c(paste0("MLE = ", fmt(p_hat, 3)), paste0("p teórico = ", fmt(p, 3))),
       col = c("blue", "red"), lty = c(1, 2), bty = "n", cex = 0.85)

ns   <- c(50, 500, 5000)
sims <- sapply(ns, function(nn) rbinom(1000, nn, p) / nn)
tab3 <- data.frame(n = ns,
                   media = fmt(colMeans(sims), 4),
                   dp_sim = fmt(apply(sims, 2, sd), 4),
                   dp_teo = fmt(sqrt(p * (1 - p) / ns), 4))
knitr::kable(tab3, booktabs = TRUE, align = "cccc",
             col.names = c("n", "Média de p-hat", "SD simulado de p-hat", "SD teórico sqrt(p(1-p)/n)"),
             caption = "Comportamento do MLE em 1.000 amostras simuladas para cada tamanho n.")

## NA

cat("\n===== RESUMO QUESTÃO 1 =====\n")
cat(sprintf("p = %.3f | E(X) = %.2f | Var(X) = %.5f | SD(X) = %.4f\n", p, m, v, c0))
cat(sprintf("P(X>=20) = %.4e | P(30<X<43) = %.4e | P(X=31) = %.4e\n", pa_R, pb_R, pc_R))
cat(sprintf("k = %d | p_hat = %.3f | erro padrão = %.3f | IC95%% = [%.3f; %.3f]\n", k, p_hat, ep, ic95[1], ic95[2]))
dev.off()
