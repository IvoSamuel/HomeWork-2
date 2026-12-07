source("q1.R")
pdf("figuras_q2.pdf", width = 9, height = 4)
N <- round(m * 1e6)
p_a <- c0 / N
lam <- N * p_a

# Comparação da esperança e variância: Binomial exata e Poisson
EY_bin <- N * p_a; VY_bin <- N * p_a * (1 - p_a)
EY_poi <- lam; VY_poi <- lam
tab4 <- data.frame(Medida = c("E(Y)", "Var(Y)"),
                   Formula_bin = c("N p", "N p (1 - p)"),
                   Bin = fmt(c(EY_bin, VY_bin), 7),
                   Formula_poi = c("lambda", "lambda"),
                   Poi = fmt(c(EY_poi, VY_poi), 7),
                   Dif = fmtE(c(EY_bin - EY_poi, VY_bin - VY_poi), 2))
print(knitr::kable(tab4, booktabs = TRUE, align = "lccccc",
             col.names = c("Medida", "Binomial", "Valor", "Poisson", "Valor", "Diferença"),
             caption = "Valor esperado e variância de Y pela distribuição exata (Binomial) e pela Poisson."))

# Simulação de 10.000 dias e gráfico
dias <- 10000
Y_sim <- rbinom(dias, size = N, prob = p_a)
ys <- 0:max(Y_sim)
freq <- as.numeric(table(factor(Y_sim, levels = ys))) / dias
pois <- dpois(ys, lam)
par(mar = c(4.2, 4.2, 1, 1))
plot(ys, freq, type = "h", lwd = 10, col = "grey75", lend = 1,
     ylim = c(0, max(freq, pois) * 1.15),
     xlab = "Número de alertas críticos por dia (k)", ylab = "Frequência relativa / P(Y = k)")
points(ys, pois, pch = 19, col = "red")
abline(h = 0)
legend("topright", c("Simulação Binomial (10.000 dias)", paste0("PMF Pois(", fmt(lam, 3), ")")),
       col = c("grey75", "red"), lwd = c(10, NA), pch = c(NA, 19), bty = "n", cex = 0.85)

sel <- 0:8
tab5 <- data.frame(k = sel, obs = fmt(freq[sel + 1], 4),
                   poi = fmt(pois[sel + 1], 4), bin = fmt(dbinom(sel, N, p_a), 4))
print(knitr::kable(t(tab5), booktabs = TRUE, align = "c",
             caption = "Frequência observada na simulação (obs), PMF Poisson (poi, dpois) e PMF Binomial exata (bin, dbinom) para k = 0, ..., 8.",
             row.names = TRUE, col.names = NULL))

cat("\n===== RESUMO QUESTÃO 2 =====\n")
cat(sprintf("Media = %.4f | Variancia = %.4f\n", mean(Y_sim), var(Y_sim)))
dev.off()
