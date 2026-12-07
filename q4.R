source("q3.R")
pdf("figuras_q4.pdf", width = 9, height = 4)

fmt <- function(x, d = 4) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
fmtE <- function(x, d = 3) sub("\\.", ",", formatC(x, format = "e", digits = d))

# Gerador Box-Muller, conforme a Questão 3
box_muller <- function(n_out) {
  k <- ceiling(n_out / 2)
  u1 <- runif(k); u2 <- runif(k)
  r <- sqrt(-2 * log(u1))
  z <- c(r * cos(2 * pi * u2), r * sin(2 * pi * u2))
  z[seq_len(n_out)]
}

# Modelo linear que preserva a distribuição de X e a média e o
# desvio padrão de T, com correlação populacional rho = 0,7.
# T não é exatamente Normal, pois X é discreta.
rho <- 0.7
n4 <- 100

mu <- 62; sigma <- 3.5

X4 <- rbinom(n4, n, p)
W4 <- box_muller(n4)
T4 <- mu + sigma * (rho * (X4 - m) / c0 + sqrt(1 - rho^2) * W4)

# Coeficientes verdadeiros da reta geradora
b1_v <- rho * sigma / c0
b0_v <- mu - b1_v * m

# Correlação de Pearson: cálculo manual com denominador n
sxy <- mean((X4 - mean(X4)) * (T4 - mean(T4)))
sx <- sqrt(mean((X4 - mean(X4))^2))
st <- sqrt(mean((T4 - mean(T4))^2))
r_m <- sxy / (sx * st)
r_xy <- cor(X4, T4)

# Teste já presente no código original
ct <- cor.test(X4, T4)

# Regressão linear simples por mínimos quadrados
model <- lm(T4 ~ X4)
s <- summary(model)
b <- coef(model)
b1_m <- sxy / sx^2
b0_m <- mean(T4) - b1_m * mean(X4)

# Dispersão de T vs X, centróide e reta OLS (como no relatório)
par(mar = c(4.2, 4.2, 1, 1))
plot(X4, T4, pch = 19, col = "grey40",
     xlab = "X: requisições com processamento adicional (lote de 50)",
     ylab = "T: temperatura da CPU (°C)")
points(mean(X4), mean(T4), pch = 4, cex = 3, col = "red")
abline(model, col = "red", lwd = 2)
legend("topleft",
       c("Centróide (x-barra, t-barra)", "Reta OLS"),
       pch = c(4, NA), lty = c(NA, 1), lwd = c(NA, 2),
       col = c("red", "red"), bty = "n", cex = 0.85)

# Tabela de coeficientes
tab7 <- data.frame(
  Coeficiente = c("Intercepto b0 (°C)", "Inclinação b1 (°C/requisição)"),
  man = fmt(c(b0_m, b1_m), 4),
  lm = fmt(unname(b), 4),
  ep = fmt(unname(s$coefficients[, 2]), 4),
  ver = fmt(c(b0_v, b1_v), 4), row.names = NULL)
print(knitr::kable(tab7, booktabs = TRUE, align = "lcccc", row.names = FALSE,
             col.names = c("Parâmetro", "Fórmula OLS", "lm()", "Erro padrão", "Valor verdadeiro"),
             caption = "Coeficientes estimados por mínimos quadrados (fórmula e lm()) e valores do modelo gerador."))

# Diagnóstico de resíduos
t_hat <- predict(model)
e <- T4 - t_hat
s_e <- s$sigma
R2 <- s$r.squared
f_res <- function(u) 1 / (sqrt(2 * pi) * s_e) * exp(-u^2 / (2 * s_e^2))

par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
plot(X4, e, pch = 19, col = "grey40",
     xlab = "X", ylab = "Resíduo e (°C)", main = "Resíduos vs X")
abline(h = 0, lty = 2, col = "red")
hist(e, freq = FALSE, col = "grey85", border = "white", breaks = 12,
     main = "Histograma dos resíduos", xlab = "Resíduo e (°C)", ylab = "Densidade")
uu <- seq(min(e) - 1, max(e) + 1, length.out = 300)
lines(uu, f_res(uu), lwd = 2, col = "red")

# Resumo numérico no console
cat("\n===== RESUMO QUESTÃO 4 =====\n")
cat(sprintf("rho = %.2f | n = %d\n", rho, n4))
cat(sprintf("media X = %.4f | media T = %.4f | cov = %.4f | sx = %.4f | st = %.4f\n",
            mean(X4), mean(T4), sxy, sx, st))
cat(sprintf("r_XT (formula) = %.4f | r_XT (cor()) = %.4f | teste H0: rho=0 p-valor = %.4e\n", r_m, r_xy, ct$p.value))
cat(sprintf("b0 (OLS a mao) = %.4f | b0 (lm()) = %.4f | b0 verdadeiro = %.4f\n", b0_m, unname(b)[1], b0_v))
cat(sprintf("b1 (OLS a mao) = %.4f | b1 (lm()) = %.4f | b1 verdadeiro = %.4f\n", b1_m, unname(b)[2], b1_v))
cat(sprintf("R^2 = %.4f | erro padrao residual = %.4f | IC95%% b1 = [%.4f; %.4f]\n",
            R2, s_e, unname(confint(model)[2, 1]), unname(confint(model)[2, 2])))
cat(sprintf("Reta ajustada: T_hat = %.2f + %.3f * X\n", unname(b)[1], unname(b)[2]))
dev.off()

