# Homework 2 — Questão 4
# Correlação de Pearson e regressão linear simples entre X (requisições) e T (temperatura)
#
# Dependência: requer q1.R no mesmo diretório (fornece p, n, m, c0 e set.seed).
# Execução:  Rscript q4.R   (a partir do diretório HomeWork-2-main/)

source("q1.R")   # parâmetros da equipe: p = 0,225, n = 50, m = E[X], c0 = SD[X], set.seed(568235)

pdf("figuras_q4.pdf", width = 9, height = 4)

fmt  <- function(x, d = 4) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
fmtE <- function(x, d = 3) sub("\\.", ",", formatC(x, format = "e", digits = d))

# ------------------------------------------------------------------
# Gerador Box-Muller (mesmo da Questão 3, definido aqui para q4.R ser
# executável de forma independente a partir de q1.R)
# ------------------------------------------------------------------
box_muller <- function(n_out) {
  k  <- ceiling(n_out / 2)          # nº de pares necessários
  u1 <- runif(k); u2 <- runif(k)    # U1, U2 ~ Unif(0,1) independentes
  r  <- sqrt(-2 * log(u1))
  z  <- c(r * cos(2 * pi * u2),     # Z1
          r * sin(2 * pi * u2))     # Z2
  z[seq_len(n_out)]                 # descarta o excedente
}

# ------------------------------------------------------------------
# Hipótese de geração (Questão 4)
# T está relacionada a X por um modelo linear que preserva as marginais
# das Questões 1 e 3, com correlacao populacional rho = 0,7:
#
#   X_i ~ Bin(50; 0,225)
#   T_i = 62 + 3,5 * [ rho * (X_i - m)/c0 + sqrt(1 - rho^2) * W_i ],  W_i ~ N(0,1)
#
# Assim E[T] = 62, DP(T) = 3,5 e Corr(X, T) = 0,7.
# ------------------------------------------------------------------
rho  <- 0.7
n4   <- 100
set.seed(568235)                    # semente fixa para a Q4

# mu e sigma (parametros da Normal da Questao 3) - q4.R e autocontido:
mu <- 62; sigma <- 3.5

X4   <- rbinom(n4, n, p)            # X da Questão 1
W4   <- box_muller(n4)              # N(0,1) da Questão 3
T4   <- mu + sigma * (rho * (X4 - m) / c0 + sqrt(1 - rho^2) * W4)

# Coeficientes verdadeiros da reta geradora
b1_v <- rho * sigma / c0            # inclinacao verdadeira
b0_v <- mu - b1_v * m               # intercepto verdadeiro

# ------------------------------------------------------------------
# Correlação de Pearson (amostral e pela função do R)
# ------------------------------------------------------------------
sxy  <- mean((X4 - mean(X4)) * (T4 - mean(T4)))   # covariancia amostral (1/n)
sx   <- sqrt(mean((X4 - mean(X4))^2))
st   <- sqrt(mean((T4 - mean(T4))^2))
r_m  <- sxy / (sx * st)                           # rho_xy = s_xy / (s_x s_y)
r_xy <- cor(X4, T4)                               # funcao cor() do R

# Teste de hipotese H0: rho = 0
ct <- cor.test(X4, T4)

# ------------------------------------------------------------------
# Regressao linear simples (OLS): T = b0 + b1 * X
# ------------------------------------------------------------------
model <- lm(T4 ~ X4)
s     <- summary(model)
b     <- coef(model)

# OLS "a mão"
b1_m <- sxy / sx^2
b0_m <- mean(T4) - b1_m * mean(X4)

# ------------------------------------------------------------------
# Figura: dispersao T vs X, reta OLS, centróide e reta verdadeira
# ------------------------------------------------------------------
par(mar = c(4.2, 4.2, 1, 1))
plot(X4, T4, pch = 19, col = "grey40",
     xlab = "X: requisicoes com processamento adicional (lote de 50)",
     ylab = "T: temperatura da CPU (°C)",
     main = "Dispersao de T em funcao de X (n = 100)")
points(mean(X4), mean(T4), pch = 4, cex = 3, col = "red")  # centróide
abline(model, col = "red", lwd = 2)                        # reta OLS ajustada
abline(b0_v, b1_v, lwd = 2, lty = 2, col = "blue")         # reta verdadeira do gerador
legend("topleft",
       c("Centróide (x-barra, t-barra)", "Reta OLS", "Reta verdadeira (gerador)"),
       pch = c(4, NA, NA), lty = c(NA, 1, 2), lwd = c(NA, 2, 2),
       col = c("red", "red", "blue"), bty = "n", cex = 0.85)

# ------------------------------------------------------------------
# Tabela de coeficientes: OLS a mão vs lm() vs valores verdadeiros
# ------------------------------------------------------------------
tab7 <- data.frame(
  Coeficiente = c("Intercepto b0 (°C)", "Inclinação b1 (°C/requisição)"),
  man           = fmt(c(b0_m, b1_m), 4),
  lm            = fmt(unname(b), 4),
  ep            = fmt(unname(s$coefficients[, 2]), 4),
  ver           = fmt(c(b0_v, b1_v), 4),
  row.names = NULL)
knitr::kable(tab7, booktabs = TRUE, align = "lcccc", row.names = FALSE,
             col.names = c("Parâmetro", "Fórmula OLS", "lm()", "Erro padrão", "Valor verdadeiro"),
             caption = "Coeficientes estimados por mínimos quadrados (fórmula e lm()) e valores do modelo gerador.")

# ------------------------------------------------------------------
# Diagnostico de resíduos
# ------------------------------------------------------------------
t_hat <- predict(model)
e     <- T4 - t_hat                # resíduos
s_e   <- s$sigma                   # erro padrão residual
R2    <- s$r.squared

f_res <- function(u) 1 / (sqrt(2 * pi) * s_e) * exp(-u^2 / (2 * s_e^2))

par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
plot(X4, e, pch = 19, col = "grey40",
     xlab = "X", ylab = "Resíduo e (°C)", main = "Resíduos vs X")
abline(h = 0, lty = 2, col = "red")
hist(e, freq = FALSE, col = "grey85", border = "white", breaks = 12,
     main = "Histograma dos resíduos", xlab = "Resíduo e (°C)", ylab = "Densidade")
uu <- seq(min(e) - 1, max(e) + 1, length.out = 300)
lines(uu, f_res(uu), lwd = 2, col = "red")

# ------------------------------------------------------------------
# Resumo numérico no console
# ------------------------------------------------------------------
cat("\n===== RESUMO QUESTÃO 4 =====\n")
cat(sprintf("rho = %.2f | n = %d\n", rho, n4))
cat(sprintf("r_XT (formula) = %.4f | r_XT (cor()) = %.4f | teste H0: rho=0 p-valor = %.4e\n", r_m, r_xy, ct$p.value))
cat(sprintf("b0 (OLS a mao) = %.4f | b0 (lm()) = %.4f | b0 verdadeiro = %.4f\n", b0_m, unname(b)[1], b0_v))
cat(sprintf("b1 (OLS a mao) = %.4f | b1 (lm()) = %.4f | b1 verdadeiro = %.4f\n", b1_m, unname(b)[2], b1_v))
cat(sprintf("R^2 = %.4f | erro padrao residual = %.4f | IC95%% b1 = [%.4f; %.4f]\n",
            R2, s_e,
            unname(confint(model)[2, 1]), unname(confint(model)[2, 2])))
cat(sprintf("Reta ajustada: T_hat = %.2f + %.3f * X\n", unname(b)[1], unname(b)[2]))

dev.off()
