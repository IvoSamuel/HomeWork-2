source("q2.R")
pdf("figuras_q3.pdf", width = 9, height = 4)

box_muller <- function(n_out) {
  k <- ceiling(n_out / 2)
  u1 <- runif(k)
  u2 <- runif(k)
  r <- sqrt(-2 * log(u1))
  z <- c(r * cos(2 * pi * u2), r * sin(2 * pi * u2))
  return(z[1:n_out])
}
mu <- 62
sigma <- 3.5
nT <- round(100 * m)

T_bm <- mu + sigma * box_muller(nT)
T_R <- rnorm(nT, mean = mu, sd = sigma)

# Cálculo da temperatura crítica, sem arredondamento intermediário
r_q <- 1 - pbinom(ceiling(m) - 1, n, p)
alvo <- 1 - r_q
z_c <- qnorm(alvo)
Tcrit <- mu + sigma * z_c

# Tabela de comparação
resumo <- function(t) c(mean(t), sd(t), min(t), max(t), mean(t > 68), mean(t > 60 & t < 65), mean(t > Tcrit))
teo <- c(mu, sigma, NA, NA, 1 - pnorm(68, mu, sigma),
         pnorm(65, mu, sigma) - pnorm(60, mu, sigma), r_q)
tab6 <- data.frame(
  Est = c("Média amostral (°C)", "Desvio padrão amostral (°C)", "Mínimo (°C)", "Máximo (°C)",
          "P(T > 68)", "P(60 < T < 65)", "P(T > Tcrit)"),
  BM = fmt(resumo(T_bm), 4),
  RN = fmt(resumo(T_R), 4),
  Teo = ifelse(is.na(teo), "—", fmt(teo, 4)))
print(knitr::kable(tab6, booktabs = TRUE, align = "lccc",
             col.names = c("Estatística", "Box-Muller", "rnorm()", "Teórico"),
             caption = paste0("Resumo das ", nT, " temperaturas obtidas por cada gerador.")))

# Histogramas
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
br <- seq(floor(min(T_bm, T_R)) - 1, ceiling(max(T_bm, T_R)) + 1, by = 1)

hist(T_bm, breaks = br, freq = FALSE, col = "grey85", border = "white",
     main = "Box-Muller", xlab = "Temperatura da CPU (°C)", ylab = "Densidade", ylim = c(0, 0.14))
curve(dnorm(x, mean = mu, sd = sigma), add = TRUE, lwd = 2, col = "red")
abline(v = Tcrit, lty = 2, col = "blue")

hist(T_R, breaks = br, freq = FALSE, col = "grey85", border = "white",
     main = "rnorm()", xlab = "Temperatura da CPU (°C)", ylab = "Densidade", ylim = c(0, 0.14))
curve(dnorm(x, mean = mu, sd = sigma), add = TRUE, lwd = 2, col = "red")
abline(v = Tcrit, lty = 2, col = "blue")

cat("\n===== RESUMO QUESTÃO 3 =====\n")
cat(sprintf("nT = %d | r = %.4f | z_c = %.4f | Tcrit = %.2f °C\n", nT, r_q, z_c, Tcrit))
dev.off()

