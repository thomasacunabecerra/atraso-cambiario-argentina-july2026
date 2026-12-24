# 03_estar.R -- Reversión no lineal del ITCRM, mensual 1997:1-2026:6 (Taylor-Peel-Sarno 2001)
suppressMessages({library(tseries); library(sandwich); library(lmtest)})
source("R/util.R")
m <- read.csv("datos/procesados/tcr_mensual.csv")
q <- log(m$itcrm) - mean(log(m$itcrm)); n <- length(q); p <- 4
dq <- c(NA, diff(q)); L <- function(x, k) c(rep(NA, k), x[1:(n - k)])
A <- suppressWarnings(adf.test(q)); macro("adfm", A$statistic, 2); macro("adfmp", A$p.value, 2)
nom <- c("uno","dos","tres","cuatro","cinco","seis")
for (d in 1:6) {
  z <- na.omit(data.frame(y = dq, q1 = L(q, 1), qd = L(q, d), l1 = L(dq,1), l2 = L(dq,2), l3 = L(dq,3), l4 = L(dq,4)))
  # H0 correcta: AR lineal, que YA incluye el nivel q_{t-1}. Se testean solo los términos cruzados.
  r <- lm(y ~ q1 + l1 + l2 + l3 + l4, z)
  u <- update(r, . ~ . + I(q1 * qd) + I(q1 * qd^2) + I(q1 * qd^3))
  F <- anova(r, u); W <- waldtest(r, u, vcov = vcovHC(u, "HC3"))
  macro(paste0("F", nom[d]), F$F[2], 2); macro(paste0("Fp", nom[d]), F$P[2], 2); macro(paste0("Wp", nom[d]), W$P[2], 2)
  # Contraste conjunto que omite el nivel en H0: mezcla reversión lineal con no linealidad
  r0 <- lm(y ~ l1 + l2 + l3 + l4, z); u0 <- update(r0, . ~ . + qd + I(qd^2) + I(qd^3))
  if (d == 3) macro("Fmezcla", anova(r0, u0)$P[2], 4)
}
# KSS (2003): dq = delta*q^3 + rezagos, serie demediada
z <- na.omit(data.frame(y = dq, c3 = L(q,1)^3, l1 = L(dq,1), l2 = L(dq,2), l3 = L(dq,3), l4 = L(dq,4)))
k <- lm(y ~ 0 + ., z); macro("kss", coef(summary(k))[1, 3], 2)
macro("ksshc", coeftest(k, vcovHC(k, "HC3"))[1, 3], 2)
# ESTAR parsimonioso: dq = gamma*q_{t-1}*[1-exp(-theta*(q_{t-d}/s)^2)], perfil sobre theta
perf <- do.call(rbind, lapply(c(1, 3), function(d) {
  ok <- (max(1, d) + 1):n; x1 <- L(q,1)[ok]; s <- sd(L(q,d)[ok]); zz <- L(q,d)[ok] / s; y <- dq[ok]
  sl <- sum(resid(lm(y ~ 0 + x1))^2)
  do.call(rbind, lapply(exp(seq(log(.001), log(50), length.out = 300)), function(th) {
    f <- lm(y ~ 0 + I(x1 * (1 - exp(-th * zz^2))))
    data.frame(d = d, theta = th, gamma = coef(f)[[1]], ssr = sum(resid(f)^2), ssr_lineal = sl) })) }))
for (d in c(1, 3)) { P <- perf[perf$d == d, ]; b <- P[which.min(P$ssr), ]; N <- c(`1`="uno",`3`="tres")[[as.character(d)]]
  macro(paste0("theta", N), b$theta, 3); macro(paste0("gama", N), b$gamma, 2)
  macro(paste0("mejora", N), 100 * (1 - b$ssr / b$ssr_lineal), 2)
  macro(paste0("rango", N), 100 * (max(P$ssr) / min(P$ssr) - 1), 2) }
write.csv(perf, "resultados/estar_perfil.csv", row.names = FALSE)
guardar("estar")
