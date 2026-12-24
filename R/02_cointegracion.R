# 02_cointegracion.R -- Balassa-Samuelson, Argentina-EEUU, anual 2004-2025.
# Engle-Granger: q = a + b*dif (+ c*gob) + u; H0: u tiene raíz unitaria.
suppressMessages(library(tseries))
source("R/util.R")
a <- read.csv("datos/procesados/anual_arg_usa.csv")

# Orden de integración: ADF (H0 raíz unitaria, con tendencia) y KPSS (H0 estacionaria)
for (v in c("q", "dif", "gob")) {
  x <- na.omit(a[[v]])
  A <- suppressWarnings(adf.test(x)); K <- suppressWarnings(kpss.test(x))
  macro(paste0("adf", v), A$statistic, 2); macro(paste0("adfp", v), A$p.value, 2)
  macro(paste0("kpss", v), K$statistic, 2); macro(paste0("kpssp", v), K$p.value, 3)
}

# ADF sobre residuos de Engle-Granger (sin constante: los residuos ya tienen media cero)
eg <- function(u, k) {
  d <- diff(u); t <- (k + 1):length(d)
  X <- cbind(u[t], if (k > 0) sapply(1:k, function(j) d[t - j]))
  coef(summary(lm(d[t] ~ 0 + X)))[1, 3]
}
m1 <- lm(q ~ dif, a); m2 <- lm(q ~ dif + gob, a)
m1b <- lm(q ~ dif, a, subset = anio < 2025)       # misma muestra que m2
i <- 0
for (m in list(m1, m1b, m2)) {
  i <- i + 1; s <- summary(m); L <- c("A", "Ab", "B")[i]
  for (n in rownames(coef(s))) { nn <- c(`(Intercept)` = "c", dif = "dif", gob = "gob")[[n]]
    macro(paste0("b", nn, L), coef(s)[n, 1], 3); macro(paste0("se", nn, L), coef(s)[n, 2], 3) }
  macro(paste0("n", L), nobs(m), 0); macro(paste0("rr", L), s$r.squared, 2)
  u <- resid(m); macro(paste0("dw", L), sum(diff(u)^2) / sum(u^2), 2)
  for (k in 0:3) macro(paste0("eg", L, c("cero","uno","dos","tres")[k + 1]), eg(u, k), 2)
}
# Valores críticos de MacKinnon (2010) para residuos, caso con constante
mk <- list(`2` = c(-3.33613, -6.1101, -6.823, 0), `3` = c(-3.74066, -8.5632, -10.852, 27.982))
mk10 <- list(`2` = c(-3.04445, -4.2412, -2.720, 0), `3` = c(-3.45218, -6.2143, -3.718, 0))
cv <- function(b, T) sum(b / T^(0:3))
macro("cvAcinco", cv(mk$`2`, 21), 2); macro("cvAdiez", cv(mk10$`2`, 21), 2)
macro("cvBcinco", cv(mk$`3`, 20), 2); macro("cvBdiez", cv(mk10$`3`, 20), 2)
r <- resid(m1); e <- summary(lm(diff(a$q) ~ r[-length(r)] + diff(a$dif)))
macro("ecm", coef(e)[2, 1], 2); macro("ecmt", coef(e)[2, 3], 2)
write.csv(data.frame(anio = a$anio, q = a$q, ajuste_1 = fitted(m1),
          ajuste_2 = c(fitted(m2), NA)), "resultados/cointegracion_ajuste.csv", row.names = FALSE)
guardar("cointegracion")
