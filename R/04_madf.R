# 04_madf.R -- Raíz unitaria multivariada (Taylor-Sarno 1998): Brasil, EEUU, Zona Euro, China.
# SUR factible + Wald de H0: rho_i = 0 en las cuatro ecuaciones; p-valor por bootstrap bajo H0.
suppressMessages(library(tseries)); source("R/util.R"); set.seed(2024)
m <- read.csv("datos/procesados/tcr_mensual.csv")
Q <- scale(log(as.matrix(m[, c("brasil","usa","zonaeuro","china")])), scale = FALSE)
for (i in 1:4) { A <- suppressWarnings(adf.test(Q[, i])); macro(paste0("adfp", c("bra","usa","eur","chn")[i]), A$p.value, 2) }
sur <- function(X, Y, S) { k <- ncol(Y); K <- ncol(X[[1]]); Si <- solve(S); A <- matrix(0, k*K, k*K); b <- numeric(k*K)
  for (i in 1:k) for (j in 1:k) { I <- (i-1)*K + 1:K; J <- (j-1)*K + 1:K
    A[I, J] <- Si[i, j] * crossprod(X[[i]], X[[j]]); b[I] <- b[I] + Si[i, j] * crossprod(X[[i]], Y[, j]) }
  V <- solve(A); list(b = drop(V %*% b), V = V) }
ols <- function(X, Y) sapply(seq_along(X), function(i) lm.fit(X[[i]], Y[, i])$residuals)
wald <- function(Q, p) { dQ <- diff(Q); t <- (p+1):nrow(dQ); Y <- dQ[t, ]
  X <- lapply(1:4, function(i) cbind(1, Q[t, i], sapply(1:p, function(j) dQ[t-j, i])))
  s <- sur(X, Y, crossprod(ols(X, Y)) / (length(t) - p - 2)); ix <- (0:3)*(p+2) + 2
  drop(t(s$b[ix]) %*% solve(s$V[ix, ix]) %*% s$b[ix]) }
boot <- function(Q, p, B, wild) { dQ <- diff(Q); t <- (p+1):nrow(dQ); Y <- dQ[t, ]
  X <- lapply(1:4, function(i) sapply(1:p, function(j) dQ[t-j, i])); X <- lapply(X, as.matrix)
  C <- matrix(sur(X, Y, crossprod(ols(X, Y)))$b, p, 4)
  U <- scale(sapply(1:4, function(i) Y[, i] - X[[i]] %*% C[, i]), scale = FALSE)
  replicate(B, { E <- if (wild) U * sample(c(-1, 1), nrow(U), TRUE) else U[sample(nrow(U), replace = TRUE), ]
    D <- dQ; for (s in t) { v <- E[s-p, ]; for (j in 1:p) v <- v + C[j, ] * D[s-j, ]; D[s, ] <- v }
    # sweep(): sumar Q[1,] a la matriz directamente reciclaría el vector por filas (error silencioso)
    wald(rbind(Q[1, ], sweep(apply(D, 2, cumsum), 2, Q[1, ], "+")), p) }) }
# Rezago que minimiza la suma de los BIC de las cuatro ecuaciones (muestra común, p = 1..8)
bic <- sapply(1:8, function(p) { dQ <- diff(Q); t <- 9:nrow(dQ)
  sum(sapply(1:4, function(i) BIC(lm(dQ[t, i] ~ Q[t, i] + sapply(1:p, function(j) dQ[t-j, i]))))) })
stopifnot(which.min(bic) == 1)
for (p in c(1, 3, 6)) for (w in c(FALSE, TRUE)) { B <- 5000; o <- wald(Q, p); s <- boot(Q, p, B, w)
  N <- paste0(c(`1`="uno",`3`="tres",`6`="seis")[[as.character(p)]], if (w) "W" else "I")
  macro(paste0("w", N), o, 2); macro(paste0("cvd", N), quantile(s, .9), 2); macro(paste0("cvc", N), quantile(s, .95), 2)
  macro(paste0("pv", N), mean(s >= o), 3)
  if (p == 3 && !w) write.csv(data.frame(wald = s, observado = o), "resultados/madf_bootstrap.csv", row.names = FALSE) }
guardar("madf")
