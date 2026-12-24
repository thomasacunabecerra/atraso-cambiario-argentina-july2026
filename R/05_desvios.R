# 05_desvios.R -- Desvío del ITCRM respecto de su media, en unidades de apreciación del peso.
# apreciacion = media geométrica / ITCRM - 1  (positivo = peso caro), comparable en signo con el REER gap del FMI.
source("R/util.R")
m <- read.csv("datos/procesados/tcr_mensual.csv"); q <- log(m$itcrm); an <- as.integer(substr(m$fecha, 1, 4))
apre <- function(x, desde) 100 * (exp(mean(q[an >= desde]) - x) - 1)
v <- c(1997, 2002, 2004, 2010, 2016)
t <- do.call(rbind, lapply(v, function(d) data.frame(desde = d, y2024 = apre(mean(q[an == 2024]), d),
     y2025 = apre(mean(q[an == 2025]), d), jun2026 = apre(tail(q, 1), d))))
print(t); write.csv(t, "resultados/desvios.csv", row.names = FALSE)
N <- c("a","b","c","d","e"); for (i in 1:5) for (c in names(t)[-1]) macro(paste0("ap", c(y2024="xxiv",y2025="xxv",jun2026="jun")[[c]], N[i]), t[i, c], 1)
macro("mediageo", exp(mean(q)), 1); macro("ultimo", exp(tail(q, 1)), 1)
macro("caida", 100*(1 - exp(tail(q,1) - mean(q))), 1); macro("percentil", 100*mean(q <= tail(q,1)), 0)
# Media geométrica por régimen: ¿es estable la "media histórica"?
reg <- cut(as.Date(m$fecha), as.Date(c("1997-01-01","2002-01-01","2011-11-01","2026-07-01")), right = FALSE, labels = c("conv","post","rec"))
mr <- exp(tapply(q, reg, mean)); print(mr)
for (k in names(mr)) macro(paste0("media", k), mr[[k]], 0)
guardar("desvios")
