# 01_datos.R -- De las planillas originales a los tres datasets del trabajo.
# Correr desde la raíz del repositorio.
library(readxl)
crudo <- "datos/crudos/"; proc <- "datos/procesados/"
num <- function(x) suppressWarnings(as.numeric(x))

# --- ITCRM y bilaterales (BCRA), promedios mensuales. Suba = depreciación real ---
b <- suppressMessages(read_excel(paste0(crudo, "ITCRMSerie.xlsx"),
       sheet = "ITCRM y bilaterales prom. mens.", col_names = FALSE, col_types = "text"))
b <- b[!is.na(num(b[[1]])), ]
tcr <- data.frame(fecha = as.Date(num(b[[1]]), origin = "1899-12-30"),
                  itcrm = num(b[[2]]), brasil = num(b[[3]]), usa = num(b[[6]]),
                  china = num(b[[9]]), zonaeuro = num(b[[14]]))
tcr$fecha <- as.Date(format(tcr$fecha, "%Y-%m-01"))
stopifnot(!anyNA(tcr), !anyDuplicated(tcr$fecha), nrow(tcr) == 354)
write.csv(tcr, paste0(proc, "tcr_mensual.csv"), row.names = FALSE)

# --- VAB a precios de 2004 (INDEC, Cuadro 3). Solo filas de gran división ---
v <- suppressMessages(read_excel(paste0(crudo, "sh_VBP_VAB_06_26.xls"),
       sheet = "Cuadro 3", col_names = FALSE, col_types = "text", .name_repair = "minimal"))
v <- as.data.frame(v)
fila <- function(pat) { i <- grep(pat, trimws(v[[1]])); stopifnot(length(i) >= 1); i[1] }
T_vab  <- sapply(c("^Agricultura, ganader", "^Pesca$", "^Explotación de minas", "^Industria manufacturera$"), fila)
NT_vab <- sapply(c("^Electricidad, gas y agua$", "^Construcción$", "^Comercio mayorista", "^Hoteles y rest",
                   "^Transporte, almac", "^Intermediación financiera$", "^Actividades inmobiliarias",
                   "^Enseñanza$", "^Servicios sociales y de salud$", "^Otras actividades de servicios"), fila)
ftrim <- which(apply(v, 1, function(r) sum(grepl("trimestre", r)) > 10))[1]
anio <- num(sub(".*?(\\d{4}).*", "\\1", as.character(v[ftrim - 1, ])))
for (j in 2:length(anio)) if (is.na(anio[j])) anio[j] <- anio[j - 1]
cols <- which(grepl("trimestre", v[ftrim, ]) & anio <= 2025)
suma <- function(f) tapply(colSums(sapply(v[f, cols], num)), anio[cols], sum)
stopifnot(all(table(anio[cols]) == 4))

# --- Empleo asalariado registrado privado (OEDE/SIPA, C3). Promedio anual ---
e <- as.data.frame(suppressMessages(read_excel(paste0(crudo, "nacional_serie_empleo_trimestral_7.xlsx"),
       sheet = "C3", col_names = FALSE, col_types = "text", .name_repair = "minimal")))
enc <- which(apply(e, 1, function(r) sum(grepl("[Tt]rim", r)) > 10))[1]
h <- as.character(e[enc, ])
ce <- which(grepl("[Tt]rim", h) & !grepl("/", h))          # las columnas con "/" son variaciones
ae <- num(sub(".*(\\d{4}).*", "\\1", h[ce]))
stopifnot(length(ce) == 120, all(table(ae) == 4))
letra <- function(L) match(L, trimws(e[[1]]))
prom <- function(L) tapply(colSums(sapply(e[letra(L), ce], num)), ae, mean)
E_T <- prom(c("A","B","C","D")); E_NT <- prom(c("E","F","G","H","I","J","K","M","N","O"))

# --- EEUU (BLS vía FRED) y consumo público/PBI (Banco Mundial) ---
fred <- function(s) { x <- read.csv(paste0(crudo, s, ".csv")); setNames(x[[2]], substr(x[[1]], 1, 4)) }
mfg <- fred("OPHMFG"); nfb <- fred("OPHNFB")
g <- read.csv(paste0(crudo, "banco_mundial_gasto_publico.csv"), skip = 4, check.names = FALSE)

y <- as.character(2004:2025)
gg <- function(p) num(unlist(g[g$`Country Code` == p, y]))
ma <- aggregate(tcr[, c("itcrm", "usa")], list(anio = as.integer(format(tcr$fecha, "%Y"))), mean)
ma <- ma[match(y, ma$anio), ]
a <- data.frame(anio = 2004:2025,
  ptn_arg = as.numeric((suma(T_vab)[y] / E_T[y]) / (suma(NT_vab)[y] / E_NT[y])),
  ptn_usa = as.numeric(mfg[y] / nfb[y]), itcrm = ma$itcrm, itcrb_usa = ma$usa,
  gob_arg = gg("ARG"), gob_usa = gg("USA"))
a$q   <- log(a$itcrb_usa)
a$dif <- log(a$ptn_arg) - log(a$ptn_usa)
a$gob <- a$gob_arg - a$gob_usa
write.csv(a, paste0(proc, "anual_arg_usa.csv"), row.names = FALSE)
# --- Cifras descriptivas que cita el informe ---
source("R/util.R")
trim <- num(substr(trimws(as.character(v[ftrim, cols])), 1, 1)); te <- num(substr(trimws(h[ce]), 1, 1))
VT <- colSums(sapply(v[T_vab, cols], num)); ET <- colSums(sapply(e[letra(c("A","B","C","D")), ce], num))
pT <- function(k) { x <- (VT[trim == k] / ET[te == k & ae >= 2004 & ae <= 2025]); x }
macro("cosecha", 100 * mean(pT(2) / pT(1) - 1), 0)
w <- as.data.frame(suppressMessages(read_excel(paste0(crudo, "ITCRMSerie.xlsx"), sheet = "Ponderadores", col_names = FALSE, col_types = "text")))
w <- w[!is.na(num(w[[1]])), ]; u <- num(unlist(w[nrow(w), ])); enc_w <- c(bra = 2, usa = 5, chn = 8, eur = 13)
for (k in names(enc_w)) macro(paste0("pond", k), u[enc_w[[k]]], 1)
macro("pondsuma", sum(u[enc_w]), 0)
fila_y <- function(y) a[a$anio == y, ]
macro("subedif", 100 * (fila_y(2025)$dif - fila_y(2017)$dif), 0)
macro("subearg", 100 * log(fila_y(2025)$ptn_arg / fila_y(2017)$ptn_arg), 0)
macro("subeusa", -100 * log(fila_y(2025)$ptn_usa / fila_y(2017)$ptn_usa), 0)
macro("subeq", 100 * (fila_y(2025)$q - fila_y(2017)$q), 0)
guardar("datos")
cat("Datos OK:", nrow(tcr), "meses,", nrow(a), "años\n")
