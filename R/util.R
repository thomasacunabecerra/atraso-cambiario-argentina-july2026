# Exporta cada resultado como macro de LaTeX: el informe nunca transcribe números a mano.
.mac <- character()
macro <- function(nombre, x, dec = 2) {
  s <- formatC(as.numeric(x), format = "f", digits = dec, decimal.mark = "{,}")
  if (grepl("^-0[{},0]*$", s)) s <- sub("-", "", s)
  .mac <<- c(.mac, sprintf("\\newcommand{\\%s}{\\ensuremath{%s}}", nombre, s))
}
guardar <- function(f) { writeLines(.mac, paste0("resultados/", f, ".tex")); cat(.mac, sep = "\n") }
