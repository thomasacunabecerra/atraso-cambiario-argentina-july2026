#!/usr/bin/env bash
# Reproduce datos, resultados, figuras e informe (unos minutos). Requiere R y LaTeX.
set -e; cd "$(dirname "$0")"; export LC_ALL=C.UTF-8
for s in 01_datos 02_cointegracion 03_estar 04_madf 05_desvios 06_graficos; do echo "== $s"; Rscript "R/$s.R"; done
mkdir -p informe/resultados && cp resultados/*.tex informe/resultados/
cd informe && pdflatex -interaction=nonstopmode informe.tex && pdflatex -interaction=nonstopmode informe.tex
