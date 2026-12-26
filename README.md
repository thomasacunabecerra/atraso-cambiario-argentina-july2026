# ¿Hay atraso cambiario en Argentina?

Trabajo aplicado sobre el tipo de cambio real de equilibrio, 1997-2026. **[Leer el informe (PDF)](informe/informe.pdf)**

| Enfoque | Muestra | Resultado |
|---|---|---|
| Balassa-Samuelson, Engle-Granger | Argentina-EEUU, anual 2004-2025 | Sin cointegración; la productividad tiene signo contrario al teórico |
| ESTAR | ITCRM mensual, 354 obs. | No se rechaza linealidad; parámetros no identificados |
| MADF (SUR + bootstrap) | 4 TCR bilaterales mensuales | Rechaza raíz unitaria conjunta en torno al 10% |
| Desvío de la media vs. FMI | 2024 y 2025 | Peso apreciado; la magnitud depende de la referencia |

## Reproducir

```bash
bash correr_todo.sh
```

Requiere R (`readxl`, `tseries`, `sandwich`, `lmtest`, `ggplot2`) y LaTeX. Los scripts de `R/` van numerados en orden de ejecución. Los números de las tablas del informe con estimaciones propias se exportan desde R.

## Datos

En `datos/crudos/`, tal como se descargaron en julio de 2026: BCRA (ITCRM), INDEC (VAB por rama), OEDE-SIPA (empleo registrado), BLS vía FRED (OPHMFG, OPHNFB) y Banco Mundial (NE.CON.GOVT.ZS). Cada fuente conserva sus propias condiciones de uso.

## Autor

Thomas J. Acuña Becerra, Facultad de Ciencias Económicas, UNC. Código desarrollado con asistencia de IA (Claude).

## Licencia

El código (`R/` y `correr_todo.sh`) se distribuye bajo licencia MIT.
El informe es © 2026 Thomas J. Acuña Becerra, todos los derechos reservados.
Los datos pertenecen a sus fuentes y conservan sus propias condiciones de uso.
