# diesel-argus-sustituto

Metodología reproducible, en R, del **sustituto de Argus ULSD Colonial 62** que usa Con Chuwis para reconstruir la
fórmula del precio del diésel en Bolivia (DS 5716, con los DS 5741 y 5764 y la RM 177/2026 del Ministerio de
Hidrocarburos y Energías).

**Informe:** [`informe/metodologia.html`](informe/metodologia.html) (descárgalo o clona el repositorio y ábrelo en el navegador).

Argus es de pago y sus cotizaciones no se publican. Con Chuwis las sustituye por la serie pública de la EIA para el
mismo producto en el mismo mercado, el **ULSD spot de la Costa del Golfo de EE. UU.** (`EER_EPD2DXL0_PF4_RGC_DPG`),
multiplicada por una base **k = 0,9797** medida con las dos únicas cifras de Argus que publicó el Gobierno
(infografía del Ministerio de Hidrocarburos y Energías, 30-nov-2026):

| Cifra del Gobierno | Ventana | EIA Golfo, misma ventana | Base |
|---|---|---|---|
| 0,9935 USD/L, «promedio de las últimas 7 cotizaciones al 25/11» | 7 cotizaciones, 16 al 24-nov | 1,0187 USD/L | 0,9752 |
| 1,0983 USD/L, PR «marcado el 23/11 con el promedio de 120 días» | 120 cotizaciones, 3-jun al 20-nov | 1,1159 USD/L | 0,9842 |

k es la media de las dos. El código baja los datos de su origen, guarda cada archivo con su sha256, calcula la serie,
sus promedios de 7, 100 y 120 cotizaciones y lo que la fórmula hace con ellos cada día hábil, y comprueba que el
resultado sea idéntico a la serie que publica Con Chuwis: con los mismos archivos, **los 1.071 valores de los 51 días
hábiles del 19-sep al 1-dic-2026 coinciden**. El informe explica por qué la EIA Golfo, cómo se mide k y cuánta
incertidumbre tiene, la sensibilidad del precio a k y a la ventana, la cota alta con Nueva York y las limitaciones.

## Correrlo

Requisitos: R 4.1 o más (probado con 4.6.0) y [Quarto](https://quarto.org) 1.4 o más para el informe.

```bash
git clone https://github.com/con-chuwis/diesel-argus-sustituto.git
cd diesel-argus-sustituto
Rscript -e 'install.packages("renv"); renv::restore()'   # las versiones exactas de renv.lock
# o, sin renv: install.packages(c("curl", "digest", "ggplot2", "jsonlite", "knitr", "ragg", "readxl", "rmarkdown", "testthat"))

Rscript run.R --sin-red          # con los archivos de datos/crudo/: lo que se ve en el informe
Rscript run.R                    # baja de nuevo la EIA (XLS y cierre diario) y el BCB, y recalcula
Rscript -e 'testthat::test_dir("tests/testthat")'   # pruebas (sin red)
```

Opciones de `run.R`: `--sin-red`, `--hoy AAAA-MM-DD` (otro corte; por omisión, hoy en La Paz), `--sin-informe` e
`--historico DESDE HASTA` (recupera cierres diarios de la EIA desde la Wayback Machine). El informe se escribe en
`informe/metodologia.html`.

## Qué hay

| Ruta | Qué |
|---|---|
| `run.R` | Punto de entrada: bajar → verificar sha256 → calcular → comparar → informe |
| `R/red.R` | Descargas y manifiesto de archivos originales con sha256 |
| `R/fuentes.R` | Dónde está cada fuente y cómo se lee (XLS de la EIA, página diaria de la EIA, CSV del TCO del BCB) |
| `R/formula.R` | La fórmula: redondeo comercial a 4 y 2 decimales, promedios, tipo de cambio, banda |
| `R/base.R` | La base k y sus lecturas alternativas (120 días calendario, 100 cotizaciones) |
| `R/serie.R` | El sustituto, las ventanas de 7, 100 y 120 y la simulación diaria con banda |
| `R/concordancia.R` | Comparación con la serie publicada y tolerancias declaradas |
| `datos/crudo/` | Archivos originales: `eia/` (XLS), `eia_diario/` (página diaria, gzip), `bcb/tco.csv`; `fuentes.csv` con url, fecha de captura y sha256 del contenido |
| `datos/gobierno/` | Las cifras del Gobierno (`cifras.csv`) y las dos infografías, con su sha256 (`fuentes.csv`) |
| `datos/referencia/` | La serie que publica Con Chuwis (`serie_publicada.csv`) y el sha256 de los archivos originales con que se calculó (`crudos.csv`) |
| `salida/` | `formula_diaria.csv` (una fila por día de cálculo), `serie_sustituta.csv` (una por cotización), `base_k.csv`, `concordancia.csv` |
| `informe/metodologia.qmd` | El informe (fuente) y `informe/metodologia.html`, su versión renderizada |
| `tests/testthat/` | Pruebas: descargas y manifiesto, fórmula, fuentes, base k y concordancia |

## Concordancia

Tolerancia declarada: media unidad de la última cifra publicada (0,00005 en USD/L y Bs/USD; 0,005 en Bs/L y en puntos
porcentuales). Resultado al 1-dic-2026: diferencia 0 en las 21 columnas comparadas (sustituto, promedios de 7, 100 y
120, tipos de cambio, precio de referencia vigente, variación, banda y los precios de la fórmula con cada regla y con
los costos calibrados). La comparación solo es estricta si los archivos de `datos/crudo/` son los mismos con que se
calculó la serie publicada (`datos/referencia/crudos.csv`); con datos más nuevos, la prueba se salta y avisa.

## Licencia

El código, bajo [MIT](LICENSE). El informe, los textos y los datos derivados, bajo
[CC BY 4.0](LICENSE-datos). Fuentes: EIA (precios spot de Refinitiv/LSEG), Banco Central de Bolivia y Ministerio de
Hidrocarburos y Energías de Bolivia.
