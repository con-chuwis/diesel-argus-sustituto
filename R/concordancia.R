# Concordancia con la serie que publica Con Chuwis.
#
# `datos/referencia/serie_publicada.csv` es la serie diaria publicada (sustituto, promedios, tipos de cambio y
# precios de la fórmula) y `datos/referencia/crudos.csv`, el sha256 de los archivos originales con que se calculó.
# La comparación solo es estricta si los archivos de `datos/crudo/` son esos mismos: si se bajó una versión nueva de
# la EIA o del BCB, los días recientes pueden cambiar con toda razón.

# Tolerancias declaradas: media unidad de la última cifra publicada. En la práctica se pide igualdad exacta
# (diferencia 0) y la tolerancia solo absorbe el ruido de representación binaria al leer el CSV.
TOLERANCIAS <- c(
  argus_sustituto_usd_l = 0.00005, prom7_usd_l = 0.00005, prom100_usd_l = 0.00005, prom120_usd_l = 0.00005,
  tc_oficial_vigente = 0.00005, tc_7dias = 0.00005, tc_periodo100 = 0.00005,
  pr_vigente_simulado_usd_l = 0.00005, variacion_pct = 0.005,
  precio_formula = 0.005, precio_formula_min = 0.005, precio_formula_max = 0.005,
  precio_formula_sin_banda = 0.005, precio_formula_ra100 = 0.005, precio_formula_d120 = 0.005,
  precio_formula_norma = 0.005, precio_solo_mercado_g7 = 0.005, precio_solo_mercado_ra100 = 0.005,
  precio_solo_mercado_d120 = 0.005
)

leer_referencia <- function(dir = "datos/referencia") {
  x <- utils::read.csv(file.path(dir, "serie_publicada.csv"),
                       colClasses = c(fecha = "Date", cotizacion_hasta = "Date", banda_activada = "character"))
  x$banda_activada[is.na(x$banda_activada)] <- ""
  x
}

# ¿Los archivos de datos/crudo/ son los mismos con que se calculó la serie publicada?
crudos_como_referencia <- function(crudo = "datos/crudo", dir = "datos/referencia") {
  ref <- utils::read.csv(file.path(dir, "crudos.csv"), colClasses = "character")
  actual <- vapply(ref$archivo, function(a) {
    r <- file.path(crudo, a)
    if (file.exists(r)) sha256(leer_crudo(r)) else NA_character_
  }, character(1))
  diarios_aqui <- sort(list.files(file.path(crudo, "eia_diario")))
  diarios_ref <- sort(basename(ref$archivo[startsWith(ref$archivo, "eia_diario/")]))
  list(iguales = all(!is.na(actual) & actual == ref$sha256) && identical(diarios_aqui, diarios_ref),
       distintos = ref$archivo[is.na(actual) | actual != ref$sha256],
       sobran = setdiff(diarios_aqui, diarios_ref))
}

# Compara columna por columna en las fechas comunes. Devuelve una fila por columna con la diferencia máxima, cuántos
# valores son idénticos y si pasa la tolerancia.
concordancia <- function(filas, ref = leer_referencia()) {
  comunes <- intersect(as.character(filas$fecha), as.character(ref$fecha))
  a <- filas[match(comunes, as.character(filas$fecha)), ]
  b <- ref[match(comunes, as.character(ref$fecha)), ]
  out <- lapply(names(TOLERANCIAS), function(col) {
    d <- abs(a[[col]] - b[[col]])
    data.frame(columna = col, dias = length(d), identicos = sum(d < 1e-9), max_dif = max(d),
               tolerancia = TOLERANCIAS[[col]], ok = all(d <= TOLERANCIAS[[col]] + 1e-12))
  })
  extra <- data.frame(
    columna = c("cotizacion_hasta", "banda_activada"), dias = length(comunes),
    identicos = c(sum(a$cotizacion_hasta == b$cotizacion_hasta), sum(a$banda_activada == b$banda_activada)),
    max_dif = c(max(abs(as.numeric(a$cotizacion_hasta - b$cotizacion_hasta))), NA), tolerancia = 0,
    ok = c(all(a$cotizacion_hasta == b$cotizacion_hasta), all(a$banda_activada == b$banda_activada)))
  rbind(do.call(rbind, out), extra)
}
