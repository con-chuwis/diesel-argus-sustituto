# La base Argus/EIA (k): cuánto hay que multiplicar la EIA Golfo para llegar a Argus ULSD Colonial 62.
#
# Argus es de pago y el Gobierno publicó solo dos de sus cifras (infografía del Ministerio de Hidrocarburos, 30-nov-2026,
# `datos/gobierno/`):
#   - 0,9935 USD/L: «promedio de las últimas 7 cotizaciones … al 25/11/2026» → el cálculo del 25-nov usa las
#     cotizaciones hasta el día anterior, el 24-nov (la regla de la RM 177/2026).
#   - 1,0983 USD/L: PR vigente «marcado el 23/11 con el promedio de 120 días» → cálculo del lunes 23-nov, con las
#     cotizaciones hasta el viernes 20-nov.
# Cada cifra, dividida por el promedio de la EIA Golfo en la misma ventana (en USD/L), da una base; k es su media.

cifras_gobierno <- function(ruta = "datos/gobierno/cifras.csv") {
  x <- utils::read.csv(ruta, encoding = "UTF-8")
  stats::setNames(x$valor, x$clave)
}

# Una base: cifra de Argus del Gobierno / promedio de la EIA Golfo (USD/galón → USD/L) de las `n` cotizaciones hasta
# `hasta`. Con `dias_calendario`, la ventana son las cotizaciones de los `dias_calendario` días hasta `hasta`.
una_base <- function(golfo, argus_usd_l, hasta, n = NULL, dias_calendario = NULL) {
  if (!is.null(dias_calendario)) {
    v <- golfo[golfo$fecha <= hasta & golfo$fecha > hasta - dias_calendario, ]
    p <- list(promedio = suma(v$valor) / nrow(v), fechas = v$fecha)
  } else {
    p <- promedio_ultimas(golfo, hasta, n)
  }
  eia_l <- p$promedio / GALON_L
  data.frame(argus_usd_l = argus_usd_l, eia_usd_l = eia_l, k = argus_usd_l / eia_l,
             cotizaciones = length(p$fechas), desde = min(p$fechas), hasta = max(p$fechas))
}

# La base central y sus dos componentes. `golfo` en USD/galón.
estimar_base <- function(golfo, g = cifras_gobierno()) {
  b7 <- una_base(golfo, g[["promedio_7_al_25nov"]], as.Date("2026-11-24"), n = 7)
  b120 <- una_base(golfo, g[["pr_vigente_23nov"]], as.Date("2026-11-20"), n = 120)
  list(k = (b7$k + b120$k) / 2, k7 = b7$k, k120 = b120$k, b7 = b7, b120 = b120)
}

# Las lecturas posibles de las dos cifras: es la tabla de incertidumbre de k del informe.
variantes_base <- function(golfo, g = cifras_gobierno()) {
  filas <- list(
    "7 cotizaciones hasta el 24-nov (central)" =
      una_base(golfo, g[["promedio_7_al_25nov"]], as.Date("2026-11-24"), n = 7),
    "7 cotizaciones hasta el 25-nov (si «al 25/11» incluye ese día)" =
      una_base(golfo, g[["promedio_7_al_25nov"]], as.Date("2026-11-25"), n = 7),
    "120 cotizaciones hasta el 20-nov (central)" =
      una_base(golfo, g[["pr_vigente_23nov"]], as.Date("2026-11-20"), n = 120),
    "120 días calendario hasta el 22-nov" =
      una_base(golfo, g[["pr_vigente_23nov"]], as.Date("2026-11-22"), dias_calendario = 120),
    "100 cotizaciones hasta el 20-nov (RAN 0048)" =
      una_base(golfo, g[["pr_vigente_23nov"]], as.Date("2026-11-20"), n = 100)
  )
  out <- do.call(rbind, filas)
  out$lectura <- names(filas)
  rownames(out) <- NULL
  out[, c("lectura", setdiff(names(out), "lectura"))]
}
