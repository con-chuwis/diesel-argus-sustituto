# La serie sustituta de Argus y lo que la fórmula hace con ella cada día hábil.
#
# Sustituto central: EIA Golfo × k, en USD/L. Para cada día hábil de cálculo d se promedian las últimas n cotizaciones
# con fecha <= d − 1 (la cotización «al día anterior al cálculo», DS 5716 art. 3), con n = 7, 100 o 120 (la ventana),
# y se aplica la fórmula con su banda de ±5 %.

PRIMER_DIA <- as.Date("2026-09-19")      # primer día con el precio inicial de 17,95 (DS 5716)
CALCULO_INICIAL <- as.Date("2026-09-18")
PRECIO_INICIAL <- 17.95

# Una regla: cuántas cotizaciones y qué TC. `tramos`: data.frame(desde, ventana, tc) si cambió con el tiempo.
regla <- function(clave, ventana, tc, tramos = NULL) list(clave = clave, ventana = ventana, tc = tc, tramos = tramos)

REGLAS <- list(
  g7 = regla("g7", 7, "dias7"),            # RM 177/2026 y la infografía del Gobierno: 7 cotizaciones, TC de 7 días
  ra100 = regla("ra100", 100, "periodo"),  # RAN ANH 0048/2026: 100 cotizaciones, TC del periodo
  d120 = regla("d120", 120, "dias7"),      # lo que el Gobierno dice que usó para el 20,57: 120, TC de 7 días
  norma = regla("norma", 1, "dia", tramos = data.frame(   # lo que dice la norma en cada momento
    desde = as.Date(c("2026-10-02", "2026-11-09", "2026-11-11")), ventana = c(7, 100, 7),
    tc = c("dias7", "periodo", "dias7")))
)

regla_en <- function(r, calculo) {
  n <- r$ventana
  tc <- r$tc
  if (!is.null(r$tramos)) {
    for (i in seq_len(nrow(r$tramos))) {
      if (r$tramos$desde[i] <= calculo) {
        n <- r$tramos$ventana[i]
        tc <- r$tramos$tc[i]
      }
    }
  }
  list(n = n, tc = tc)
}

# Parámetros del desglose del Gobierno (30-nov): márgenes internos en Bs/L y costos de importación en USD/L.
margenes_bs <- function(g) g[["almacenaje"]] + g[["mayorista"]] + g[["estacion_servicio"]]
costos_publicados_usd <- function(g) {
  redondear((g[["premio"]] + g[["flete"]] + g[["costos_importacion"]]) / g[["tc_7dias_25nov"]], 4)
}

# Aplica la fórmula y la banda cada día hábil desde el primer día.
# `cotiz`: data.frame(fecha, valor) en USD/L. Con c_usd = NULL calibra los costos con el precio inicial («solo
# mercado»); si no, usa esos costos y el precio de partida es el que da la fórmula ese día.
simular <- function(r, cotiz, tco, dias, m_bs, c_usd = NULL) {
  r0n <- regla_en(r, CALCULO_INICIAL)
  r0 <- promedio_ultimas(cotiz, CALCULO_INICIAL - 1, r0n$n)
  pr0 <- redondear(r0$promedio, 4)
  tc0 <- tc_modo(r0n$tc, tco, CALCULO_INICIAL, r0$fechas)
  if (is.null(c_usd)) {
    c <- redondear(costos_implicitos(PRECIO_INICIAL, pr0, tc0, m_bs), 4)
    precio_vig <- PRECIO_INICIAL
  } else {
    c <- c_usd
    precio_vig <- precio_final(pr0, c, tc0, m_bs)
  }
  pr_vig <- pr0
  tc_precio <- tc0
  pendiente <- NULL
  filas <- vector("list", length(dias))
  for (i in seq_along(dias)) {
    d <- dias[i]
    if (!is.null(pendiente) && pendiente$desde <= d) {
      precio_vig <- pendiente$precio
      tc_precio <- pendiente$tc
      pendiente <- NULL
    }
    rn <- regla_en(r, d)
    p <- promedio_ultimas(cotiz, d - 1, rn$n)
    prom <- redondear(p$promedio, 4)
    tc <- tc_modo(rn$tc, tco, d, p$fechas)
    var <- variacion_pct(prom, pr_vig)
    b <- banda(var)
    filas[[i]] <- data.frame(fecha = d, cotizacion_hasta = max(p$fechas), promedio = prom, tc = tc,
                             pr_vigente = pr_vig, variacion = var, banda = b, precio = precio_vig,
                             precio_sin_banda = precio_final(prom, c, tc, m_bs))
    if (nzchar(b)) {
      pr_vig <- prom
      pendiente <- list(desde = d + 1, precio = precio_final(prom, c, tc, m_bs), tc = tc)
    }
  }
  list(regla = r$clave, pr0 = pr0, tc0 = tc0, c_usd = c, filas = do.call(rbind, filas))
}

# Todo el cálculo: la base k, las series de referencia y la tabla diaria (sustituto, promedios, tipos de cambio y
# precios de la fórmula con cada regla), con las columnas de la serie publicada.
calcular <- function(crudo = "datos/crudo", hoy = Sys.Date(), g = cifras_gobierno(), con_diaria = TRUE) {
  eia <- leer_eia(crudo, con_diaria)
  tco <- leer_tco_csv(file.path(crudo, "bcb", "tco.csv"))
  base <- estimar_base(eia$golfo, g)
  k <- base$k
  subs <- list(
    central = data.frame(fecha = eia$golfo$fecha, valor = eia$golfo$valor * k / GALON_L),
    golfo = data.frame(fecha = eia$golfo$fecha, valor = eia$golfo$valor / GALON_L),
    nyh = data.frame(fecha = eia$nyh$fecha, valor = eia$nyh$valor / GALON_L)
  )
  dias <- habiles(PRIMER_DIA, hoy)
  m_bs <- margenes_bs(g)
  c_pub <- costos_publicados_usd(g)

  pub <- lapply(REGLAS, function(r) simular(r, subs$central, tco, dias, m_bs, c_usd = c_pub))
  alt <- lapply(subs, function(s) simular(REGLAS$g7, s, tco, dias, m_bs, c_usd = c_pub)$filas$precio)
  cal <- lapply(REGLAS[c("g7", "ra100", "d120")], function(r) simular(r, subs$central, tco, dias, m_bs))

  p <- pub$g7$filas
  spot <- vapply(dias, function(d) {
    v <- subs$central$valor[subs$central$fecha <= d - 1]
    v[length(v)]
  }, numeric(1))
  rango <- do.call(cbind, alt)
  filas <- data.frame(
    fecha = dias,
    cotizacion_hasta = p$cotizacion_hasta,
    argus_sustituto_usd_l = redondear(spot, 4),
    prom7_usd_l = p$promedio,
    prom100_usd_l = pub$ra100$filas$promedio,
    prom120_usd_l = pub$d120$filas$promedio,
    tc_oficial_vigente = vapply(dias, function(d) tc_vigente(tco, d), numeric(1)),
    tc_7dias = round(p$tc, 4),
    tc_periodo100 = round(pub$ra100$filas$tc, 4),
    pr_vigente_simulado_usd_l = p$pr_vigente,
    variacion_pct = p$variacion,
    banda_activada = p$banda,
    precio_formula = p$precio,
    precio_formula_min = apply(rango, 1, min),
    precio_formula_max = apply(rango, 1, max),
    precio_formula_sin_banda = p$precio_sin_banda,
    precio_formula_ra100 = pub$ra100$filas$precio,
    precio_formula_d120 = pub$d120$filas$precio,
    precio_formula_norma = pub$norma$filas$precio,
    precio_solo_mercado_g7 = cal$g7$filas$precio,
    precio_solo_mercado_ra100 = cal$ra100$filas$precio,
    precio_solo_mercado_d120 = cal$d120$filas$precio
  )
  list(filas = filas, base = base, eia = eia, tco = tco, subs = subs, k = k, m_bs = m_bs, c_pub = c_pub,
       pub = pub, cal = cal, g = g, hoy = hoy)
}

# La serie sustituta diaria (una fila por cotización, no por día de cálculo), para publicar.
serie_diaria <- function(res, desde = as.Date("2025-01-01")) {
  g <- res$eia$golfo
  g <- g[g$fecha >= desde, ]
  nyh <- res$eia$nyh
  data.frame(
    fecha = g$fecha,
    fuente = ifelse(g$fecha > res$eia$xls_hasta, "EIA diaria (Today in Energy)", "EIA XLS"),
    eia_golfo_usd_gal = g$valor,
    eia_golfo_usd_l = round(g$valor / GALON_L, 6),
    argus_sustituto_usd_l = round(g$valor * res$k / GALON_L, 6),
    eia_nyh_usd_l = round(nyh$valor[match(g$fecha, nyh$fecha)] / GALON_L, 6)
  )
}
