# La fórmula del DS 5716 (con los DS 5741 y 5764 y la RM 177/2026), en funciones puras y sin red.
#
# Ecuación (1) del art. 3:  PDiésel [USD/L, neto de IVA] = CEP + CTrans + CAlm + CInsp + CFin + CAd + OCL
# Ecuación (2):             CEP = PR + PRE
# Todo con 4 decimales en USD/L; se pasa a Bs/L con el tipo de cambio oficial, se le suma el IVA «por dentro»
# (13 %, Ley 843, art. 15) y el precio final va con 2 decimales (art. 3.IV). Banda (art. 4): si la variación
# porcentual (con 2 decimales) entre el promedio de Argus y el PR vigente sale de ±5 %, el promedio pasa a ser el PR
# nuevo y rige al día siguiente del cálculo.

GALON_L <- 3.785411784   # litros por galón estadounidense (definición exacta)
IVA <- 0.13
BANDA_PCT <- 5.0
TC_FIJO_ANTERIOR <- 6.96 # tipo de cambio oficial fijo hasta el 26-jun-2026

# Redondeo comercial (mitad hacia arriba, lejos del cero en los empates) sobre la representación decimal más corta
# del número, como `Decimal(repr(x)).quantize(..., ROUND_HALF_UP)` en Python. round() de R redondea al par en los
# empates y trabaja con el valor binario: 0,12345 → 0,1234 o 0,1235 según el caso. La ANH y el decreto redondean
# «a 4 decimales» como se hace a mano, y eso es lo que hace esta función.
redondear <- function(x, decimales) {
  vapply(x, redondear1, numeric(1), k = decimales, USE.NAMES = FALSE)
}

redondear1 <- function(v, k) {
  if (is.na(v) || !is.finite(v)) return(v)
  if (v == 0) return(0)
  # dígitos de la representación más corta que vuelve exactamente al mismo double (15 a 17 cifras)
  for (d in 15:17) {
    s <- sprintf("%.*e", d - 1, abs(v))
    if (as.numeric(s) == abs(v)) break
  }
  partes <- strsplit(s, "e", fixed = TRUE)[[1]]
  digitos <- strsplit(sub(".", "", partes[1], fixed = TRUE), "")[[1]]
  digitos <- sub("0+$", "", paste(digitos, collapse = ""))      # sin ceros a la derecha
  digitos <- strsplit(if (nzchar(digitos)) digitos else "0", "")[[1]]
  e <- as.integer(partes[2])                                    # v = 0.d1d2d3… × 10^(e+1)
  conservar <- e + 1 + k                                        # dígitos que quedan a la izquierda del corte
  if (conservar >= length(digitos)) return(v)                   # ya tiene k decimales o menos: exacto
  if (conservar < 0) return(0)
  n <- if (conservar == 0) 0 else as.numeric(paste(digitos[seq_len(conservar)], collapse = ""))
  sube <- as.integer(digitos[conservar + 1]) >= 5
  sign(v) * (n + sube) / 10^k
}

# Suma de izquierda a derecha en doble precisión, como sum() de Python. La sum() de R acumula en doble extendida y
# puede diferir en el último bit; con promedios que luego se redondean a 4 decimales casi nunca importa, pero la
# concordancia con la serie publicada se quiere exacta.
suma <- function(x) {
  s <- 0
  for (v in x) s <- s + v
  s
}

# Precio final en Bs/L (2 decimales) a partir del PR, los costos en USD/L, el TC y los márgenes en Bs/L (art. 3).
precio_final <- function(pr, c_usd, tc, m_bs, iva = IVA) {
  usd <- redondear(pr + c_usd, 4)
  neto_bs <- usd * tc + m_bs
  redondear(neto_bs / (1 - iva), 2)
}

# Costos de importación en USD/L que hacen falta para que la fórmula dé `precio` (inversa de precio_final).
costos_implicitos <- function(precio, pr, tc, m_bs, iva = IVA) {
  (precio * (1 - iva) - m_bs) / tc - pr
}

# Variación porcentual del promedio frente al PR vigente, con 2 decimales (art. 4.I; la lectura de la infografía
# del Gobierno: 0,9935 / 1,0983 − 1 = −9,5 %).
variacion_pct <- function(promedio, pr_vigente) {
  redondear((promedio / pr_vigente - 1) * 100, 2)
}

banda <- function(variacion, umbral = BANDA_PCT) {
  if (variacion > umbral) "alza" else if (variacion < -umbral) "baja" else ""
}

# Promedio de las últimas `n` cotizaciones con fecha <= `hasta`. `serie`: data.frame(fecha, valor) ordenado.
# Devuelve list(promedio, fechas) o NULL si no hay `n` cotizaciones.
promedio_ultimas <- function(serie, hasta, n) {
  previas <- serie[serie$fecha <= hasta, , drop = FALSE]
  if (nrow(previas) < n) return(NULL)
  ultimas <- utils::tail(previas, n)
  list(promedio = suma(ultimas$valor) / n, fechas = ultimas$fecha)
}

# Tipo de cambio oficial vigente un día: el TCO del BCB (desde el 27-jun-2026) o el fijo anterior.
# `tco`: data.frame(fecha, tco) ordenado por fecha (un día de vigencia por fila).
tc_vigente <- function(tco, dia, antes = TC_FIJO_ANTERIOR) {
  i <- findInterval(as.numeric(dia), as.numeric(tco$fecha))
  if (i == 0) antes else tco$tco[i]
}

# Promedio del TC vigente en los `dias` días calendario anteriores al día del cálculo (DS 5741: «últimos siete
# días»). Con 7 reproduce el 11,75 que el Gobierno usó el 25-nov.
tc_promedio_dias <- function(tco, calculo, dias = 7, antes = TC_FIJO_ANTERIOR) {
  suma(vapply(seq_len(dias), function(i) tc_vigente(tco, calculo - i, antes), numeric(1))) / dias
}

# Promedio del TC vigente en las fechas de las cotizaciones usadas (RAN ANH 0048/2026 y 0050/2026).
tc_promedio_fechas <- function(tco, fechas, antes = TC_FIJO_ANTERIOR) {
  suma(vapply(seq_along(fechas), function(i) tc_vigente(tco, fechas[i], antes), numeric(1))) / length(fechas)
}

tc_modo <- function(modo, tco, calculo, fechas) {
  switch(modo,
         periodo = tc_promedio_fechas(tco, fechas),
         dia = tc_vigente(tco, calculo),
         dias7 = tc_promedio_dias(tco, calculo, 7),
         stop("modo de TC desconocido: ", modo))
}
