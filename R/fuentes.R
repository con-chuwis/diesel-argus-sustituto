# Fuentes públicas: dónde están, cómo se bajan y cómo se leen.
#
# - EIA, ULSD spot (USD/galón): Costa del Golfo `EER_EPD2DXL0_PF4_RGC_DPG` (el sustituto) y Puerto de Nueva York
#   `EER_EPD2DXL0_PF4_Y35NY_DPG` (cota alta). El XLS histórico se publica con ~1 semana de rezago y manda.
# - EIA, «Today in Energy — Daily Prices»: el cierre del día hábil anterior (datos de Refinitiv/LSEG); rellena los
#   días posteriores a la última fecha del XLS. Hacia atrás, las capturas de la Wayback Machine.
# - BCB, tipo de cambio oficial (TCO), CSV por fecha de corte y vigencia, desde el 26-jun-2026.

EIA_SERIES <- c(golfo = "EER_EPD2DXL0_PF4_RGC_DPG", nyh = "EER_EPD2DXL0_PF4_Y35NY_DPG")
EIA_NOMBRES <- c(golfo = "ULSD spot Costa del Golfo de EE. UU. (USD/galón)",
                 nyh = "ULSD spot Puerto de Nueva York (USD/galón)")
eia_url <- function(serie) sprintf("https://www.eia.gov/dnav/pet/hist_xls/%sd.xls", serie)
eia_pagina <- function(serie) sprintf("https://www.eia.gov/dnav/pet/hist/LeafHandler.ashx?n=PET&s=%s&f=D", serie)

EIA_DIARIO_URL <- "https://www.eia.gov/todayinenergy/prices.php"
EIA_DIARIO_FUENTE <- "EIA, Today in Energy (Daily Prices), con datos de Refinitiv (LSEG)"
ZONAS <- c("NY Harbor" = "nyh", "Gulf Coast" = "golfo", "Los Angeles" = "la")
CDX <- "https://web.archive.org/cdx/search/cdx"

TCO_PAGINA <- "https://www.bcb.gob.bo/bcb_tco_publico_detalle_historico.php"
tco_url <- function(desde, hasta) {
  sprintf("https://www.bcb.gob.bo/bcb_tco_publico_descargar_csv.php?desde=%s&hasta=%s", desde, hasta)
}

serie_vacia <- function() data.frame(fecha = as.Date(character()), valor = numeric())

# --- Lectores (sin red) ------------------------------------------------------------------------------------------

# Hoja «Data 1» del XLS diario de la EIA: dos columnas (fecha, valor) desde la fila 4.
leer_eia_xls <- function(ruta) {
  x <- suppressWarnings(readxl::read_excel(ruta, sheet = "Data 1", skip = 3, col_names = c("fecha", "valor"),
                                           col_types = c("date", "numeric")))
  x <- x[!is.na(x$fecha) & !is.na(x$valor), ]
  out <- data.frame(fecha = as.Date(x$fecha), valor = as.numeric(x$valor))
  out[order(out$fecha), ]
}

texto_html <- function(pagina) {
  t <- gsub("<(script|style)\\b.*?</\\1>", " ", pagina, perl = TRUE, ignore.case = TRUE)
  t <- gsub("<[^>]+>", " ", t, perl = TRUE)
  ent <- c("&nbsp;" = " ", "&#160;" = " ", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'",
           "&#36;" = "$", "&amp;" = "&")
  for (e in names(ent)) t <- gsub(e, ent[[e]], t, fixed = TRUE)
  trimws(gsub("[[:space:] ]+", " ", t, perl = TRUE))
}

# Fecha del cierre y ULSD («Low-Sulfur Diesel») en USD/galón por zona, o NULL si la página no trae la tabla.
leer_eia_diario_pagina <- function(pagina) {
  t <- texto_html(pagina)
  m <- regexpr("Wholesale Spot Petroleum Prices,\\s*(\\d{1,2})/(\\d{1,2})/(\\d{2,4})\\s*Close", t, perl = TRUE)
  if (m < 0) return(NULL)
  ini <- attr(m, "capture.start")[1, ]
  lar <- attr(m, "capture.length")[1, ]
  g <- as.integer(substring(t, ini, ini + lar - 1))
  anio <- if (g[3] < 100) g[3] + 2000L else g[3]
  out <- list(fecha = as.Date(sprintf("%04d-%02d-%02d", anio, g[1], g[2])))
  resto <- substring(t, m + attr(m, "match.length"))
  i <- regexpr("Low-Sulfur Diesel", resto, fixed = TRUE)
  if (i < 0) return(NULL)
  bloque <- substring(resto, i)
  fin <- regexpr("Propane|Retail Petroleum|Financial Indicators", bloque, perl = TRUE)
  bloque <- if (fin > 0) substring(bloque, 1, fin - 1) else substring(bloque, 1, 400)
  for (zona in names(ZONAS)) {
    z <- regmatches(bloque, regexec(paste0(zona, "\\s+(\\d+\\.\\d+|NA)\\b"), bloque, perl = TRUE))[[1]]
    if (length(z) == 2 && z[2] != "NA") out[[ZONAS[[zona]]]] <- as.numeric(z[2])
  }
  if (length(out) > 1) out else NULL
}

# Todas las capturas guardadas → list(golfo, nyh, la), cada una data.frame(fecha, valor) en USD/galón.
# Si dos capturas traen el mismo cierre, vale la última por nombre de archivo.
leer_eia_diario <- function(carpeta) {
  archivos <- sort(list.files(carpeta, pattern = "\\.html", full.names = TRUE))
  por_fecha <- list()
  for (a in archivos) {
    fila <- leer_eia_diario_pagina(rawToChar(leer_crudo(a)))
    if (!is.null(fila)) por_fecha[[format(fila$fecha)]] <- fila
  }
  out <- lapply(stats::setNames(nm = unname(ZONAS)), function(z) {
    f <- sort(names(por_fecha))
    v <- vapply(f, function(k) if (is.null(por_fecha[[k]][[z]])) NA_real_ else por_fecha[[k]][[z]], numeric(1))
    s <- data.frame(fecha = as.Date(f), valor = unname(v))
    s[!is.na(s$valor), , drop = FALSE]
  })
  out
}

# Serie del XLS (manda: 4 decimales y revisada) más los cierres diarios posteriores a su última fecha.
combinar <- function(xls, diaria) {
  if (nrow(xls) == 0) return(diaria[order(diaria$fecha), ])
  extra <- diaria[diaria$fecha > max(xls$fecha), , drop = FALSE]
  out <- rbind(xls[order(xls$fecha), ], extra[order(extra$fecha), ])
  rownames(out) <- NULL
  out
}

# Golfo y Nueva York en USD/galón (XLS + cierres diarios), con las fechas de corte de cada fuente.
# `con_diaria = FALSE`: solo el XLS (una semana de rezago), para medir qué aporta la página diaria.
leer_eia <- function(crudo, con_diaria = TRUE) {
  xls <- lapply(EIA_SERIES, function(s) {
    r <- file.path(crudo, "eia", paste0(s, "d.xls"))
    if (file.exists(r)) leer_eia_xls(r) else serie_vacia()
  })
  carpeta <- file.path(crudo, "eia_diario")
  diaria <- if (con_diaria && dir.exists(carpeta)) leer_eia_diario(carpeta) else list(golfo = serie_vacia(), nyh = serie_vacia())
  list(golfo = combinar(xls$golfo, diaria$golfo), nyh = combinar(xls$nyh, diaria$nyh),
       xls_golfo = xls$golfo, diaria_golfo = diaria$golfo, diaria_nyh = diaria$nyh, xls_nyh = xls$nyh,
       xls_hasta = if (nrow(xls$golfo)) max(xls$golfo$fecha) else NA,
       diaria_hasta = if (nrow(diaria$golfo)) max(diaria$golfo$fecha) else NA)
}

# Fechas mínima y máxima del formulario de descarga del TCO.
rango_tco <- function(pagina) {
  d <- regmatches(pagina, regexec('name="desde"[^>]*min="([\\d-]+)"', pagina, perl = TRUE))[[1]]
  h <- regmatches(pagina, regexec('name="hasta"[^>]*max="([\\d-]+)"', pagina, perl = TRUE))[[1]]
  if (length(d) < 2 || length(h) < 2) stop("No encuentro el rango de fechas en la página del TCO")
  c(d[2], h[2])
}

# CSV del BCB: por cada fecha de corte, filas de operaciones y una fila «TCO» con el TCO por banco y, al final, el
# del total de bancos (el oficial). Devuelve data.frame(fecha = día de vigencia, tco), ordenado.
leer_tco_csv <- function(ruta) {
  lineas <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
  lineas[1] <- sub("^﻿", "", lineas[1])
  dias <- list()
  for (l in lineas) {
    c <- strsplit(l, ";", fixed = TRUE)[[1]]
    if (length(c) > 3 && c[3] == "TCO") {
      valores <- trimws(c[4:length(c)])
      valores <- valores[!valores %in% c("", "-")]
      if (!length(valores)) next
      tco <- as.numeric(sub(",", ".", gsub(".", "", valores[length(valores)], fixed = TRUE), fixed = TRUE))
      f <- as.Date(regmatches(c[2], gregexpr("\\d{4}-\\d{2}-\\d{2}", c[2]))[[1]])
      for (d in seq(f[1], f[length(f)], by = "day")) dias[[format(as.Date(d, origin = "1970-01-01"))]] <- tco
    }
  }
  out <- data.frame(fecha = as.Date(names(dias)), tco = unlist(dias, use.names = FALSE))
  out[order(out$fecha), ]
}

# --- Descargas (con red) -----------------------------------------------------------------------------------------

# XLS de la EIA (Golfo y Nueva York): se guarda solo si cambió.
bajar_eia <- function(crudo) {
  for (clave in names(EIA_SERIES)) {
    s <- EIA_SERIES[[clave]]
    destino <- file.path("eia", paste0(s, "d.xls"))
    datos <- bajar(eia_url(s))
    if (!identical(sha256(datos), sha_ultimo(file.path(crudo, "fuentes.csv"), destino))) {
      guardar(crudo, destino, datos, eia_url(s), sprintf("EIA, %s, diario", EIA_NOMBRES[[clave]]))
      message("  EIA ", clave, ": nueva versión")
    } else {
      message("  EIA ", clave, ": sin cambios")
    }
  }
}

ya_guardado <- function(carpeta, fecha) length(list.files(carpeta, pattern = paste0("^", fecha, ".*\\.html"))) > 0

# La página «Today in Energy» de hoy: guarda el crudo si trae un cierre que aún no está.
capturar_eia_diario <- function(crudo) {
  datos <- leer_crudo_raw(bajar(EIA_DIARIO_URL))
  fila <- leer_eia_diario_pagina(rawToChar(datos))
  if (is.null(fila)) {
    message("  EIA diaria: la página no trajo la tabla")
  } else if (!ya_guardado(file.path(crudo, "eia_diario"), fila$fecha)) {
    guardar(crudo, file.path("eia_diario", paste0(format(fila$fecha), ".html")), datos, EIA_DIARIO_URL,
            sprintf("%s: ULSD spot del cierre del %s (USD/galón)", EIA_DIARIO_FUENTE, format(fila$fecha)),
            comprimir = TRUE)
    message("  EIA diaria: cierre nuevo del ", format(fila$fecha))
  } else {
    message("  EIA diaria: el cierre del ", format(fila$fecha), " ya estaba")
  }
  invisible(fila)
}

# Rellena hacia atrás con las capturas de la Wayback Machine (una por día, al ritmo de `bajar`).
historico_eia_diario <- function(crudo, desde, hasta) {
  cdx <- sprintf("%s?url=eia.gov/todayinenergy/prices.php&from=%s&to=%s&output=json&filter=statuscode:200&collapse=timestamp:8",
                 CDX, format(as.Date(desde), "%Y%m%d"), format(as.Date(hasta), "%Y%m%d"))
  filas <- jsonlite::fromJSON(rawToChar(bajar(cdx)))
  nuevas <- 0
  if (is.null(dim(filas)) || nrow(filas) < 2) return(invisible(0))
  for (i in 2:nrow(filas)) {
    ts <- filas[i, 2]
    url <- sprintf("https://web.archive.org/web/%sid_/%s", ts, EIA_DIARIO_URL)
    datos <- leer_crudo_raw(bajar(url))
    fila <- leer_eia_diario_pagina(rawToChar(datos))
    if (is.null(fila) || ya_guardado(file.path(crudo, "eia_diario"), fila$fecha)) next
    guardar(crudo, file.path("eia_diario", paste0(format(fila$fecha), ".html")), datos, url,
            sprintf("%s, captura de la Wayback Machine (%s): ULSD spot del cierre del %s (USD/galón)",
                    EIA_DIARIO_FUENTE, ts, format(fila$fecha)), comprimir = TRUE)
    nuevas <- nuevas + 1
  }
  message("  Wayback: ", nuevas, " cierres nuevos")
  invisible(nuevas)
}

# TCO del BCB: lee el rango del formulario y baja el CSV completo; se guarda solo si cambió.
bajar_tco <- function(crudo) {
  pagina <- rawToChar(bajar(TCO_PAGINA))
  Encoding(pagina) <- "UTF-8"
  r <- rango_tco(pagina)
  url <- tco_url(r[1], r[2])
  datos <- bajar(url)
  if (!identical(sha256(datos), sha_ultimo(file.path(crudo, "fuentes.csv"), "bcb/tco.csv"))) {
    guardar(crudo, "bcb/tco.csv", datos, url,
            sprintf("BCB, tipo de cambio oficial (TCO) por fecha de corte y vigencia, %s a %s", r[1], r[2]))
    message("  BCB TCO: nueva versión (hasta ", r[2], ")")
  } else {
    message("  BCB TCO: sin cambios")
  }
}

bajar_todo <- function(crudo) {
  message("Bajando fuentes (UA de Chrome común, pausa de ", PAUSA_S, " s)…")
  bajar_eia(crudo)
  tryCatch(capturar_eia_diario(crudo),
           error = function(e) message("  EIA diaria: no se pudo bajar (", conditionMessage(e), ")"))
  bajar_tco(crudo)
}
