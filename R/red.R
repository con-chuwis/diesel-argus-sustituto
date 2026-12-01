# Descargas con pausa entre peticiones, y cada archivo original guardado con su url, fecha de captura y sha256.

UA <- paste("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko)",
            "Chrome/131.0.0.0 Safari/537.36")
CABECERAS <- c(
  "User-Agent" = UA,
  "Accept" = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
  "Accept-Language" = "es-419,es;q=0.9"
)
PAUSA_S <- 3

.red <- new.env()
.red$ultima <- 0

# GET cortés: espera PAUSA_S entre peticiones y reintenta con espera creciente. Devuelve el cuerpo en `raw`.
bajar <- function(url, intentos = 3, timeout = 90) {
  error <- NULL
  for (i in seq_len(intentos)) {
    espera <- PAUSA_S - (as.numeric(Sys.time()) - .red$ultima)
    if (espera > 0) Sys.sleep(espera)
    h <- curl::new_handle(useragent = UA, timeout = timeout, followlocation = TRUE)
    curl::handle_setheaders(h, .list = as.list(CABECERAS[names(CABECERAS) != "User-Agent"]))
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
    .red$ultima <- as.numeric(Sys.time())
    if (inherits(r, "error")) {
      error <- conditionMessage(r)
    } else if (r$status_code != 200) {
      error <- paste("HTTP", r$status_code)
    } else if (length(r$content) == 0) {
      error <- "respuesta vacía"        # algunos servidores devuelven 200 vacío en fallos transitorios
    } else {
      return(r$content)
    }
    Sys.sleep(5 * i)
  }
  stop("No se pudo bajar ", url, ": ", error)
}

sha256 <- function(datos) digest::digest(datos, algo = "sha256", serialize = FALSE)

# Contenido original de un crudo (descomprime los .gz), para verificar su sha256.
leer_crudo <- function(ruta) leer_crudo_raw(readBin(ruta, "raw", file.info(ruta)$size))

# Quita la compresión gzip (la Wayback y algunos servidores mandan el HTML en gzip aunque no se pida).
leer_crudo_raw <- function(datos) {
  while (length(datos) > 2 && datos[1] == as.raw(0x1f) && datos[2] == as.raw(0x8b)) {
    datos <- memDecompress(datos, type = "gzip")
  }
  datos
}

# Último sha256 registrado en el manifiesto para un archivo (o NULL).
sha_ultimo <- function(manifiesto, archivo) {
  if (!file.exists(manifiesto)) return(NULL)
  m <- utils::read.csv(manifiesto, colClasses = "character", encoding = "UTF-8")
  m <- m[m$archivo == archivo, ]
  if (nrow(m) == 0) NULL else m$sha256[nrow(m)]
}

# Guarda el crudo (gzip si `comprimir`) y añade una línea al manifiesto con url, fecha de captura (UTC) y sha256 del
# contenido original. `destino` relativo a la carpeta del manifiesto.
guardar <- function(crudo, destino, datos, url, descripcion, comprimir = FALSE) {
  manifiesto <- file.path(crudo, "fuentes.csv")
  if (comprimir) destino <- paste0(destino, ".gz")
  ruta <- file.path(crudo, destino)
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  if (comprimir) {
    con <- gzfile(ruta, "wb", compression = 9)
    writeBin(datos, con)
    close(con)
  } else {
    writeBin(datos, ruta)
  }
  fila <- data.frame(archivo = destino, url = url,
                     fecha_captura = format(Sys.time(), "%Y-%m-%dT%H:%MZ", tz = "UTC"),
                     sha256 = sha256(datos), descripcion = descripcion)
  utils::write.table(fila, manifiesto, append = file.exists(manifiesto), sep = ",", row.names = FALSE,
                     col.names = !file.exists(manifiesto), qmethod = "double", fileEncoding = "UTF-8")
  invisible(ruta)
}

# Comprueba que cada crudo del manifiesto tenga el sha256 de su última línea. Devuelve un data.frame con el
# resultado; los que faltan o no cuadran quedan marcados.
verificar_manifiesto <- function(crudo) {
  m <- utils::read.csv(file.path(crudo, "fuentes.csv"), colClasses = "character", encoding = "UTF-8")
  m <- m[!duplicated(m$archivo, fromLast = TRUE), c("archivo", "fecha_captura", "sha256")]
  m$existe <- file.exists(file.path(crudo, m$archivo))
  m$sha256_actual <- vapply(seq_len(nrow(m)), function(i) {
    if (m$existe[i]) sha256(leer_crudo(file.path(crudo, m$archivo[i]))) else NA_character_
  }, character(1))
  m$ok <- m$existe & m$sha256_actual == m$sha256
  m
}
