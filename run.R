#!/usr/bin/env Rscript
# Punto de entrada: baja las fuentes, verifica los archivos originales, calcula la serie sustituta de Argus, la compara
# con la serie publicada y renderiza el informe de metodología (docs/index.html).
#
#   Rscript run.R                      # con red: baja EIA (XLS + cierre diario) y BCB, y todo lo demás
#   Rscript run.R --sin-red            # solo con los crudos versionados en datos/crudo/
#   Rscript run.R --hoy 2026-12-01     # otro corte (por omisión, hoy en La Paz)
#   Rscript run.R --sin-informe        # sin renderizar informe/metodologia.qmd
#   Rscript run.R --historico 2026-07-01 2026-12-01   # rellena cierres diarios desde la Wayback Machine (con red)

args <- commandArgs(trailingOnly = TRUE)
opcion <- function(nombre, n = 1) {
  i <- match(nombre, args)
  if (is.na(i)) NULL else args[i + seq_len(n)]
}

raiz <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else getwd()
})
setwd(raiz)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

crudo <- "datos/crudo"
hoy <- if (!is.null(opcion("--hoy"))) as.Date(opcion("--hoy")) else as.Date(format(Sys.time(), tz = "America/La_Paz"))

if (!"--sin-red" %in% args) {
  bajar_todo(crudo)
  if (!is.null(opcion("--historico", 2))) {
    h <- opcion("--historico", 2)
    historico_eia_diario(crudo, h[1], h[2])
  }
}

message("Verificando el sha256 de los crudos…")
v <- verificar_manifiesto(crudo)
if (!all(v$ok)) {
  print(v[!v$ok, c("archivo", "sha256", "sha256_actual")])
  stop("Hay crudos que no cuadran con su sha256 en datos/crudo/fuentes.csv")
}
message("  ", nrow(v), " crudos, todos con su sha256.")

message("Calculando la serie al ", hoy, "…")
res <- calcular(crudo, hoy)
b <- res$base
message(sprintf("  k = %.4f (k7 = %.4f, k120 = %.4f); EIA hasta %s (XLS) y %s (diaria)", b$k, b$k7, b$k120,
                res$eia$xls_hasta, res$eia$diaria_hasta))

dir.create("salida", showWarnings = FALSE)
utils::write.csv(res$filas, "salida/formula_diaria.csv", row.names = FALSE, na = "")
utils::write.csv(serie_diaria(res), "salida/serie_sustituta.csv", row.names = FALSE, na = "")
utils::write.csv(variantes_base(res$eia$golfo), "salida/base_k.csv", row.names = FALSE)
message("  salida/formula_diaria.csv (", nrow(res$filas), " días hábiles), salida/serie_sustituta.csv, salida/base_k.csv")

message("Concordancia con la serie publicada…")
cr <- crudos_como_referencia(crudo)
cc <- concordancia(res$filas)
utils::write.csv(cc, "salida/concordancia.csv", row.names = FALSE)
if (!cr$iguales) {
  message("  Aviso: los archivos originales ya no son los de la serie publicada (",
          paste(c(cr$distintos, cr$sobran), collapse = ", "),
          "). Las diferencias en los días recientes pueden venir de los datos nuevos.")
}
print(cc[, c("columna", "dias", "identicos", "max_dif", "tolerancia", "ok")], row.names = FALSE)
if (cr$iguales && !all(cc$ok)) stop("La serie no concuerda con la publicada con los mismos archivos originales.")

if (!"--sin-informe" %in% args) {
  message("Renderizando informe/metodologia.qmd…")
  Sys.setenv(SUSTITUTO_HOY = format(hoy))
  st <- system2("quarto", c("render", "informe/metodologia.qmd", "--quiet"))
  if (st != 0) stop("quarto render falló")
  dir.create("docs", showWarnings = FALSE)
  file.rename("informe/metodologia.html", "docs/index.html")
  message("  docs/index.html")
}
message("Listo.")
