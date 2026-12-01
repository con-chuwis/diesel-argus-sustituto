# Con los mismos archivos originales, el cálculo tiene que dar exactamente la serie que publica Con Chuwis
# (datos/referencia/serie_publicada.csv); la tolerancia, media unidad de la última cifra, solo absorbe el ruido de
# leer el CSV.
test_that("la serie concuerda con la publicada", {
  cr <- crudos_como_referencia(CRUDO, file.path(RAIZ, "datos", "referencia"))
  skip_if_not(cr$iguales, "los archivos originales ya no son los de la serie publicada")
  ref <- leer_referencia(file.path(RAIZ, "datos", "referencia"))
  old <- setwd(RAIZ)
  on.exit(setwd(old))
  res <- calcular(CRUDO, max(ref$fecha), GOB)
  cc <- concordancia(res$filas, ref)
  expect_true(all(cc$ok), info = paste(cc$columna[!cc$ok], collapse = ", "))
  expect_equal(nrow(res$filas), nrow(ref))
  expect_true(all(cc$identicos == cc$dias))
})
