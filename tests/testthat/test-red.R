test_that("las cabeceras son las de un navegador y la pausa entre peticiones es de al menos 3 s", {
  expect_true(startsWith(CABECERAS[["User-Agent"]], "Mozilla/5.0"))
  expect_setequal(names(CABECERAS), c("User-Agent", "Accept", "Accept-Language"))
  expect_gte(PAUSA_S, 3)
})

test_that("cada crudo cuadra con el sha256 de su manifiesto", {
  v <- verificar_manifiesto(CRUDO)
  expect_true(all(v$ok), info = paste(v$archivo[!v$ok], collapse = ", "))
})

test_that("guardar deja el crudo (también en gzip) y su línea en el manifiesto, y verificar lo reconoce", {
  crudo <- tempfile("crudo")
  dir.create(crudo)
  on.exit(unlink(crudo, recursive = TRUE))
  html <- charToRaw("<html>Wholesale Spot Petroleum Prices, 11/30/26 Close Low-Sulfur Diesel NY Harbor 3.74 Gulf Coast 3.56 Propane</html>")
  guardar(crudo, "eia_diario/2026-11-30.html", html, "https://example.org/", "prueba", comprimir = TRUE)
  guardar(crudo, "bcb/x.csv", charToRaw("a;b\n"), "https://example.org/x", "prueba")
  v <- verificar_manifiesto(crudo)
  expect_equal(v$archivo, c("eia_diario/2026-11-30.html.gz", "bcb/x.csv"))
  expect_true(all(v$ok))
  expect_equal(sha_ultimo(file.path(crudo, "fuentes.csv"), "bcb/x.csv"), sha256(charToRaw("a;b\n")))
  d <- leer_eia_diario(file.path(crudo, "eia_diario"))
  expect_equal(d$golfo$valor, 3.56)
  expect_equal(d$nyh$fecha, as.Date("2026-11-30"))
})
