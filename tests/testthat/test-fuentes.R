test_that("los cierres diarios de la EIA son el XLS redondeado a 2 decimales (a medio centavo como mucho)", {
  # La página diaria publica 2 decimales y el XLS 3: la diferencia no pasa de 0,005 USD/galón. En los empates
  # (x,xx5 en el XLS) la página a veces sube y a veces baja: redondea un valor con más decimales que el XLS.
  e <- leer_eia(CRUDO)
  for (z in c("golfo", "nyh")) {
    d <- e[[paste0("diaria_", z)]]
    x <- e[[paste0("xls_", z)]]
    comunes <- merge(d, x, by = "fecha", suffixes = c("_diaria", "_xls"))
    expect_gt(nrow(comunes), 50)
    expect_true(all(abs(comunes$valor_xls - comunes$valor_diaria) <= 0.005 + 1e-9), info = z)
  }
})

test_that("el XLS manda y la página diaria solo rellena lo posterior", {
  e <- leer_eia(CRUDO)
  expect_true(all(diff(e$golfo$fecha) > 0))
  despues <- e$golfo[e$golfo$fecha > e$xls_hasta, ]
  expect_equal(despues$valor, e$diaria_golfo$valor[e$diaria_golfo$fecha > e$xls_hasta])
})

test_that("la base k es 0,9797 y sale de las dos cifras del Gobierno", {
  e <- leer_eia(CRUDO)
  b <- estimar_base(e$golfo, GOB)
  expect_equal(round(b$k7, 4), 0.9752)
  expect_equal(round(b$k120, 4), 0.9842)
  expect_equal(round(b$k, 4), 0.9797)
  expect_equal(b$b7$cotizaciones, 7)
  expect_equal(b$b120$cotizaciones, 120)
})
