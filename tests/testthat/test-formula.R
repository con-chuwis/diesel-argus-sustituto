test_that("redondear es mitad hacia arriba sobre el decimal, no al par ni sobre el binario", {
  expect_equal(redondear(0.12345, 4), 0.1235)      # round() de R da 0,1234 (0,12345 es 0,123449999… en binario)
  expect_equal(redondear(2.675, 2), 2.68)          # round() da 2,67
  expect_equal(redondear(-2.345, 2), -2.35)        # empates lejos del cero, como ROUND_HALF_UP de Python
  expect_equal(redondear(1.0983, 4), 1.0983)
  expect_equal(redondear(0.00004, 4), 0)
})

test_that("la fórmula reproduce el 18,86 con los costos y el PR del Gobierno", {
  m <- margenes_bs(GOB)
  c <- costos_publicados_usd(GOB)
  expect_equal(c, 0.3353)
  # 0,9935 USD/L y TC 11,75: 18,85, a 1 centavo del 18,86 (los componentes del desglose vienen redondeados en Bs)
  expect_lte(abs(precio_final(GOB[["promedio_7_al_25nov"]], c, GOB[["tc_7dias_25nov"]], m) - 18.86), 0.011)
})

test_that("la variación del 25-nov es la de la infografía (−9,5 %)", {
  expect_equal(round(variacion_pct(0.9935, 1.0983), 1), -9.5)
  expect_equal(banda(-9.54), "baja")
  expect_equal(banda(4.99), "")
})

test_that("el TC de 7 días del cálculo del 25-nov queda a un centavo del 11,75 del Gobierno", {
  # Con el TCO real del BCB, los 7 días calendario previos (18 al 24-nov) dan 11,7443 → 11,74.
  # El 11,75 sale con los 7 días hábiles que terminan el mismo 25-nov (11,7486). Ver el informe, «Tipo de cambio».
  tco <- leer_tco_csv(file.path(CRUDO, "bcb", "tco.csv"))
  calc <- as.Date("2026-11-25")
  expect_equal(round(tc_promedio_dias(tco, calc), 4), 11.7443)
  h <- utils::tail(habiles(calc - 20, calc), 7)
  expect_equal(redondear(tc_promedio_fechas(tco, h), 2), 11.75)
})

test_that("días hábiles: sin fines de semana ni feriados", {
  d <- habiles(as.Date("2026-10-30"), as.Date("2026-11-04"))
  expect_equal(format(d), c("2026-10-30", "2026-11-03", "2026-11-04"))   # 2-nov, Todos Santos
})
