test_that("the default Quito catalogue is preserved and city matching is explicit", {
  quito <- .estaciones_mapa()
  expect_equal(nrow(quito), 9L)
  expect_identical(quito, .estaciones_mapa(" Quito "))
  expect_identical(quito, .estaciones_mapa("QUITO"))
  expect_true(all(quito$ciudad == "Quito"))
  expect_true(all(abs(quito$latitud) < 1))
  expect_true("SAN_ANTONIO" %in% quito$codigo)
})

test_that("Cuenca maps the supported UDA station", {
  cuenca <- .estaciones_mapa("cuenca")
  expect_identical(cuenca$codigo, "UDA")
  expect_equal(nrow(cuenca), 1L)
  expect_match(cuenca$red, "IERSE")
  expect_true(cuenca$descarga_implementada)
  expect_equal(cuenca$fuente_coordenadas, "https://ierse.uazuay.edu.ec/aire/")
  expect_equal(cuenca$latitud, -2.9190715)
  expect_equal(cuenca$longitud, -79.0005447)
})

test_that("invalid cities are rejected before requiring optional map software", {
  for (ciudad in list(NULL, NA_character_, 1, character(), "", "Ambato",
                      c("Quito", "Cuenca"))) {
    expect_error(mapa_estaciones(ciudad), "ciudad must be one of: Quito, Cuenca")
  }
})

test_that("both city selections can be rendered with leaflet", {
  skip_if_not_installed("leaflet")
  expect_s3_class(mapa_estaciones(), "leaflet")
  expect_s3_class(mapa_estaciones("Cuenca"), "leaflet")
})
