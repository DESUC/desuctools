# Tests de caracterización: RUT (R/edad_rut.R, R/rut_informacion.R).
# Fijan el comportamiento ACTUAL (legacy).
#
# Solo RUT sintéticos (números redondos o "11111111-1"); ningún RUT real.
# Sin red: rut_informacion() se prueba con httr2::local_mocked_responses().

# edad_rut ----------------------------------------------------------------

test_that("RULE-033: edad_rut estima la edad con la fórmula lineal", {
  ref <- as.Date("2024-01-31")

  # Nota: BUSINESS_RULES.md (RULE-033) dice 24 para 20 millones; el código
  # actual da 25 (nacimiento estimado ~1998,98). Se fija lo que hace el código.
  expect_identical(edad_rut(20000000, ref), 25L)
  expect_identical(edad_rut(5000000, ref), 75L)
  expect_identical(
    edad_rut(c(10000000, 15000000, NA, 1e9), ref),
    c(58L, 41L, NA, 0L)
  )
})

test_that("RULE-033: edad_rut divide los días por 365,25 (caso borde)", {
  # Con 365 días por año estos casos darían 58.
  expect_identical(edad_rut(10000000, as.Date("2023-08-01")), 57L)
  expect_identical(edad_rut(10000000, as.Date("2023-08-15")), 57L)
  expect_identical(edad_rut(10000000, as.Date("2023-07-31")), 57L)
})

test_that("RULE-033: edad_rut con todos los RUT NA devuelve NA del mismo largo", {
  expect_identical(
    edad_rut(c(NA, NA), as.Date("2024-01-31")),
    c(NA_integer_, NA_integer_)
  )
  expect_identical(edad_rut(NA, as.Date(NA)), NA_integer_)
})

test_that("RULE-033: edad_rut acepta fecha_referencia por fila y recicla con warning", {
  expect_identical(
    edad_rut(c(10000000, 10000000), as.Date(c("2000-06-30", "2024-06-30"))),
    c(34L, 58L)
  )
  expect_warning(
    out <- edad_rut(
      c(10000000, 10000000, 10000000),
      as.Date(c("2000-06-30", "2024-06-30"))
    ),
    "Recycling fecha_referencia",
    fixed = TRUE
  )
  expect_identical(out, c(34L, 58L, 34L))
})

test_that("RULE-033: edad_rut devuelve NA si fecha_referencia es NA", {
  expect_identical(edad_rut(20000000, as.Date(NA)), NA_integer_)
  expect_identical(
    edad_rut(c(20000000, 20000000), as.Date(c(NA, "2024-06-30"))),
    c(NA, edad_rut(20000000, as.Date("2024-06-30")))
  )
})

test_that("RULE-033: edad_rut con fecha-hora da la misma edad que con la fecha", {
  fecha <- as.Date("2024-01-31")
  esperado <- edad_rut(c(20000000, 5000000), fecha)

  expect_identical(
    edad_rut(c(20000000, 5000000), as.POSIXct("2024-01-31", tz = "UTC")),
    esperado
  )
  expect_identical(
    edad_rut(c(20000000, 5000000), as.POSIXlt("2024-01-31 23:30", tz = "UTC")),
    esperado
  )
})

test_that("RULE-033: edad_rut usa el día en la zona horaria de la fecha-hora", {
  # A las 23:00 de la víspera en Santiago, en UTC ya es el día del cumpleaños.
  rut <- 10000000
  dias <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
  edades <- edad_rut(rep(rut, length(dias)), dias)
  cumple <- dias[which(diff(edades) == 1) + 1]
  vispera <- as.POSIXct(
    paste(cumple - 1, "23:00:00"),
    tz = "America/Santiago"
  )

  expect_length(cumple, 1)
  expect_identical(edad_rut(rut, vispera), edad_rut(rut, cumple - 1))
})

# rut_informacion ---------------------------------------------------------

test_that("RULE-034: rut_informacion hace POST JSON al Registro Civil y devuelve el JSON simplificado", {
  pedidos <- list()
  httr2::local_mocked_responses(function(req) {
    pedidos[[length(pedidos) + 1]] <<- req
    httr2::response_json(
      body = list(rut = "11111111-1", nombre = "PERSONA FICTICIA", edad = 40)
    )
  })

  expect_output(
    out <- rut_informacion("11111111-1"),
    "Informacion sobre:  11111111-1",
    fixed = TRUE
  )

  expect_identical(
    out,
    list(rut = "11111111-1", nombre = "PERSONA FICTICIA", edad = 40L)
  )
  expect_length(pedidos, 1)
  expect_identical(
    pedidos[[1]]$url,
    "https://servicios-prd.mercadopublico.cl/v1/registro-civil/informacionPersona"
  )
  expect_identical(pedidos[[1]]$body$data, list(rut = "11111111-1"))
  expect_identical(pedidos[[1]]$headers$Accept, "application/json")
  expect_identical(pedidos[[1]]$headers$`Content-Type`, "application/json")
})

test_that("RULE-034: rut_informacion no falla ante HTTP 500: devuelve el cuerpo de error", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 500,
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"error":"falla simulada"}')
    )
  })

  expect_output(out <- rut_informacion("1-9"), "1-9", fixed = TRUE)
  expect_identical(out, list(error = "falla simulada"))
})

test_that("RULE-034: rut_informacion falla en resp_body_json si la respuesta no es JSON", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 502,
      headers = list(`Content-Type` = "text/html"),
      body = charToRaw("<html>bad gateway</html>")
    )
  })

  expect_error(expect_output(rut_informacion("1-9")))
})
