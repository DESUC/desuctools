# Tests de caracterización: códigos de disposición final AAPOR
# (R/rec_codigos_aapor.R). Fijan el comportamiento ACTUAL (legacy).

etiquetas_cdf <- c(
  "I - Entrevistas Completas" = 11L,
  "P - Entrevistas Parciales" = 12L,
  "R - Rechazos" = 21L,
  "NC - No Contacto" = 22L,
  "O - Otros, No Responde" = 23L,
  "UH - Elegibilidad Desconocida" = 31L,
  "OH - Elegibilidad Desconocida, Otros" = 39L,
  "NE - No Elegible" = 40L
)

test_that("RULE-030: rec_cdf agrupa por decena y por centena (400-499)", {
  x <- rec_cdf(c(110, 120, 211, 225, 236, 318, 390, 463, 500, NA))

  expect_identical(
    as.integer(unclass(x)),
    c(11L, 12L, 21L, 22L, 23L, 31L, 39L, 40L, NA, NA)
  )
})

test_that("RULE-030: rec_cdf deja 2111 y 2112 como NA", {
  # defecto conocido: RULE-030 (cambia en Fase 2)
  # La documentación los lista como rechazos, pero 2111 %/% 10 = 211.
  x <- rec_cdf(c(2111, 2112))

  expect_identical(as.integer(unclass(x)), c(NA_integer_, NA_integer_))
})

test_that("RULE-030: rec_cdf deja NA los códigos 32x-38x y los no reconocidos", {
  # defecto conocido: RULE-030 (cambia en Fase 2)
  x <- rec_cdf(c(320, 350, 389, 100, 130, 0, 399, 400, 499))

  expect_identical(
    as.integer(unclass(x)),
    c(NA, NA, NA, NA, NA, NA, 39L, 40L, 40L)
  )
})

test_that("RULE-030: rec_cdf devuelve haven_labelled entero con 8 etiquetas fijas", {
  x <- rec_cdf(c(110, 2111))

  expect_identical(class(x), c("haven_labelled", "vctrs_vctr", "integer"))
  expect_identical(attr(x, "labels"), etiquetas_cdf)
  expect_null(attr(x, "label", exact = TRUE))
})

test_that("RULE-030: rec_cdf con vector vacío da labelled vacío", {
  x <- rec_cdf(numeric(0))

  expect_length(x, 0)
  expect_s3_class(x, "haven_labelled")
})
