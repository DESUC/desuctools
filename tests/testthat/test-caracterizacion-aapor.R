# Tests de caracterización: códigos de disposición final AAPOR
# (R/rec_codigos_aapor.R).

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
  expect_warning(
    x <- rec_cdf(c(110, 120, 211, 225, 236, 318, 390, 463, 500, NA)),
    "quedan en NA: 500$"
  )

  expect_identical(
    as.integer(unclass(x)),
    c(11L, 12L, 21L, 22L, 23L, 31L, 39L, 40L, NA, NA)
  )
})

test_that("RULE-030: 2111 y 2112 son rechazo, y 240 es no contacto", {
  expect_no_warning(x <- rec_cdf(c(2111, 2112, 240)))

  expect_identical(as.integer(unclass(x)), c(21L, 21L, 22L))
})

test_that("RULE-030: los códigos sin grupo quedan en NA y se nombran en un warning", {
  expect_warning(
    x <- rec_cdf(c(320, 350, 389, 100, 130, 0, 201, 2113, 399, 400, 499)),
    "quedan en NA: 0, 100, 130, 201, 320, 350, 389, 2113",
    fixed = TRUE
  )

  expect_identical(
    as.integer(unclass(x)),
    c(rep(NA, 8), 39L, 40L, 40L)
  )
})

test_that("rec_cdf acepta texto, factor y labelled; un NA de entrada no avisa", {
  esperado <- c(21L, 11L, NA)
  valores <- c(2111, 110, NA)

  expect_no_warning({
    chr <- rec_cdf(as.character(valores))
    fct <- rec_cdf(factor(valores))
    lab <- rec_cdf(haven::labelled(valores, c(Completa = 110)))
  })
  expect_identical(as.integer(unclass(chr)), esperado)
  expect_identical(as.integer(unclass(fct)), esperado)
  expect_identical(as.integer(unclass(lab)), esperado)

  expect_warning(x <- rec_cdf(c("110", "abc")), "abc", fixed = TRUE)
  expect_identical(as.integer(unclass(x)), c(11L, NA))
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
