# I = 60, P = 5, R = 20, NC = 10, O = 5, U = 8 + 2, no elegibles = 12
codigos <- rep(
  c(110, 120, 2111, 223, 231, 317, 390, 461),
  c(60, 5, 20, 10, 5, 8, 2, 12)
)
valor <- function(x) stats::setNames(x$valor, x$tasa)

test_that("tasas_aapor calcula las 16 tasas según las fórmulas de AAPOR", {
  out <- tasas_aapor(codigos, e = 0.5)

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("tasa", "numerador", "denominador", "valor"))
  expect_equal(
    valor(out),
    c(
      RR1 = 60 / 110,
      RR2 = 65 / 110,
      RR3 = 60 / 105,
      RR4 = 65 / 105,
      RR5 = 60 / 100,
      RR6 = 65 / 100,
      COOP1 = 60 / 90,
      COOP2 = 65 / 90,
      COOP3 = 60 / 85,
      COOP4 = 65 / 85,
      REF1 = 20 / 110,
      REF2 = 20 / 105,
      REF3 = 20 / 100,
      CON1 = 90 / 110,
      CON2 = 90 / 105,
      CON3 = 90 / 100
    )
  )
})

test_that("sin `e`, solo las tasas que lo usan son NA", {
  out <- valor(tasas_aapor(codigos))

  expect_identical(names(out)[is.na(out)], c("RR3", "RR4", "REF2", "CON2"))
})

test_that("con e = 1 y e = 0 las tasas coinciden con sus extremos", {
  uno <- valor(tasas_aapor(codigos, e = 1))
  cero <- valor(tasas_aapor(codigos, e = 0))

  expect_equal(uno[["RR3"]], uno[["RR1"]])
  expect_equal(cero[["RR3"]], cero[["RR5"]])
})

test_that("tasas_aapor acepta la salida de rec_cdf y códigos como texto", {
  esperado <- tasas_aapor(codigos, e = 0.5)

  expect_identical(tasas_aapor(rec_cdf(codigos), e = 0.5), esperado)
  expect_identical(tasas_aapor(as.character(codigos), e = 0.5), esperado)
  expect_identical(tasas_aapor(factor(codigos), e = 0.5), esperado)
})

test_that("tasas_aapor pondera los casos", {
  out <- valor(tasas_aapor(c(110, 211, 211), wt = c(3, 1, 2)))
  expect_equal(out[["RR1"]], 0.5)

  expect_warning(
    out <- valor(tasas_aapor(c(110, 211, 211), wt = c(3, 1, NA))),
    "ponderador NA",
    fixed = TRUE
  )
  expect_equal(out[["RR1"]], 0.75)
})

test_that("`tabla` traduce los códigos propios y deja los demás tal cual", {
  tabla <- c("1" = 2111, "2" = 223)

  expect_identical(
    tasas_aapor(c(110, 110, 1, 2), tabla = tabla),
    tasas_aapor(c(110, 110, 2111, 223))
  )
  expect_warning(
    expect_warning(
      tasas_aapor(c(110, 3), tabla = tabla),
      "quedan en NA: 3",
      fixed = TRUE
    ),
    "excluyeron 1 casos",
    fixed = TRUE
  )
})

test_that("tasas_aapor avisa cuántos casos excluye", {
  expect_warning(
    out <- tasas_aapor(c(110, 211, NA, NA)),
    "excluyeron 2 casos",
    fixed = TRUE
  )
  expect_equal(valor(out)[["RR1"]], 0.5)
})

test_that("tasas_aapor sin elegibles da NA, no NaN", {
  out <- tasas_aapor(c(461, 462), e = 1)

  expect_identical(out$valor, rep(NA_real_, 16))
  expect_identical(tasas_aapor(numeric(0))$valor, rep(NA_real_, 16))
})

test_that("tasas_aapor valida los argumentos", {
  expect_error(tasas_aapor(110, e = 2), "`e`", fixed = TRUE)
  expect_error(tasas_aapor(110, e = NA), "`e`", fixed = TRUE)
  expect_error(tasas_aapor(110, wt = 1:2), "`wt`", fixed = TRUE)
  expect_error(tasas_aapor(110, tabla = 2111), "`tabla`", fixed = TRUE)
  expect_error(
    tasas_aapor(110, tabla = c("1" = 211, "1" = 212)),
    "sin repetir",
    fixed = TRUE
  )
})
