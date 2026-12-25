test_that("repartir_enteros asigna por mayor resto y conserva nombres", {
  # Cuotas 3.5, 2.1 y 1.4: la unidad que falta va al resto 0.5.
  expect_identical(
    repartir_enteros(c(norte = 500, centro = 300, sur = 200), n = 7),
    c(norte = 4L, centro = 2L, sur = 1L)
  )
  expect_identical(repartir_enteros(c(1, 1, 1), 2), c(1L, 1L, 0L))
  expect_identical(repartir_enteros(c(0.1, 0.2, 0.7), 10), c(1L, 2L, 7L))
})

test_that("repartir_enteros respeta el mínimo y reparte el resto", {
  expect_identical(
    repartir_enteros(c(900, 80, 20), n = 10, minimo = 2),
    c(6L, 2L, 2L)
  )
  # Fijar el tercero deja al segundo bajo el mínimo: hay que repetir el paso.
  # Cuotas: 6.80, 2.02 y 1.18; sin el tercero, el segundo baja a 1.83.
  expect_identical(
    repartir_enteros(c(680, 202, 118), n = 10, minimo = 2),
    c(6L, 2L, 2L)
  )
  expect_identical(repartir_enteros(c(9, 1), 4, minimo = 2), c(2L, 2L))
})

test_that("repartir_enteros da 0 a los grupos sin población", {
  expect_identical(
    repartir_enteros(c(a = 0, b = 10, c = 10), 6, minimo = 1),
    c(a = 0L, b = 3L, c = 3L)
  )
  expect_identical(repartir_enteros(c(0, 0), 0), c(0L, 0L))
  expect_identical(repartir_enteros(numeric(0), 0), integer(0))
})

test_that("repartir_enteros siempre suma n, cumple el mínimo y queda a menos de 1 de la cuota", {
  withr::local_seed(20261225)
  for (i in seq_len(300)) {
    k <- sample(1:40, 1)
    pob <- round(stats::rexp(k, 1 / 5000)) + 1
    minimo <- sample(0:4, 1)
    n <- minimo * k + sample(0:500, 1)

    out <- repartir_enteros(pob, n, minimo)

    expect_true(sum(out) == n && all(out >= minimo))
    libre <- repartir_enteros(pob, n)
    expect_true(sum(libre) == n && all(abs(libre - n * pob / sum(pob)) < 1))
  }
})

test_that("repartir_enteros valida los argumentos", {
  expect_error(repartir_enteros(c(1, NA), 2), "sin NA", fixed = TRUE)
  expect_error(repartir_enteros(c(1, -1), 2), "negativos", fixed = TRUE)
  expect_error(repartir_enteros("a", 2), "`pob`", fixed = TRUE)
  expect_error(repartir_enteros(c(1, 2), 2.5), "enteros", fixed = TRUE)
  expect_error(repartir_enteros(c(1, 2), 2, minimo = -1), "enteros", fixed = TRUE)
  expect_error(repartir_enteros(c(0, 0), 2), "No hay grupos", fixed = TRUE)
  expect_error(
    repartir_enteros(c(1, 2, 0), 5, minimo = 3),
    "se necesitan 6",
    fixed = TRUE
  )
})
