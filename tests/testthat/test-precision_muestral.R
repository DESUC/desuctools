test_that("moe_prop coincide con el cálculo a mano", {
  z <- stats::qnorm(0.975)

  expect_equal(moe_prop(1000), z * sqrt(0.25 / 1000))
  expect_equal(round(moe_prop(1000), 3), 0.031)
  expect_equal(moe_prop(400, p = 0.2), z * sqrt(0.16 / 400))
  expect_equal(moe_prop(400, conf = 0.9), stats::qnorm(0.95) * 0.5 / 20)
  expect_equal(moe_prop(400, deff = 2), moe_prop(200))
  expect_identical(moe_prop(400, p = c(0, 1)), c(0, 0))
})

test_that("la corrección de población finita usa (N - n) / (N - 1)", {
  expect_equal(moe_prop(400, N = 1000), moe_prop(400) * sqrt(600 / 999))
  expect_identical(moe_prop(400, N = NA), moe_prop(400))
  expect_identical(moe_prop(400, N = Inf), moe_prop(400))
  expect_identical(moe_prop(400, N = 400), 0)
  expect_identical(moe_prop(1, N = 1), 0)

  expect_warning(x <- moe_prop(c(400, 10), N = 100), "N < n", fixed = TRUE)
  expect_identical(is.na(x), c(TRUE, FALSE))
})

test_that("moe_mean usa t o normal según usar_t", {
  expect_equal(moe_mean(25, sd = 10), stats::qt(0.975, 24) * 2)
  expect_equal(moe_mean(25, sd = 10, usar_t = FALSE), stats::qnorm(0.975) * 2)
  # Con n = 1 no hay grados de libertad.
  expect_identical(is.na(moe_mean(c(1, 25), sd = 10)), c(TRUE, FALSE))
})

test_that("moe_mean coincide con el intervalo de t.test", {
  x <- c(2, 4, 4, 5, 7, 9)
  ic <- stats::t.test(x)$conf.int

  expect_equal(moe_mean(length(x), stats::sd(x)), diff(ic)[1] / 2)
})

test_that("moe_* son vectorizadas y validan los argumentos", {
  expect_equal(
    moe_prop(c(100, 400), N = c(500, NA), deff = 1.5),
    c(moe_prop(100, N = 500, deff = 1.5), moe_prop(400, deff = 1.5))
  )
  expect_identical(moe_prop(NA), NA_real_)
  expect_error(moe_prop(1:3, p = c(0.1, 0.2)), "largo 1 o 3", fixed = TRUE)
  expect_error(moe_prop(100, p = 50), "entre 0 y 1", fixed = TRUE)
  expect_error(moe_prop(100, conf = 95), "`conf`", fixed = TRUE)
  expect_error(moe_prop(0), "mayores que 0", fixed = TRUE)
  expect_error(moe_prop(10, deff = 0), "mayores que 0", fixed = TRUE)
  expect_error(moe_mean(10, sd = -1), "negativa", fixed = TRUE)
})

test_that("deff_kish mide la desigualdad de los ponderadores", {
  expect_identical(deff_kish(rep(3, 10)), 1)
  expect_equal(deff_kish(c(1, 3)), 2 * 10 / 16)
  # No depende de la escala.
  expect_equal(deff_kish(c(1, 3)), deff_kish(c(1, 3) * 100))
})

test_that("deff_kish excluye NA con warning, omite ceros y rechaza negativos", {
  expect_warning(x <- deff_kish(c(1, 3, NA)), "ponderador NA", fixed = TRUE)
  expect_equal(x, 1.25)
  expect_equal(deff_kish(c(1, 3, 0)), 1.25)
  expect_identical(deff_kish(numeric(0)), NA_real_)
  expect_error(deff_kish(c(1, -1)), "negativos", fixed = TRUE)
})
