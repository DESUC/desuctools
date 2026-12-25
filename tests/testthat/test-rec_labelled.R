# Test de funcion rec_labelled ----

# Vector
v_labelled <- labelled(
  c(1, 2, 2, 2, 3, 4, 5, 5, 1, NA),
  c(
    "Muy de acuerdo" = 1,
    "De acuerdo" = 2,
    "Ni de acuerdo ni en desacuerdo" = 3,
    "En desacuerdo" = 4,
    "Muy en desacuerdo" = 5
  )
)

# Lista para recodificacion
ls_rec <- list(
  "1-Muy de acuerdo + De acuerdo" = 1:2,
  "2-Ni de acuerdo ni en desacuerdo" = 3,
  "3-En desacuerdo + Muy en desacuerdo" = 4:5,
  "99-NA" = NA
)

# Ejecutar la función
v_labelled_rec <- rec_labelled(.vec = v_labelled, ls_niveles = ls_rec)

test_that("Recodificación de etiquetas", {
  expect_equal(
    names(attr(v_labelled_rec, "labels")),
    c(
      "Muy de acuerdo + De acuerdo",
      "Ni de acuerdo ni en desacuerdo",
      "En desacuerdo + Muy en desacuerdo",
      "NA"
    )
  )
})

test_that("Recodificación de valores", {
  # Usar expect_* para verificar los resultados
  expect_equal(as.numeric(v_labelled_rec), c(1, 1, 1, 1, 2, 3, 3, 3, 1, 99))
})

test_that("Clase", {
  # Usar expect_* para verificar los resultados
  expect_s3_class(v_labelled_rec, "haven_labelled")
})

test_that("rec_labelled acepta códigos finales negativos", {
  out <- rec_labelled(c(1, 9, 8), list("1-Sí" = 1, "-88-NS" = 8, "-99-NR" = 9))

  expect_identical(as.numeric(unclass(out)), c(1, -99, -88))
  expect_identical(attr(out, "labels"), c("Sí" = 1, NS = -88, NR = -99))
})

test_that("rec_labelled conserva los guiones de la etiqueta y las categorías sin casos", {
  out <- rec_labelled(1, list("1-Medio-alto" = 1, "2-Bajo" = 2))

  expect_identical(attr(out, "labels"), c("Medio-alto" = 1, Bajo = 2))
})

test_that("rec_labelled acepta texto, factor y vector vacío", {
  niveles <- list("1-AB" = c("a", "b"), "2-C" = "c")

  expect_identical(
    as.numeric(unclass(rec_labelled(c("c", "a", NA), niveles))),
    c(2, 1, NA)
  )
  expect_identical(
    as.numeric(unclass(rec_labelled(factor(c("c", "b")), niveles))),
    c(2, 1)
  )
  expect_length(rec_labelled(numeric(0), list("1-A" = 1)), 0)
})

test_that("rec_labelled falla si un nombre no es 'valor-Etiqueta'", {
  expect_error(
    rec_labelled(1, list("1-A" = 1, "Bajo" = 2, "2.5-B" = 3)),
    "Revisar: 'Bajo', '2.5-B'",
    fixed = TRUE
  )
  expect_error(rec_labelled(1, list(1)), "valor-Etiqueta", fixed = TRUE)
  expect_error(rec_labelled(1, list()), "valor-Etiqueta", fixed = TRUE)
})
