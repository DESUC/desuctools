# Tests de caracterización: geografía de Chile (R/region_orden.R,
# R/comuna_orden.R). Fijan el comportamiento ACTUAL (legacy).

regiones_norte_sur <- c(
  "Arica y Parinacota",
  "Tarapacá",
  "Antofagasta",
  "Atacama",
  "Coquimbo",
  "Valparaíso",
  "Metropolitana",
  "O'Higgins",
  "Maule",
  "Ñuble",
  "Biobío",
  "La Araucanía",
  "Los Ríos",
  "Los Lagos",
  "Aysén",
  "Magallanes"
)

# region_orden ------------------------------------------------------------

test_that("RULE-043: region_orden da factor de norte a sur y NA sin warning para 17", {
  expect_no_warning(out <- region_orden(c(1, 13, 5, 15, 17, NA)))

  expect_identical(levels(out), regiones_norte_sur)
  expect_identical(
    as.character(out),
    c("Tarapacá", "Metropolitana", "Valparaíso", "Arica y Parinacota", NA, NA)
  )
  expect_identical(as.integer(out), c(2L, 7L, 6L, 1L, NA, NA))
})

test_that("RULE-043: region_orden(as.factor = FALSE) da labelled y conserva el 17", {
  out <- region_orden(c(1, 17), as.factor = FALSE)

  expect_identical(class(out), c("haven_labelled", "vctrs_vctr", "double"))
  expect_identical(as.numeric(unclass(out)), c(1, 17))
  expect_identical(
    attr(out, "labels"),
    stats::setNames(
      c(15, 1:5, 13, 6, 7, 16, 8, 9, 14, 10:12),
      regiones_norte_sur
    )
  )
  expect_identical(attr(out, "label"), "Región")
})

# comuna_orden ------------------------------------------------------------

test_that("RULE-044: comuna_orden acepta CUT con ceros a la izquierda y numérico", {
  expect_no_warning(out <- comuna_orden(c("01101", 13101, NA)))

  expect_identical(as.character(out), c("Iquique", "Santiago", NA))
  expect_identical(nlevels(out), 346L)
  expect_identical(levels(out)[1], "Arica")
  expect_identical(levels(out)[346], "Torres del Paine")
})

test_that("RULE-044: comuna_orden avisa los CUT no reconocidos y los deja NA en el factor", {
  # El mensaje tiene tilde ("convertirá"): se compara solo la parte ASCII (D15).
  expect_warning(
    out <- comuna_orden(c("01101", 99999, 99999)),
    "CUT comunal no reconocido, se convertir",
    fixed = TRUE
  )
  expect_identical(as.character(out), c("Iquique", NA, NA))

  expect_warning(comuna_orden(99999), ": 99999$")
})

test_that("RULE-044: comuna_orden(as.factor = FALSE) conserva el CUT desconocido en el labelled", {
  out <- suppressWarnings(comuna_orden(c("01101", 99999), as.factor = FALSE))

  expect_identical(as.numeric(unclass(out)), c(1101, 99999))
  expect_identical(attr(out, "label"), "Comuna")
  expect_length(attr(out, "labels"), 346L)
  expect_identical(attr(out, "labels")[["Iquique"]], 1101)
})

test_that("RULE-044: el orden de niveles de comuna_orden sigue regiones_y_comunas", {
  out <- comuna_orden(regiones_y_comunas$comuna18)

  expect_identical(levels(out), as.character(regiones_y_comunas$comuna_nom))
  expect_false(anyNA(out))
})
