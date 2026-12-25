# Tests de integridad de comunas_indicadores y regiones_y_comunas ----
# Fuentes y validación: data-raw/comunas_indicadores/FUENTES.md

valor_de <- function(indicador, anio, comuna) {
  d <- comunas_indicadores
  d$valor[d$indicador == indicador & d$anio == anio & d$comuna18 == comuna]
}

test_that("comunas_indicadores tiene las columnas y tipos documentados", {
  expect_named(
    comunas_indicadores,
    c(
      "comuna18",
      "anio",
      "fuente",
      "indicador",
      "valor",
      "metodo",
      "cobertura",
      "n",
      "error_estandar",
      "li",
      "ls"
    )
  )
  expect_type(comunas_indicadores$comuna18, "integer")
  expect_type(comunas_indicadores$anio, "integer")
  expect_type(comunas_indicadores$n, "integer")
  expect_type(comunas_indicadores$valor, "double")
  expect_false(anyNA(comunas_indicadores$valor))
})

test_that("la clave comuna18 x anio x fuente x indicador es única", {
  clave <- with(comunas_indicadores, paste(comuna18, anio, fuente, indicador))
  expect_false(anyDuplicated(clave) > 0)
})

test_that("toda comuna existe en regiones_y_comunas", {
  expect_true(all(
    comunas_indicadores$comuna18 %in% regiones_y_comunas$comuna18
  ))
})

test_that("las proporciones están entre 0 y 1 y decil entre 1 y 10", {
  prop <- comunas_indicadores[comunas_indicadores$indicador != "decil", ]
  expect_true(all(prop$valor >= 0 & prop$valor <= 1))
  dec <- comunas_indicadores[comunas_indicadores$indicador == "decil", ]
  expect_true(all(dec$valor >= 1 & dec$valor <= 10))
})

test_that("metodo y cobertura usan los valores documentados", {
  expect_setequal(
    unique(comunas_indicadores$metodo),
    c("directa", "sae", "sae_sintetica", "censo")
  )
  expect_true(all(comunas_indicadores$cobertura %in% c("total", "urbana")))
  enusc <- comunas_indicadores[comunas_indicadores$fuente == "ENUSC", ]
  expect_true(all(enusc$cobertura == "urbana"))
})

test_that("las estimaciones directas cumplen la regla de precisión (n >= 30, CV <= 30 %)", {
  d <- comunas_indicadores[comunas_indicadores$metodo == "directa", ]
  expect_true(all(d$n >= 30))
  cv <- ifelse(d$valor > 0, d$error_estandar / d$valor, 0)
  expect_true(all(cv <= 0.30))
  expect_true(all(d$li <= d$valor & d$valor <= d$ls))
})

test_that("SAE 2024 coincide con la publicación del MDSF", {
  # sae_ingresos_2024.xlsx, columna F (porcentaje), filas 4, 5 y 11
  expect_equal(
    valor_de("pobreza_ingresos_met2024", 2024, 1101),
    0.16174544234324331,
    tolerance = 1e-12
  )
  expect_equal(
    valor_de("pobreza_ingresos_met2024", 2024, 1107),
    0.26813352647600502,
    tolerance = 1e-12
  )
  expect_equal(
    valor_de("pobreza_ingresos_met2024", 2024, 2101),
    0.15658898199695659,
    tolerance = 1e-12
  )
})

test_that("ENUSC 2025 coincide con el tabulado comunal del INE", {
  # tabulados-comunales---enusc-2025.xlsx, hoja VH_DV, columna C, filas 7, 9 y 10
  expect_equal(
    valor_de("victimizacion_hogar_dv", 2025, 15101),
    0.063759788341257700,
    tolerance = 1e-10
  )
  expect_equal(
    valor_de("victimizacion_hogar_dv", 2025, 1107),
    0.089919411456765394,
    tolerance = 1e-10
  )
  expect_equal(
    valor_de("victimizacion_hogar_dv", 2025, 1101),
    0.089606135740555606,
    tolerance = 1e-10
  )
})

test_that("Censo coincide con las cifras oficiales del INE", {
  # Censo 2024: D4 hoja 4 (Arica, 35.592 inmigrantes) y D1 hoja 2 (241.653 personas)
  expect_equal(
    valor_de("inmigrantes", 2024, 15101),
    35592 / 241653,
    tolerance = 1e-12
  )
  # Censo 2017: total nacional de inmigrantes residentes habituales = 746.465
  c17 <- comunas_indicadores[
    comunas_indicadores$indicador == "inmigrantes" &
      comunas_indicadores$anio == 2017,
  ]
  expect_equal(sum(round(c17$valor * c17$n)), 746465)
  expect_equal(nrow(c17), 346L)
})

test_that("regiones_y_comunas tiene solo información administrativa", {
  expect_named(
    regiones_y_comunas,
    c(
      "id",
      "region_orden",
      "comuna",
      "comuna18",
      "region",
      "provincia",
      "region_nom",
      "region_nom_small",
      "comuna_nom",
      "region_capital",
      "comuna_extrema",
      "gran_santiago",
      "gran_santiago_zonas"
    )
  )
  expect_equal(nrow(regiones_y_comunas), 346L)
})
