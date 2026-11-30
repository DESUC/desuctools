# Tests de caracterización: factores MINEDUC (R/fct_educacion.R).
#
# Fijan el comportamiento ACTUAL (legacy) para que un refactor posterior
# demuestre equivalencia. No corrigen defectos: los marcados como
# "defecto conocido" cambiarán en una fase posterior.

# edu_fct_educacion_especial ----------------------------------------------

# D06: hoy edu_fct_educacion_especial() usa dplyr::case_match(), deprecado en
# dplyr 1.2.0, que emite un warning de lifecycle. Se silencia SOLO ese tipo de
# warning para que el test fije el valor y siga pasando tras el reemplazo por
# recode_values() en la Fase 2. Cualquier otro warning sigue visible.
sin_deprecacion <- function(expr) {
  withCallingHandlers(
    expr,
    lifecycle_warning_deprecated = function(w) invokeRestart("muffleWarning")
  )
}

test_that("RULE-046 D06: edu_fct_educacion_especial(c(211, 214, 216, 110, NA)) da 1, 2, 1, 3, 3", {
  x <- sin_deprecacion(edu_fct_educacion_especial(c(211, 214, 216, 110, NA)))

  expect_identical(as.integer(x), c(1L, 2L, 1L, 3L, 3L))
  expect_identical(
    levels(x),
    c(
      "Educación especial",
      "Educación especial Trastornos del Lenguaje",
      "No"
    )
  )
  expect_identical(class(x), "factor")
  expect_identical(attr(x, "label"), "Tipo de Educación Especial")
})

test_that("RULE-046: 214 tiene prioridad, 211:299 es especial y lo demás es No (NA incluido)", {
  x <- sin_deprecacion(edu_fct_educacion_especial(c(
    214,
    211,
    250,
    299,
    300,
    210,
    0,
    NA
  )))

  # NA se clasifica como "No" (comportamiento actual, ver pregunta SME RULE-046).
  expect_identical(as.integer(x), c(2L, 1L, 1L, 1L, 3L, 3L, 3L, 3L))
})

test_that("RULE-046: edu_fct_educacion_especial con vector vacío da factor vacío con 3 niveles", {
  x <- sin_deprecacion(edu_fct_educacion_especial(numeric(0)))

  expect_length(x, 0)
  expect_identical(nlevels(x), 3L)
})

# edu_fct_cod_ense --------------------------------------------------------

codigos_cod_ense <- c(
  0,
  10,
  110,
  160,
  161,
  163,
  165,
  167,
  211,
  212,
  213,
  214,
  215,
  216,
  217,
  218,
  219,
  299,
  310,
  360,
  361,
  362,
  363,
  410,
  460,
  461,
  463,
  510,
  560,
  561,
  563,
  610,
  660,
  661,
  663,
  710,
  760,
  761,
  763,
  810,
  860,
  863,
  910,
  963
)

test_that("RULE-045: edu_fct_cod_ense fusiona 460/461, 560/561, 660/661 y 760/761 en 40 niveles", {
  # defecto conocido: RULE-045 (cambia en Fase 2)
  f <- edu_fct_cod_ense(codigos_cod_ense)

  expect_length(codigos_cod_ense, 44)
  expect_identical(nlevels(f), 40L)
  expect_false(anyNA(f))

  pares <- list(c(460, 461), c(560, 561), c(660, 661), c(760, 761))
  for (par in pares) {
    codes <- as.integer(edu_fct_cod_ense(par))
    expect_identical(codes[1], codes[2])
  }
})

# En LANG=C, edu_fct_cod_ense() produce etiquetas con el texto literal
# "<U+00F3>" en vez de "ó": los nombres de c("...ó..." = 0) se traducen al
# encoding nativo al cargar el paquete (mismo origen que D15/D16). Las demás
# funciones edu_* no lo sufren porque usan `labels = c(...)` sin nombres.
# Por eso las aserciones sobre el texto de las etiquetas exigen UTF-8.
skip_si_no_utf8 <- function() {
  skip_if_not(
    l10n_info()[["UTF-8"]],
    "D15/D16: etiquetas de edu_fct_cod_ense dependen del locale"
  )
}

test_that("RULE-045: códigos fusionados comparten la misma etiqueta de texto", {
  # defecto conocido: RULE-045 (cambia en Fase 2)
  skip_si_no_utf8()

  expect_identical(
    as.character(edu_fct_cod_ense(c(460, 461))),
    rep("Educación Media T-P Comercial Adultos (Decreto N° 152/1989)", 2)
  )
})

test_that("RULE-045: edu_fct_cod_ense asigna código interno por posición y NA a códigos no listados", {
  f <- edu_fct_cod_ense(c(0, 10, 110, 963, 999, NA))

  expect_identical(as.integer(f), c(1L, 2L, 3L, 40L, NA, NA))
  expect_identical(attr(f, "label"), "Niveles de enseñanza")
  expect_identical(class(f), "factor")
})

test_that("RULE-045: edu_fct_cod_ense asigna etiqueta por código (UTF-8)", {
  skip_si_no_utf8()
  f <- edu_fct_cod_ense(c(0, 10, 110, 963, 999, NA))

  expect_identical(
    as.character(f),
    c(
      "No Aplica",
      "Educación Parvularia",
      "Enseñanza Básica",
      "Enseñanza Media Artística Adultos",
      NA,
      NA
    )
  )
})

test_that("RULE-045: tabla completa código -> etiqueta de edu_fct_cod_ense", {
  skip_si_no_utf8()
  f <- edu_fct_cod_ense(codigos_cod_ense)

  expect_snapshot_value(
    list(
      codigo = codigos_cod_ense,
      etiqueta = as.character(f),
      niveles = levels(f)
    ),
    style = "serialize"
  )
})

# edu_fct_cod_ense2 / 3, depe2, ens, rural_rbd ------------------------------

test_that("RULE-048: edu_fct_cod_ense2 mapea 1:8 y deja NA fuera de rango", {
  f <- edu_fct_cod_ense2(c(0, 1, 4, 8, 9, NA))

  expect_identical(as.integer(f), c(NA, 1L, 4L, 8L, NA, NA))
  expect_identical(nlevels(f), 8L)
  expect_identical(levels(f)[1], "Educación Parvularia")
  expect_identical(levels(f)[4], "Educación Especial")
  expect_identical(
    levels(f)[8],
    "Educación Media Técnico Profesional y Artística, Adultos"
  )
  expect_identical(attr(f, "label"), "Niveles de enseñanza agrupados")
})

test_that("RULE-048: edu_fct_cod_ense3 mapea 1:7 sin educación especial", {
  f <- edu_fct_cod_ense3(c(0, 1, 4, 7, 8, NA))

  expect_identical(as.integer(f), c(NA, 1L, 4L, 7L, NA, NA))
  expect_identical(nlevels(f), 7L)
  expect_identical(
    levels(f)[4],
    "Enseñanza Media Humanístico-Científica Jóvenes"
  )
  expect_identical(
    attr(f, "label"),
    "Niveles de enseñanza con educación especial reasignado"
  )
})

test_that("RULE-048: edu_fct_cod_depe2 mapea 1:5 y 5 es SLE", {
  f <- edu_fct_cod_depe2(c(1, 2, 3, 4, 5, 6, NA))

  expect_identical(
    as.character(f),
    c(
      "Municipal",
      "Subvencionado",
      "Part. Pagado",
      "Adm. Delegada",
      "SLE",
      NA,
      NA
    )
  )
  expect_identical(
    attr(f, "label"),
    "Código de Dependencia del Establecimiento"
  )
})

test_that("RULE-048: edu_fct_ens mapea 1:13", {
  f <- edu_fct_ens(c(0, 1, 13, 14, NA))

  expect_identical(as.integer(f), c(NA, 1L, 13L, NA, NA))
  expect_identical(nlevels(f), 13L)
  expect_identical(levels(f)[1], "Educación Parvularia Regular")
  expect_identical(
    levels(f)[13],
    "Educación Media TP Adultos ciclo diferenciado"
  )
  expect_identical(
    attr(f, "label"),
    "Recodificación del Código de Enseñanza en 13 niveles"
  )
})

test_that("RULE-048: edu_fct_rural_rbd mapea 0 Urbano y 1 Rural", {
  f <- edu_fct_rural_rbd(c(0, 1, 2, NA))

  expect_identical(as.character(f), c("Urbano", "Rural", NA, NA))
  expect_identical(
    attr(f, "label"),
    "Índice de ruralidad del establecimiento"
  )
})

# edu_es_educacion_adulto -------------------------------------------------

test_that("RULE-047: edu_es_educacion_adulto detecta penúltimo dígito 6", {
  expect_identical(
    edu_es_educacion_adulto(c(160, 963, 110, 0, 1060, 363)),
    c(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
  )
})

test_that("RULE-047: edu_es_educacion_adulto da FALSE con NA y acepta listas", {
  # NA da FALSE en vez de NA (comportamiento actual).
  expect_identical(edu_es_educacion_adulto(NA), FALSE)
  expect_identical(edu_es_educacion_adulto(list(160, 110)), c(TRUE, FALSE))
})

test_that("RULE-047: edu_es_educacion_adulto falla con character o decimales, y usa el código interno del factor", {
  expect_error(
    edu_es_educacion_adulto("160"),
    "invalid format '%04d'",
    fixed = TRUE
  )
  expect_error(
    edu_es_educacion_adulto(160.5),
    "invalid format '%04d'",
    fixed = TRUE
  )
  expect_identical(edu_es_educacion_adulto(factor(160)), FALSE)
})
