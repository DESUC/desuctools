# Tests de caracterización: recodificación (R/rec_variables.R,
# R/rec_labelled.R, R/rec_nse_aim2023.R, R/rev_niveles.R,
# R/fct_case_when.R, R/rec_ortografia.R, R/varnames_to_label.R).
#
# Fijan el comportamiento ACTUAL (legacy).

etiquetas_gse <- stats::setNames(
  1:7,
  c("E", "D", "C3", "C2", "C1b", "C1a", "AB")
)

# rec_cat_5a3 / rec_cat_7a3 -----------------------------------------------

test_that("RULE-023 RULE-024: rec_cat_5a3 lleva 1-2 a 1, 3 a 2, 4-5 a 3 y el resto a 9", {
  x <- structure(c(1, 2, 3, 4, 5, 6, 99, NA, 2.5, 0), label = "Likert")

  out <- rec_cat_5a3(x, labels = c(Bajo = 1, Medio = 2, Alto = 3, NS = 9))

  expect_identical(
    as.numeric(unclass(out)),
    c(1, 1, 2, 3, 3, 9, 9, NA, 9, 9)
  )
  expect_identical(class(out), c("haven_labelled", "vctrs_vctr", "double"))
  expect_identical(
    attr(out, "labels"),
    c(Bajo = 1, Medio = 2, Alto = 3, NS = 9)
  )
  expect_identical(attr(out, "label"), "Likert")
})

test_that("RULE-023 RULE-025: rec_cat_7a3 lleva 1-4 a 1, 5 a 2, 6-7 a 3 y 4.5 a 9", {
  out <- rec_cat_7a3(c(1, 4, 4.5, 5, 6, 7, 8, NA))

  expect_identical(as.numeric(unclass(out)), c(1, 1, 9, 2, 3, 3, 9, NA))
  expect_null(attr(out, "labels"))
  expect_null(attr(out, "label"))
})

test_that("RULE-023: rec_cat_5a3 con regla propia: sin else el valor no cubierto queda NA", {
  out <- rec_cat_5a3(c(1, 3, 5, NA, 7), rec = "1:2 = 1; 3 = 2; 4:5 = 3")

  expect_identical(as.numeric(unclass(out)), c(1, 2, 3, NA, NA))
})

test_that("RULE-023: regla inválida aborta con mensaje", {
  expect_error(
    rec_cat_5a3(1:3, rec = "1:2 = "),
    "1:2 =",
    fixed = TRUE
  )
})

# rec_labelled ------------------------------------------------------------

test_that("RULE-026: rec_labelled recodifica por lista 'valor-Etiqueta' incluido NA", {
  x <- haven::labelled(c(1, 2, 3, 4, 5, NA), label = "P1")

  out <- rec_labelled(
    x,
    list("1-AB" = 1:2, "2-C" = 3, "3-DE" = 4:5, "99-NA" = NA)
  )

  expect_identical(as.numeric(unclass(out)), c(1, 1, 2, 3, 3, 99))
  expect_identical(attr(out, "labels"), c(AB = 1, C = 2, DE = 3, "NA" = 99))
  expect_identical(attr(out, "label"), "P1")
  expect_identical(class(out), c("haven_labelled", "vctrs_vctr", "double"))
})

test_that("RULE-026: rec_labelled gana la primera categoría que contiene el valor", {
  out <- rec_labelled(c(1, 2, 3), list("1-A" = 1:2, "2-B" = 2:3))

  expect_identical(as.numeric(unclass(out)), c(1, 1, 2))
})

test_that("RULE-026: rec_labelled aborta con un valor no mapeado o un NA sin entrada", {
  # defecto conocido: RULE-026 (cambia en Fase 2)
  expect_error(
    rec_labelled(c(1, 7), list("1-AB" = 1:2)),
    "Result must be length 1, not 0",
    fixed = TRUE
  )
  expect_error(
    rec_labelled(c(1, NA), list("1-AB" = 1:2)),
    "Result must be length 1, not 0",
    fixed = TRUE
  )
})

# rec_nse_aim2023 ---------------------------------------------------------
# Solo llamadas de una fila (RULE-022 cambia el orden de filas en Fase 1) y
# combinaciones fuera de las dos celdas que la Fase 1 corrige
# (edu 4 x ocu 4 en YPCE7, edu 5 x ocu 2 en YPCE2).

test_that("RULE-020 RULE-021: rec_nse_aim2023 de una fila para combinaciones fuera de las celdas que cambian", {
  casos <- list(
    # edu crudo, ocu crudo, tramo, GSE esperado
    list(1, 1, 1, 1L), # e1o1 Y1 = E
    list(10, 9, 7, 7L), # e5o6 Y7 = AB
    list(10, 10, 7, 7L), # ocu 10 -> 6 (manual AIM 2023)
    list(3, 1, 4, 3L), # e2o1 Y4 = C3
    list(6, 7, 6, 5L), # e4o4 Y6 = C1b
    list(9, 2, 3, 3L), # e5o2 Y3 = C3
    list(2, 8, 5, 4L), # e1o5 Y5 = C2
    list(5, 3, 2, 2L), # e3o3 Y2 = D
    list(8, 9, 1, 2L), # e4o6 Y1 = D
    list(10, 1, 7, 5L) # e5o1 Y7 = C1b
  )

  for (caso in casos) {
    out <- rec_nse_aim2023(caso[[1]], caso[[2]], caso[[3]])

    expect_identical(
      out,
      labelled::labelled(caso[[4]], labels = etiquetas_gse),
      info = paste(caso[1:3], collapse = "/")
    )
  }
})

gse_una_fila <- function(edu, ocu, tramo) {
  as.character(rec_nse_aim2023(edu, ocu, tramo, factor = TRUE))
}

test_that("RULE-020: rec_nse_aim2023 mapea cada código crudo de .edu_jh (1:10) a 5 niveles", {
  # Firma de cada nivel educativo con 4 sondas de una fila (ocu, tramo):
  # (1, 1), (1, 2), (1, 3), (7, 3). Ninguna toca las celdas que cambian.
  firma <- function(edu) {
    c(
      gse_una_fila(edu, 1, 1),
      gse_una_fila(edu, 1, 2),
      gse_una_fila(edu, 1, 3),
      gse_una_fila(edu, 7, 3)
    )
  }
  e1 <- c("E", "E", "D", "D")
  e2 <- c("E", "E", "D", "C3")
  e3 <- c("E", "D", "D", "C3")
  e4 <- c("E", "D", "C3", "C3")
  e5 <- c("D", "D", "C3", "C2")
  esperado <- list(e1, e1, e2, e3, e3, e4, e4, e4, e5, e5)

  for (edu in 1:10) {
    expect_identical(firma(edu), esperado[[edu]], info = paste("edu", edu))
  }
})

test_that("RULE-020: rec_nse_aim2023 mapea cada código crudo de .ocu_jh (1:10) a 6 niveles", {
  # Firma de cada nivel de ocupación con 5 sondas de una fila (edu, tramo):
  # (1, 1), (1, 2), (1, 3), (1, 5), (3, 3). Ninguna toca las celdas que cambian.
  firma <- function(ocu) {
    c(
      gse_una_fila(1, ocu, 1),
      gse_una_fila(1, ocu, 2),
      gse_una_fila(1, ocu, 3),
      gse_una_fila(1, ocu, 5),
      gse_una_fila(3, ocu, 3)
    )
  }
  o1 <- c("E", "E", "D", "C3", "D")
  o2 <- c("E", "D", "D", "C3", "D")
  o3 <- c("E", "D", "D", "C2", "D")
  o4 <- c("E", "D", "D", "C2", "C3")
  o5 <- c("E", "D", "C3", "C2", "C3")
  o6 <- c("D", "D", "C3", "C2", "C3")
  esperado <- list(o1, o2, o3, o3, o3, o3, o4, o5, o6, o6)

  for (ocu in 1:10) {
    expect_identical(firma(ocu), esperado[[ocu]], info = paste("ocu", ocu))
  }
})

test_that("RULE-020: rec_nse_aim2023 de una fila con 99 o NA en cualquier insumo da NA", {
  na_gse <- labelled::labelled(NA_integer_, labels = etiquetas_gse)

  expect_identical(rec_nse_aim2023(99, 1, 1), na_gse)
  expect_identical(rec_nse_aim2023(1, 99, 1), na_gse)
  expect_identical(rec_nse_aim2023(1, 1, 99), na_gse)
  expect_identical(rec_nse_aim2023(NA, 1, 1), na_gse)
})

test_that("RULE-021: rec_nse_aim2023(factor = TRUE) devuelve factor ordenado de 7 niveles", {
  out <- rec_nse_aim2023(9, 1, 1, factor = TRUE)

  expect_identical(class(out), c("ordered", "factor"))
  expect_identical(levels(out), c("E", "D", "C3", "C2", "C1b", "C1a", "AB"))
  expect_identical(as.character(out), "D")

  expect_identical(
    as.character(rec_nse_aim2023(1, 1, 99, factor = TRUE)),
    NA_character_
  )
})

test_that("RULE-019: rec_nse_aim2023 exige insumos de igual longitud", {
  expect_error(
    rec_nse_aim2023(1:2, 1, 1),
    "Todas las variables deben tener la misma longitud.",
    fixed = TRUE
  )
  expect_error(
    rec_nse_aim2023(1, 1:2, 1),
    "Todas las variables deben tener la misma longitud.",
    fixed = TRUE
  )
})

test_that("RULE-020: rec_nse_aim2023 rechaza códigos fuera de rango; .ocu_jh acepta 1:10", {
  # El mensaje tiene tilde ("códigos"): se compara solo la parte ASCII (D15).
  expect_error(
    rec_nse_aim2023(11, 1, 1),
    "'.edu_jh' fuera del rango 1-10, 99 (AIM).",
    fixed = TRUE
  )
  expect_error(
    rec_nse_aim2023(0, 1, 1),
    "'.edu_jh' fuera del rango 1-10, 99 (AIM).",
    fixed = TRUE
  )
  expect_error(
    rec_nse_aim2023(1, 11, 1),
    "'.ocu_jh' fuera del rango 1-10, 99 (AIM).",
    fixed = TRUE
  )
  expect_error(
    rec_nse_aim2023(1, 1, 8),
    "'.tramo_ingreso' fuera del rango 1-7, 99.",
    fixed = TRUE
  )
  expect_no_error(rec_nse_aim2023(1, 10, 1))
})

# rev_niveles -------------------------------------------------------------

test_that("RULE-027: rev_niveles.factor sin niveles_inv invierte todos los niveles y conserva label", {
  f <- structure(factor(c("a", "b"), levels = c("a", "b")), label = "L")

  out <- rev_niveles(f)

  expect_identical(
    out,
    structure(factor(c("a", "b"), levels = c("b", "a")), label = "L")
  )
})

test_that("RULE-027: rev_niveles.factor con niveles_inv los pone primero invertidos", {
  out <- rev_niveles(
    factor(c("a", "b", "c", "NS")),
    niveles_inv = c("a", "b", "c")
  )

  expect_identical(levels(out), c("c", "b", "a", "NS"))
  expect_identical(as.character(out), c("a", "b", "c", "NS"))
  expect_null(attr(out, "label"))
})

test_that("RULE-028: rev_niveles en labelled 2:5 da 4:1 con etiquetas desplazadas", {
  # defecto conocido: RULE-028 (cambia en Fase 2)
  x <- haven::labelled(c(2, 3, 4, 5), c(a = 2, b = 3, c = 4, d = 5))

  out <- rev_niveles(x)

  expect_identical(
    out,
    structure(
      c(4, 3, 2, 1),
      labels = c(a = 4, b = 3, c = 2, d = 1),
      class = "haven_labelled"
    )
  )
})

test_that("RULE-028: rev_niveles.numeric con rango_inv invierte solo dentro del rango", {
  expect_identical(
    rev_niveles(c(1, 2, 3, 4, 5, 9), rango_inv = c(1, 5)),
    c(5, 4, 3, 2, 1, 9)
  )
})

test_that("RULE-028: rev_niveles con NA o con un extremo ausente da NA", {
  # defecto conocido: RULE-028 (cambia en Fase 2)
  out_na <- rev_niveles(haven::labelled(c(1, NA, 3), c(a = 1, c = 3)))
  expect_identical(
    unclass(out_na),
    structure(c(NA, NA, NA), labels = c(a = NA, c = NA))
  )
  expect_identical(attr(out_na, "labels"), c(a = NA, c = NA))

  # ifelse() con condición NA devuelve logical NA.
  expect_identical(rev_niveles(c(1, 2, 3), rango_inv = c(1, 4)), c(NA, NA, NA))
})

test_that("RULE-029: rev_niveles.default invierte el orden de los elementos", {
  expect_identical(rev_niveles(c("a", "b", "c")), c("c", "b", "a"))
  expect_identical(rev_niveles(c(TRUE, FALSE, FALSE)), c(FALSE, FALSE, TRUE))
})

test_that("D19: rev_niveles devuelve clase 'haven_labelled' sola y x[1:2] / c(x, x) pierden etiquetas", {
  # defecto conocido: D19 (cambia en Fase 2)
  out <- rev_niveles(haven::labelled(
    c(2, 3, 4, 5),
    c(a = 2, b = 3, c = 4, d = 5)
  ))

  expect_identical(class(out), "haven_labelled")
  expect_null(attributes(out[1:2]))
  expect_null(attributes(c(out, out)))
  expect_identical(out[1:2], c(4, 3))
})

# fct_case_when -----------------------------------------------------------

test_that("RULE-031: fct_case_when ordena niveles según los lados derechos y agrega label", {
  reg <- c(15, 5, 13, 8, 1)

  out <- fct_case_when(
    reg == 15 ~ "Norte",
    reg == 5 ~ "Centro",
    reg == 13 ~ "RM",
    reg == 8 ~ "Sur",
    label = "Zona"
  )

  expect_identical(
    out,
    structure(
      factor(
        c("Norte", "Centro", "RM", "Sur", NA),
        levels = c("Norte", "Centro", "RM", "Sur")
      ),
      label = "Zona"
    )
  )
})

test_that("RULE-031: fct_case_when usa los niveles de un lado derecho factor y TRUE como default", {
  x <- c(1, 2, 3)
  niveles <- factor(c("bajo", "alto"), levels = c("bajo", "alto"))

  out <- fct_case_when(x == 1 ~ niveles[1], x == 2 ~ niveles[2], TRUE ~ "otro")

  expect_identical(levels(out), c("bajo", "alto", "otro"))
  expect_identical(as.character(out), c("bajo", "alto", "otro"))
  expect_null(attr(out, "label"))
})

test_that("RULE-031: fct_case_when sin argumentos falla", {
  expect_error(fct_case_when())
})

# rec_ortografia ----------------------------------------------------------

test_that("RULE-059: rec_ortografia corrige con distancia <= 2 y deja palabras sin candidato", {
  expect_identical(
    rec_ortografia(c("pais", "arbol", "xyzqwk")),
    c("país", "árbol", "xyzqwk")
  )
})

test_that("RULE-059: rec_ortografia con diccionario propio prefiere la primera palabra", {
  expect_identical(
    rec_ortografia(
      c("cosa", "caza", "zzzzzz"),
      sorted_words = c("casa", "caza")
    ),
    c("casa", "caza", "zzzzzz")
  )
  expect_identical(rec_ortografia(character(0)), character(0))
})

# varnames_to_label -------------------------------------------------------

# D16: con LANG=C janitor::make_clean_names() emite warnings de transliteración
# ("unable to translate", "invalid UTF-8") aunque los nombres sean ASCII. Se
# silencian SOLO esos warnings; cualquier otro sigue visible.
sin_warning_locale <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (
        grepl(
          "unable to translate|invalid UTF-8|native encoding",
          conditionMessage(w)
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

test_that("RULE-032: varnames_to_label exige al menos una columna que calce", {
  expect_error(
    sin_warning_locale(varnames_to_label(
      data.frame(a = 1),
      pattern_detect = "zzz"
    )),
    "sum(var_detect_l) > 0 is not TRUE",
    fixed = TRUE
  )
})

test_that("D19: varnames_to_label deja clase 'haven_labelled' sola y x[1] pierde la etiqueta", {
  # defecto conocido: D19 (cambia en Fase 2)
  out <- sin_warning_locale(varnames_to_label(
    data.frame(`a 1` = c(1, 2), b = 3, check.names = FALSE),
    pattern_detect = " \\d$",
    var_prefix = "p"
  ))

  expect_identical(names(out), c("p_1", "b"))
  expect_identical(class(out$p_1), "haven_labelled")
  expect_identical(attr(out$p_1, "label"), "a")
  expect_null(attributes(out$p_1[1]))
  expect_identical(class(out$b), "numeric")
})

df_acentos <- data.frame(
  `Edad años 1` = 1,
  `Región ñandú 2` = 2,
  `Opinión` = 3,
  check.names = FALSE
)

test_that("D16: varnames_to_label con nombres acentuados en UTF-8 no emite warnings", {
  # Con LANG=C janitor::make_clean_names emite warnings de transliteración (D16).
  skip_if_not(l10n_info()[["UTF-8"]], "D16: requiere locale UTF-8")

  expect_no_warning(
    out <- varnames_to_label(
      df_acentos,
      pattern_detect = " \\d$",
      var_prefix = "p"
    )
  )
  expect_identical(names(out), c("p_1", "p_2", "opinion"))
})

test_that("D16: varnames_to_label con nombres acentuados da los mismos nombres y etiquetas en cualquier locale", {
  # Los warnings de transliteración de LANG=C (D16) se silencian: se fija solo el resultado.
  out <- sin_warning_locale(
    varnames_to_label(df_acentos, pattern_detect = " \\d$", var_prefix = "p")
  )

  expect_identical(names(out), c("p_1", "p_2", "opinion"))
  expect_identical(attr(out$p_1, "label"), "Edad años")
  expect_identical(attr(out$p_2, "label"), "Región ñandú")
  expect_null(attr(out$opinion, "label"))
  expect_identical(
    vapply(out, \(x) class(x)[1], character(1), USE.NAMES = FALSE),
    c("haven_labelled", "haven_labelled", "numeric")
  )
})

test_that("RULE-032: varnames_to_label con pattern_extract distinto de pattern_detect", {
  out <- sin_warning_locale(varnames_to_label(
    data.frame(
      `first variable 1` = 1,
      `second variable 2` = 2,
      var_1 = 3L,
      check.names = FALSE
    ),
    pattern_detect = " \\d$",
    pattern_extract = "\\d$",
    var_prefix = "p"
  ))

  expect_identical(names(out), c("p1", "p2", "var_1"))
  expect_identical(attr(out$p1, "label"), "first variable")
  expect_identical(attr(out$p2, "label"), "second variable")
})
