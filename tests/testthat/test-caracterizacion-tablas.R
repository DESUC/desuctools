# Tests de caracterización: tabulación (R/tablas_output.R, R/tablas_survey.R).
#
# Fijan el comportamiento ACTUAL (legacy). Las salidas grandes se fijan con
# snapshots serializados en _snaps/caracterizacion-tablas.md.

# Datos sintéticos --------------------------------------------------------

df_tab <- data.frame(
  sexo = c("h", "h", "h", "m", "m", "m", "m", "h"),
  p1 = haven::labelled(
    c(1, 2, 1, 9, 2, 1, 2, 1),
    labels = c(Si = 1, No = 2, NS = 9),
    label = "Pregunta 1"
  ),
  nota = c(5, 7, 99, NA, 6, 4, 7, 3),
  wgt = c(1, 2, 1, 2, 1, 2, 1, 2)
)

svy_datos <- data.frame(
  p1 = haven::labelled(
    c(1, 2, 1, 9, 2, 1, 2, 1, 1, 2, 9, 1),
    labels = c(Si = 1, No = 2, NS = 9),
    label = "Pregunta 1"
  ),
  p2 = factor(c("a", "b", "b", "a", "c", "c", "c", "a", "a", "b", "a", "b")),
  nota = c(5, 7, 99, NA, 6, 4, 7, 3, 5, 6, 2, 7),
  g = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2),
  w = c(1, 2, 1, 2, 1, 2, 1, 2, 1.5, 0.5, 1, 1)
)

svy_diseno <- survey::svydesign(ids = ~1, weights = ~w, data = svy_datos)

# tabla_vars_segmentos (data.frame) ---------------------------------------

test_that("RULE-001: un peso NA excluye solo ese caso y avisa cuántos se excluyeron", {
  # Cambio aprobado (Fase 3, Q-001). Antes: la celda completa quedaba en 0.
  df <- data.frame(p = c("a", "a", "b"), s = c("x", "x", "x"), w = c(1, NA, 1))

  expect_warning(
    tab <- tabla_vars_segmentos(df, p, s, .wt = w),
    "Se excluyeron 1 casos con ponderador NA."
  )

  expect_s3_class(tab, "tbl_df")
  expect_identical(as.character(tab$pregunta_cat), c("a", "b"))
  expect_identical(tab$casos, c(1, 1))
  expect_identical(tab$prop, c(0.5, 0.5))
})

test_that("RULE-001: el segmento NA es una categoría más", {
  # Cambio aprobado (Fase 3, Q-001). Antes: las filas con segmento NA desaparecían.
  df <- data.frame(p = c("a", "b", "b"), s = c("x", NA, "x"))

  tab <- tabla_vars_segmentos(df, p, s)

  expect_identical(as.character(tab$segmento_cat), c("x", "x", NA, NA))
  expect_identical(tab$casos, c(1, 1, 0, 1))
  expect_identical(tab$prop, c(0.5, 0.5, 0, 1))

  tab_tot <- tabla_vars_segmentos(df, p, s, total = TRUE)
  expect_identical(
    as.character(tab_tot$segmento_cat),
    c("x", "x", NA, NA, "Total", "Total")
  )
  expect_identical(levels(tab_tot$segmento_cat), c("x", NA, "Total"))
  expect_identical(tab_tot$casos, c(1, 1, 0, 1, 1, 2))
  expect_equal(tab_tot$prop, c(0.5, 0.5, 0, 1, 1 / 3, 2 / 3))
})

test_that("RULE-002: un segmento sin casos da prop = 0 (no NaN)", {
  df <- data.frame(
    p = c("a", "b"),
    s = factor(c("x", "x"), levels = c("x", "z"))
  )

  tab <- tabla_vars_segmentos(df, p, s)

  expect_identical(as.character(tab$segmento_cat), c("x", "x", "z", "z"))
  expect_identical(tab$casos, c(1, 1, 0, 0))
  expect_identical(tab$prop, c(0.5, 0.5, 0, 0))
})

test_that("RULE-003: prop y prop_val de labelled con miss = 9 (sin segmento)", {
  df <- data.frame(
    v = haven::labelled(c(rep(1, 6), rep(2, 3), 9), c(Si = 1, No = 2, NS = 9))
  )

  tab <- tabla_vars_segmentos(df, v, miss = 9)

  expect_identical(
    names(tab),
    c(
      "segmento_var",
      "segmento_lab",
      "segmento_cat",
      "pregunta_var",
      "pregunta_lab",
      "pregunta_cat",
      "casos",
      "prop",
      "prop_val"
    )
  )
  expect_identical(as.character(tab$segmento_cat), rep("Total", 3))
  expect_identical(as.character(tab$pregunta_cat), c("Si", "No", "NS"))
  expect_equal(tab$prop, c(0.6, 0.3, 0.1))
  expect_equal(tab$prop_val, c(2 / 3, 1 / 3, NA))
})

test_that("RULE-005 RULE-002 RULE-008: total = TRUE agrega segmento Total y cuenta celdas vacías con 0", {
  df <- data.frame(
    p = c("a", "b", "b", "a", "x"),
    s = c("h", "h", "h", "m", "m")
  )

  tab <- tabla_vars_segmentos(df, p, s, miss = "x", total = TRUE)

  expect_identical(levels(tab$segmento_cat), c("h", "m", "Total"))
  expect_identical(
    as.character(tab$segmento_cat),
    rep(c("h", "m", "Total"), each = 3)
  )
  expect_identical(as.character(tab$pregunta_cat), rep(c("a", "b", "x"), 3))
  expect_equal(tab$casos, c(1, 2, 0, 1, 0, 1, 2, 2, 1))
  expect_equal(tab$prop, c(1 / 3, 2 / 3, 0, 0.5, 0, 0.5, 0.4, 0.4, 0.2))
  expect_equal(tab$prop_val, c(1 / 3, 2 / 3, NA, 1, 0, NA, 0.5, 0.5, NA))
})

test_that("RULE-006: media ponderada de numérica con miss = 99 y Total", {
  df <- data.frame(nota = c(5, 7, 99, NA), sexo = c("h", "h", "m", "m"))

  tab <- tabla_vars_segmentos(df, nota, sexo, miss = 99, total = TRUE)

  expect_identical(as.character(tab$segmento_cat), c("h", "m", "Total"))
  expect_identical(tab$pregunta_cat, rep("mean", 3))
  expect_identical(tab$casos, c(2, 2, 4))
  expect_identical(tab$casos_val, c(2, 0, 2))
  expect_identical(tab$mean, c(6, NA, 6))
})

test_that("RULE-007: numérica con etiquetas solo para códigos de miss se promedia", {
  # Cambio aprobado (Fase 3, Q-007). Antes: una fila por cada edad.
  df <- data.frame(edad = haven::labelled(c(30, 45, 60, 99), c(NS = 99)))

  tab <- tabla_vars_segmentos(df, edad, miss = 99)

  expect_identical(tab$pregunta_cat, "mean")
  expect_equal(tab$casos_val, 3)
  expect_equal(tab$mean, 45)

  # Sin miss sigue siendo categórica.
  tab_cat <- tabla_vars_segmentos(df, edad)
  expect_identical(
    as.character(tab_cat$pregunta_cat),
    c("30", "45", "60", "NS")
  )

  # Con diseño complejo, lo mismo.
  dis <- survey::svydesign(
    ids = ~1,
    weights = ~w,
    data = cbind(df, w = c(1, 1, 2, 1))
  )
  tab_svy <- svy_tabla_vars_segmentos(dis, edad, miss = 99)
  expect_identical(tab_svy$pregunta_cat, "mean")
  expect_equal(tab_svy$mean, (30 + 45 + 2 * 60) / 4)
})

test_that("RULE-007: labelled sin etiquetas se promedia", {
  df <- data.frame(x = haven::labelled(c(1, 2, 3)))

  tab <- tabla_vars_segmentos(df, x)

  expect_identical(tab$pregunta_cat, "mean")
  expect_identical(tab$mean, 2)
})

test_that("RULE-009: vars() se acepta como c() y varias variables y segmentos se apilan", {
  tab_c <- tabla_vars_segmentos(
    df_tab,
    c(p1, nota),
    c(sexo),
    .wt = wgt,
    miss = c(9, 99)
  )
  tab_vars <- tabla_vars_segmentos(
    df_tab,
    dplyr::vars(p1, nota),
    dplyr::vars(sexo),
    .wt = wgt,
    miss = c(9, 99)
  )

  expect_identical(tab_c, tab_vars)
  expect_identical(unique(tab_c$pregunta_var), c("p1", "nota"))
  expect_identical(unique(tab_c$pregunta_lab), c("Pregunta 1", "-"))
})

test_that("RULE-001 RULE-003 RULE-005 RULE-006: snapshot de tabla_vars_segmentos ponderada", {
  tab <- tabla_vars_segmentos(
    df_tab,
    .vars = c(p1, nota),
    .segmentos = sexo,
    .wt = wgt,
    miss = c(9, 99),
    total = TRUE
  )

  expect_snapshot_value(tab, style = "serialize")
})

# tabla_categorias --------------------------------------------------------

test_that("RULE-004: tabla_categorias excluye el código miss en labelled", {
  # Cambio aprobado (Fase 3, Q-004). Antes: prop_val igual a prop.
  df <- data.frame(v = haven::labelled(c(1, 1, 9), c(Si = 1, NS = 9)))

  tab <- tabla_categorias(df, v, miss = 9)

  expect_identical(as.character(tab$pregunta_cat), c("Si", "NS"))
  expect_equal(tab$prop, c(2 / 3, 1 / 3))
  expect_equal(tab$prop_val, c(1, NA))
})

test_that("RULE-004: tabla_categorias sí excluye miss dado como etiqueta", {
  df <- data.frame(v = haven::labelled(c(1, 1, 9), c(Si = 1, NS = 9)))

  tab <- tabla_categorias(df, v, miss = "NS")

  expect_equal(tab$prop_val, c(1, NA))
})

test_that("RULE-001 RULE-008: tabla_categorias con pesos, NA explícito y varias variables", {
  df <- data.frame(
    a = c("x", "y", NA, "x"),
    b = factor(c("u", "u", "v", "v"), levels = c("u", "v", "w")),
    w = c(1, 2, 3, 4)
  )

  tab <- tabla_categorias(df, a, b, .wt = w)

  expect_s3_class(tab, "data.frame")
  expect_identical(
    names(tab),
    c("pregunta_var", "pregunta_lab", "pregunta_cat", "casos", "prop")
  )
  expect_identical(tab$pregunta_var, c("a", "a", "a", "b", "b", "b"))
  expect_identical(
    as.character(tab$pregunta_cat),
    c("x", "y", NA, "u", "v", "w")
  )
  expect_equal(tab$casos, c(5, 2, 3, 3, 7, 0))
  expect_equal(tab$prop, c(0.5, 0.2, 0.3, 0.3, 0.7, 0))
})

test_that("RULE-001: tabla_categorias excluye el caso con peso NA y avisa", {
  # Cambio aprobado (Fase 3, Q-001). Antes: la celda quedaba en 0.
  df <- data.frame(a = c("x", "x", "y"), w = c(1, NA, 1))

  expect_warning(
    tab <- tabla_categorias(df, a, .wt = w),
    "Se excluyeron 1 casos con ponderador NA."
  )

  expect_equal(tab$casos, c(1, 1))
  expect_equal(tab$prop, c(0.5, 0.5))
})

# Diseño complejo ---------------------------------------------------------

test_that("RULE-010: svy_tabla_vars_segmentos rechaza un data.frame plano", {
  expect_error(
    svy_tabla_vars_segmentos(data.frame(p = 1), p),
    "Se necesita un data.frame con diseno complejo",
    fixed = TRUE
  )
})

test_that("RULE-012: svy_tabla_vars_segmentos entrega columnas de casos, prop, IC y diff_sig", {
  tab <- svy_tabla_vars_segmentos(svy_diseno, p2, g)

  expect_s3_class(tab, "tbl_df")
  expect_identical(
    names(tab),
    c(
      "segmento_var",
      "segmento_lab",
      "segmento_cat",
      "pregunta_var",
      "pregunta_lab",
      "pregunta_cat",
      "casos_unwt",
      "casos",
      "casos_se",
      "prop",
      "prop_low",
      "prop_upp",
      "prop_se",
      "diff_sig"
    )
  )
  expect_identical(nrow(tab), 6L)
  expect_identical(tab$casos_unwt, c(2L, 2L, 2L, 3L, 2L, 1L))
  expect_equal(tab$casos, c(3, 3, 3, 4.5, 1.5, 1))
  expect_equal(tab$prop, c(1 / 3, 1 / 3, 1 / 3, 4.5 / 7, 1.5 / 7, 1 / 7))
})

test_that("RULE-012 RULE-013 RULE-014 RULE-015: snapshot de svy_tabla_vars_segmentos con miss", {
  tab <- svy_tabla_vars_segmentos(
    svy_diseno,
    .vars = c(p1, p2, nota),
    .segmentos = g,
    miss = c(9, 99)
  )

  expect_snapshot_value(tab, style = "serialize", tolerance = 1e-10)
})

test_that("RULE-012: svy_tabla_vars_segmentos sin segmentos usa Total", {
  tab <- svy_tabla_vars_segmentos(svy_diseno, p2)

  expect_identical(unique(tab$segmento_var), "Total")
  expect_identical(as.character(unique(tab$segmento_cat)), "Total")
  expect_equal(sum(tab$prop), 1)
})

test_that("RULE-012: celdas vacías conservan fila con casos 0, prop 0 e IC NaN", {
  dis <- survey::svydesign(
    ids = ~1,
    weights = ~w,
    data = data.frame(
      p = factor(c("a", "b", "b", "a", "c", "c", "c", "a")),
      g = c(1, 1, 1, 1, 2, 2, 2, 2),
      w = c(1, 2, 1, 2, 1, 2, 1, 2)
    )
  )

  tab <- svy_tabla_vars_segmentos(dis, p, g)

  vacia <- tab$casos_unwt == 0
  expect_identical(which(vacia), c(3L, 5L))
  expect_identical(tab$casos[vacia], c(0, 0))
  expect_identical(tab$prop[vacia], c(0, 0))
  expect_true(all(is.nan(tab$prop_low[vacia])))
  expect_true(all(is.nan(tab$prop_upp[vacia])))
  # Q-015: contra la primera categoría del segmento; las vacías quedan NA.
  expect_identical(tab$diff_sig, c(FALSE, FALSE, NA, FALSE, NA, FALSE))
})

test_that("RULE-012: tabla_vars_segmentos.survey.design2 y .tbl_svy dan el mismo resultado", {
  skip_if_not_installed("srvyr")
  tab_design2 <- tabla_vars_segmentos(
    svy_diseno,
    c(p1, nota),
    g,
    miss = c(9, 99)
  )
  tab_tbl_svy <- tabla_vars_segmentos(
    srvyr::as_survey_design(svy_diseno),
    c(p1, nota),
    g,
    miss = c(9, 99)
  )
  tab_svy <- svy_tabla_vars_segmentos(
    svy_diseno,
    c(p1, nota),
    g,
    miss = c(9, 99)
  )

  expect_identical(tab_design2, tab_tbl_svy)
  expect_identical(tab_design2, tab_svy)
})

test_that("RULE-012: vartype = 'se' omite el IC y la columna diff_sig", {
  tab <- svy_tabla_vars_segmentos(svy_diseno, p2, vartype = "se")

  expect_false(any(c("prop_low", "prop_upp", "diff_sig") %in% names(tab)))
  expect_true("prop_se" %in% names(tab))
})

# svy_diff_sig ------------------------------------------------------------

test_that("RULE-015: svy_diff_sig compara cada fila contra la primera", {
  # Cambio aprobado (Fase 3, Q-015). Antes: TRUE si no se traslapaba con alguna otra.
  d <- data.frame(
    cat = c("a", "b", "c"),
    prop_low = c(0.30, 0.20, 0.05),
    prop_upp = c(0.50, 0.40, 0.15),
    casos = c(10, 10, 10)
  )

  out <- svy_diff_sig(d)

  expect_identical(names(out), c(names(d), "diff_sig"))
  expect_identical(out$diff_sig, c(FALSE, FALSE, TRUE))
})

test_that("RULE-015: svy_diff_sig excluye categorías missing y usa la primera válida como referencia", {
  d <- data.frame(
    pregunta_cat = factor(
      c("NS", "a", "b", NA),
      levels = c("NS", "a", "b", NA),
      exclude = NULL
    ),
    prop_low = c(0.01, 0.30, 0.05, 0.40),
    prop_upp = c(0.05, 0.50, 0.15, 0.60),
    casos = c(5, 10, 10, 3)
  )

  expect_identical(
    svy_diff_sig(d, miss = "NS")$diff_sig,
    c(NA, FALSE, TRUE, NA)
  )
})

test_that("RULE-015: svy_diff_sig deja NA las filas con casos = 0", {
  d0 <- data.frame(
    prop_low = c(0.30, 0.35, 0.05),
    prop_upp = c(0.50, 0.45, 0.15),
    casos = c(10, 0, 10)
  )
  expect_identical(svy_diff_sig(d0)$diff_sig, c(FALSE, NA, TRUE))

  d_sin_casos <- data.frame(prop_low = c(0.30, 0.35), prop_upp = c(0.50, 0.45))
  expect_identical(svy_diff_sig(d_sin_casos)$diff_sig, c(FALSE, FALSE))
})

test_that("RULE-015: svy_diff_sig con IC que solo se tocan en un extremo da FALSE", {
  # Comparación estricta (<, >): low = upp del otro no cuenta como no traslape.
  d <- data.frame(
    prop_low = c(0.5, 0.25),
    prop_upp = c(0.75, 0.5),
    casos = c(5, 5)
  )

  expect_identical(svy_diff_sig(d)$diff_sig, c(FALSE, FALSE))
})

test_that("RULE-015: svy_diff_sig sin columna casos compara todas las filas", {
  # Antes: sin `casos` todas las filas quedaban en FALSE (defecto corregido).
  d <- data.frame(prop_low = c(0.30, 0.05), prop_upp = c(0.50, 0.15))

  expect_identical(svy_diff_sig(d)$diff_sig, c(FALSE, TRUE))
  expect_identical(
    svy_diff_sig(cbind(d, casos = c(1, 1)))$diff_sig,
    c(FALSE, TRUE)
  )
})

test_that("RULE-015: en medias, cada segmento se compara contra el primero", {
  dis <- survey::svydesign(
    ids = ~1,
    weights = ~w,
    data = data.frame(
      y = c(1, 2, 1, 2, 10, 11, 10, 11, 1.5, 1.5, NA, NA),
      g = factor(
        rep(c("a", "b", "c"), each = 4),
        levels = c("a", "b", "c", "d")
      ),
      w = 1
    )
  )

  tab <- svy_tabla_vars_segmentos(dis, y, g)

  # d: sin casos; c: sin casos válidos de y hasta 2 de 4.
  expect_identical(tab$diff_sig, c(FALSE, TRUE, FALSE, NA))
})

test_that("RULE-015: svy_diff_sig exige exactamente columnas _low y _upp", {
  expect_error(
    svy_diff_sig(data.frame(prop = 1)),
    "Se necesita el intervalo de confianza con variables '_upp' y '_low'",
    fixed = TRUE
  )
  expect_error(
    svy_diff_sig(data.frame(a_low = 1, a_upp = 2, b_low = 1, b_upp = 2)),
    "Se necesita el intervalo de confianza",
    fixed = TRUE
  )
})
