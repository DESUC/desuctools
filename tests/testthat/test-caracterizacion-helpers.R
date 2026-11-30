# Tests de caracterización: helpers de variables y formato
# (R/helpers_variables.R, R/format_print.R). Fijan el comportamiento ACTUAL.

# shift_missing -----------------------------------------------------------

test_that("RULE-049: shift_missing mueve la segunda mención cuando la primera es missing", {
  df <- data.frame(p1 = c(88, 2, NA, 77, 99), p2 = c(3, 5, 4, 99, 1))

  out <- shift_missing(df, p1, p2)

  expect_identical(out$p1, c(3, 2, 4, 99, 1))
  expect_identical(out$p2, c(NA, 5, NA, NA, NA))
})

test_that("RULE-049: shift_missing sin .var2 deja NA en la primera", {
  out <- shift_missing(data.frame(p1 = c(99, 1, 77)), p1)

  expect_identical(out$p1, c(NA, 1, NA))
})

test_that("RULE-049: shift_missing con missing propio", {
  out <- shift_missing(
    data.frame(p1 = c(9, 99), p2 = c(1, 2)),
    p1,
    p2,
    missing = 9
  )

  expect_identical(out$p1, c(1, 99))
  expect_identical(out$p2, c(NA, 2))
})

# str_collapse / str_entre / str_entre_parentesis ---------------------------

test_that("str_collapse une valores con ', ' por defecto o con separador propio", {
  df <- data.frame(x = c("a", "b", "c"))

  expect_identical(str_collapse(df, x), "a, b, c")
  expect_identical(str_collapse(df, x, collapse = " | "), "a | b | c")
  expect_identical(str_collapse(data.frame(x = 1:3), x, ""), "123")
})

test_that("RULE-053: str_entre extrae entre delimitadores y conserva nombres", {
  expect_identical(
    str_entre(c(n = "P1 [ abc  def ] fin"), ini = "\\[", fin = "\\]"),
    c(n = "abc def")
  )
  expect_identical(
    str_entre("sin delimitador", ini = "\\[", fin = "\\]"),
    NA_character_
  )
  expect_identical(str_entre("  texto  libre "), "texto libre")
})

test_that("RULE-053: str_entre_parentesis extrae texto o devuelve el original", {
  out <- str_entre_parentesis(
    c(a = "P1 (Confianza) Gobierno", b = "sin parentesis", c = NA, d = "( x )")
  )

  expect_identical(
    out,
    c(a = "Confianza", b = "sin parentesis", c = NA, d = "x")
  )
})

test_that("RULE-053: str_entre_parentesis toma desde el primer '(' hasta el último ')'", {
  expect_identical(str_entre_parentesis("a (b) c (d) e"), "b) c (d")
  # Con vector vacío, ifelse() devuelve logical(0).
  expect_identical(str_entre_parentesis(character(0)), logical(0))
})

# digitos_entero ----------------------------------------------------------

test_that("RULE-050: digitos_entero reescala a N dígitos enteros; 0 da NaN", {
  expect_equal(
    digitos_entero(c(0.1234, 1234, -12345), digits = 3),
    c(123.4, 123.4, -123.45)
  )
  expect_equal(digitos_entero(c(5, 123456)), c(50, 12.3456))
  expect_identical(digitos_entero(0), NaN)
})

# is_email ----------------------------------------------------------------

test_that("RULE-052: is_email no está anclado y distingue mayúsculas", {
  expect_identical(
    is_email(c(
      "a@b.cl",
      "ab.cl",
      "A@B.CL",
      "x a@b.cl",
      "nombre.apellido@dominio.com",
      NA
    )),
    c(TRUE, FALSE, FALSE, TRUE, TRUE, NA)
  )
})

# fct_reorder_cat ---------------------------------------------------------

test_that("RULE-051: fct_reorder_cat ordena preguntas por el valor de cat_orden", {
  f <- factor(c("A", "A", "B", "B"))
  cat <- c("Muy de acuerdo", "Otro", "Muy de acuerdo", "Otro")

  out <- fct_reorder_cat(
    f,
    cat,
    c(0.6, 0.4, 0.4, 0.6),
    cat_orden = "Muy de acuerdo"
  )
  out_desc <- fct_reorder_cat(
    f,
    cat,
    c(0.6, 0.4, 0.4, 0.6),
    cat_orden = "Muy de acuerdo",
    .desc = TRUE
  )

  expect_identical(levels(out), c("B", "A"))
  expect_identical(as.character(out), c("A", "A", "B", "B"))
  expect_identical(levels(out_desc), c("A", "B"))
})

# format_clp / format_dinero / format_num ---------------------------------

test_that("RULE-054: format_clp agrega prefijo CLP y rellena al mismo ancho", {
  expect_identical(format_clp(1234567), "CLP 1.234.567")
  expect_identical(format_clp(c(1, 1e6)), c("CLP         1", "CLP 1.000.000"))
  expect_identical(format_clp(-1234567.891, digits = 1), "CLP -1.234.568")
})

test_that("RULE-054: format_dinero usa '$ ', redondea al par y muestra NA", {
  expect_identical(format_dinero(2.5), "$ 2")
  expect_identical(format_dinero(3.5), "$ 4")
  expect_identical(format_dinero(c(2.5, NA)), c("$  2", "$ NA"))
  expect_identical(format_dinero(1500000), "$ 1.500.000")
})

test_that("RULE-054: format_num usa ',' decimal y '.' de miles sin prefijo", {
  expect_identical(format_num(1234.5678, digits = 2), "1.234,57")
  expect_identical(format_num(0.5), "0")
  expect_identical(format_num(1e9), "1.000.000.000")
})
