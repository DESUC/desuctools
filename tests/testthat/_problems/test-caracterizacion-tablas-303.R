# Extracted from test-caracterizacion-tablas.R:303

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "desuctools", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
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

# test -------------------------------------------------------------------------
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
expect_identical(tab$diff_sig, c(FALSE, FALSE, NA, NA, FALSE, FALSE))
