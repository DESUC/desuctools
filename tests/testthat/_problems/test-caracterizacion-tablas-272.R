# Extracted from test-caracterizacion-tablas.R:272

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
tab <- svy_tabla_vars_segmentos(
    svy_diseno,
    .vars = c(p1, p2, nota),
    .segmentos = g,
    miss = c(9, 99)
  )
expect_snapshot_value(tab, style = "serialize", tolerance = 1e-10)
