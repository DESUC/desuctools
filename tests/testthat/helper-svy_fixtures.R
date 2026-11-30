# Diseños complejos de prueba (Fase 3). Los datos están en
# fixtures/svy_datos.rds y la línea base srvyr en
# fixtures/svy_baseline_srvyr.rds (ver fixtures/make_svy_fixtures.R).

svy_disenos <- function(datos) {
  d1 <- survey::svydesign(
    ids = ~psu,
    strata = ~estrato,
    weights = ~peso,
    nest = TRUE,
    data = datos$estrat_conglom
  )
  d2 <- survey::svydesign(
    ids = ~psu,
    strata = ~estrato,
    weights = ~peso,
    fpc = ~N,
    nest = TRUE,
    data = datos$estrat_fpc
  )
  d3 <- survey::svydesign(
    ids = ~1,
    weights = ~peso,
    data = datos$ponderado_simple
  )
  list(estrat_conglom = d1, estrat_fpc = d2, ponderado_simple = d3)
}

svy_casos <- function() {
  vars <- c(
    "p_fct",
    "p_lab",
    "p_chr",
    "p_raro",
    "p_num",
    "p_num_na",
    "p_num_seg",
    "p_lab_seg"
  )
  list(
    defecto = list(vars = vars, segs = c("sexo", "zona", "gse"), args = list()),
    sin_segmento = list(vars = vars, segs = NULL, args = list()),
    miss = list(
      vars = vars,
      segs = c("sexo", "gse"),
      args = list(miss = c(9, 99, "NS/NR"))
    ),
    solo_se = list(vars = vars, segs = "zona", args = list(vartype = "se")),
    todos_vartype = list(
      vars = vars,
      segs = "sexo",
      args = list(vartype = c("ci", "se", "var", "cv"))
    ),
    nivel_90 = list(
      vars = vars,
      segs = "gse",
      args = list(level = 0.90, miss = 9)
    )
  )
}

svy_correr_caso <- function(diseno, caso) {
  suppressWarnings(do.call(
    svy_tabla_vars_segmentos,
    c(list(.df = diseno, .vars = caso$vars, .segmentos = caso$segs), caso$args)
  ))
}

# Diseño posestratificado. Con srvyr (legacy) svy_tabla_vars_segmentos()
# falla con "incorrect number of dimensions" (x$prob[i, ]), así que no
# tiene línea base srvyr: se contrasta contra survey::svyby directo.
svy_diseno_post <- function(datos) {
  d <- survey::svydesign(
    ids = ~psu,
    strata = ~estrato,
    weights = ~peso,
    fpc = ~N,
    nest = TRUE,
    data = datos$estrat_fpc
  )
  pob_sexo <- data.frame(
    sexo = factor(c("Hombre", "Mujer"), levels = levels(datos$estrat_fpc$sexo)),
    Freq = c(9000, 11000)
  )
  survey::postStratify(d, ~sexo, pob_sexo)
}
