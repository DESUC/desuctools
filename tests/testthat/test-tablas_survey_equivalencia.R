# Equivalencia survey contra la línea base srvyr (Fase 3) ----
# Oráculo: fixtures/svy_baseline_srvyr.rds, generado con la versión que
# usaba srvyr (ver fixtures/make_svy_fixtures.R). Tolerancia 1e-10.

svy_datos <- readRDS(test_path("fixtures", "svy_datos.rds"))
svy_base <- readRDS(test_path("fixtures", "svy_baseline_srvyr.rds"))
svy_dis <- svy_disenos(svy_datos)

for (nd in names(svy_dis)) {
  for (nc in names(svy_casos())) {
    test_that(paste("survey reproduce srvyr:", nd, nc), {
      obtenido <- svy_correr_caso(svy_dis[[nd]], svy_casos()[[nc]])
      esperado <- svy_base[[nd]][[nc]]
      # diff_sig cambia por decisión (Q-015); se prueba aparte.
      obtenido$diff_sig <- NULL
      esperado$diff_sig <- NULL
      # Con prop = 1, srvyr daba NaN o [1, 1] según el redondeo de la
      # plataforma. Ahora es siempre NaN; se prueba aparte.
      if ("prop_low" %in% names(esperado)) {
        uno <- which(esperado$prop > 1 - 1e-12)
        esperado$prop_low[uno] <- NaN
        esperado$prop_upp[uno] <- NaN
      }
      expect_equal(obtenido, esperado, tolerance = 1e-10)
    })
  }
}

test_that("tbl_svy de srvyr entrega lo mismo que survey.design2", {
  skip_if_not_installed("srvyr")
  s <- srvyr::as_survey_design(
    svy_datos$estrat_conglom,
    ids = psu,
    strata = estrato,
    weights = peso,
    nest = TRUE
  )
  expect_equal(
    svy_correr_caso(s, svy_casos()$miss),
    svy_correr_caso(svy_dis$estrat_conglom, svy_casos()$miss),
    tolerance = 1e-10
  )
})

test_that("diseño posestratificado coincide con survey::svyby (srvyr fallaba)", {
  dp <- svy_diseno_post(svy_datos)
  r <- svy_tabla_vars_segmentos(
    dp,
    .vars = c(p_fct, p_num_na),
    .segmentos = zona,
    miss = 99
  )
  r_fct <- r[r$pregunta_var == "p_fct" & r$casos > 0, ]
  ref <- survey::svyby(~p_fct, ~zona, dp, survey::svymean)
  expect_equal(
    r_fct$prop[r_fct$segmento_cat == "Urbana" & r_fct$pregunta_cat == "Sí"],
    unname(ref[[2]][1]),
    tolerance = 1e-10
  )
  expect_equal(
    r_fct$prop_se[r_fct$segmento_cat == "Urbana" & r_fct$pregunta_cat == "Sí"],
    unname(survey::SE(ref)[1, 1]),
    tolerance = 1e-10
  )
  tot <- survey::svytotal(~ I(zona == 1 & p_fct == "Sí"), dp)
  expect_equal(
    r_fct$casos_se[r_fct$segmento_cat == "Urbana" & r_fct$pregunta_cat == "Sí"],
    unname(survey::SE(tot)[2]),
    tolerance = 1e-10
  )
  ci <- survey::svyciprop(
    ~ I(p_fct == "Sí"),
    subset(dp, zona == 1),
    method = "xlogit",
    df = survey::degf(dp)
  )
  expect_equal(
    c(r_fct$prop_low[1], r_fct$prop_upp[1]),
    unname(as.vector(attr(ci, "ci"))),
    tolerance = 1e-10
  )
  r_num <- r[r$pregunta_var == "p_num_na" & r$casos > 0, ]
  dpv <- subset(dp, !is.na(p_num_na) & p_num_na != 99)
  m <- survey::svyby(~p_num_na, ~zona, dpv, survey::svymean, na.rm = TRUE)
  expect_equal(r_num$mean, unname(stats::coef(m)), tolerance = 1e-10)
  expect_equal(r_num$mean_se, unname(survey::SE(m)), tolerance = 1e-10)
})

test_that("diseños de pesos replicados usan la ruta srvyr", {
  skip_if_not_installed("srvyr")
  rep <- srvyr::as_survey_rep(
    survey::as.svrepdesign(
      svy_dis$ponderado_simple,
      type = "bootstrap",
      replicates = 20
    )
  )
  r <- svy_tabla_vars_segmentos(rep, .vars = p_fct, .segmentos = sexo)
  ref <- survey::svyby(~p_fct, ~sexo, rep, survey::svymean)
  expect_equal(
    r$prop[r$pregunta_cat == "Sí"],
    unname(ref[[2]]),
    tolerance = 1e-10
  )
})

test_that("casos_se = FALSE omite casos_se y casos_val_se sin cambiar lo demás (Q-CASOS_SE)", {
  completo <- svy_correr_caso(svy_dis$estrat_conglom, svy_casos()$miss)
  caso <- svy_casos()$miss
  caso$args$casos_se <- FALSE
  sin_se <- svy_correr_caso(svy_dis$estrat_conglom, caso)
  expect_false(any(c("casos_se", "casos_val_se") %in% names(sin_se)))
  expect_equal(
    sin_se,
    completo[setdiff(names(completo), c("casos_se", "casos_val_se"))],
    tolerance = 1e-12
  )
  sin_se_df <- tabla_vars_segmentos(
    svy_dis$estrat_conglom,
    p_fct,
    sexo,
    casos_se = FALSE
  )
  expect_false("casos_se" %in% names(sin_se_df))
})
