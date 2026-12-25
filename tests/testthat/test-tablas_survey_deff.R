datos_svy <- readRDS(test_path("fixtures", "svy_datos.rds"))
disenos <- svy_disenos(datos_svy)

test_that("deff = FALSE no agrega columnas y deff = TRUE no cambia las demás", {
  for (d in disenos) {
    base <- svy_tabla_vars_segmentos(d, c(p_fct, p_num), sexo)
    con <- svy_tabla_vars_segmentos(d, c(p_fct, p_num), sexo, deff = TRUE)

    expect_setequal(setdiff(names(con), names(base)), c("deff", "gl", "n_upm"))
    expect_identical(con[names(base)], base)
  }
})

test_that("deff, gl y n_upm coinciden con survey en cada segmento", {
  for (nombre in names(disenos)) {
    d <- disenos[[nombre]]
    d$variables$p_x <- forcats::fct_na_value_to_level(factor(d$variables$p_fct))
    tab_cat <- svy_tabla_vars_segmentos(d, p_x, sexo, deff = TRUE)
    tab_num <- svy_tabla_vars_segmentos(d, p_num_na, sexo, deff = TRUE)

    for (s in levels(d$variables$sexo)) {
      sub <- d[which(d$variables$sexo == s), ]

      ref <- survey::svymean(~p_x, sub, deff = "replace")
      obs <- tab_cat[tab_cat$segmento_cat %in% s, ]
      expect_equal(obs$prop, as.vector(coef(ref)), info = nombre)
      expect_equal(obs$deff, as.vector(survey::deff(ref)), info = nombre)
      expect_identical(unique(obs$gl), as.integer(survey::degf(sub)))
      expect_identical(
        unique(obs$n_upm),
        length(unique(sub$cluster[, 1]))
      )

      # Numérica: solo los casos válidos.
      val <- sub[which(!is.na(sub$variables$p_num_na)), ]
      ref <- survey::svymean(~p_num_na, val, deff = "replace")
      obs <- tab_num[tab_num$segmento_cat %in% s, ]
      expect_equal(obs$deff, as.vector(survey::deff(ref)), info = nombre)
      expect_identical(obs$gl, as.integer(survey::degf(val)))
      expect_identical(obs$n_upm, length(unique(val$cluster[, 1])))
    }
  }
})

test_that("deff es NA sin variabilidad o con un segmento vacío", {
  df <- data.frame(
    p = factor(rep("a", 4), levels = c("a", "b")),
    y = c(1, 2, 3, 4),
    s = factor(c("h", "h", "h", "h"), levels = c("h", "m"))
  )
  d <- survey::svydesign(ids = ~1, weights = rep(1, 4), data = df)

  cat <- svy_tabla_vars_segmentos(d, p, s, deff = TRUE)
  num <- svy_tabla_vars_segmentos(d, y, s, deff = TRUE)

  expect_identical(cat$deff, rep(NA_real_, 4))
  expect_identical(cat$n_upm, c(4L, 4L, 0L, 0L))
  expect_equal(num$deff, c(1, NA))
  expect_identical(num$gl, c(3L, 0L))
})

test_that("deff = TRUE funciona con miss y con un diseño de srvyr", {
  skip_if_not_installed("srvyr")
  d <- srvyr::as_survey(disenos$estrat_conglom)

  tab <- tabla_vars_segmentos(d, p_lab, miss = 9, deff = TRUE)

  expect_true(all(c("prop_val", "deff") %in% names(tab)))
})

test_that("con pesos replicados deff = TRUE falla y la media usa la ruta srvyr", {
  skip_if_not_installed("srvyr")
  # survey usa argumentos abreviados: con check estricto emite warnings propios.
  withr::local_options(warnPartialMatchArgs = FALSE)
  rep_svy <- srvyr::as_survey(survey::as.svrepdesign(disenos$estrat_conglom))

  expect_error(
    svy_tabla_vars_segmentos(rep_svy, p_num, deff = TRUE),
    "survey.design2",
    fixed = TRUE
  )

  tab <- svy_tabla_vars_segmentos(rep_svy, p_num)
  ref <- survey::svymean(~p_num, rep_svy, na.rm = TRUE)
  expect_equal(tab$mean, as.vector(coef(ref)))
  expect_equal(tab$mean_se, as.vector(survey::SE(ref)))
})

# svy_tabla_var_segmentos (obsoleta) --------------------------------------

test_that("svy_tabla_var_segmentos avisa y entrega la tabla actual", {
  d <- disenos$estrat_conglom
  esperado <- svy_tabla_vars_segmentos(d, p_num, c(sexo, zona), level = 0.9)

  expect_warning(
    out <- svy_tabla_var_segmentos(
      d,
      p_num,
      .segmentos = dplyr::vars(sexo, zona),
      level = 0.9
    ),
    class = "deprecatedWarning"
  )
  expect_identical(out, esperado)
})

test_that("svy_tabla_var_segmentos acepta variables inyectadas con !!", {
  d <- disenos$estrat_conglom
  simbolo <- rlang::sym("p_num")
  campo <- "sexo"

  out <- suppressWarnings(
    d |>
      svy_tabla_var_segmentos(
        !!simbolo,
        .segmentos = dplyr::vars(!!rlang::sym(campo)),
        level = 0.95
      ),
    classes = "deprecatedWarning"
  )

  expect_true(all(
    c("segmento_cat", "mean", "mean_low", "mean_upp") %in% names(out)
  ))
  expect_identical(out, svy_tabla_vars_segmentos(d, p_num, sexo))
})
