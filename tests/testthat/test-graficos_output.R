test_that("gg_bar_3_niveles_stack", {
  df_chart <- data.frame(
    pregunta_lab = c(rep("a", 4), rep("b", 4)),
    x_other = c(rep("x", 4), rep("y", 4)),
    prop = c(-0.1, 0.3, 0.4, 0.1, -0.3, 0.1, 0.4, 0.05),
    pregunta_cat = factor(
      rep(c("bajo", "medio", "alto", "ns"), 2),
      levels = c("bajo", "medio", "alto", "ns")
    )
  )

  gg_bar_3_niveles_stack(df_chart, missing = "ns", title = "Gráfico de prueba")

  expect_s3_class(gg_bar_3_niveles_stack(df_chart, missing = "ns"), "ggplot")
})

test_that("la etiqueta del dato missing es el porcentaje redondeado", {
  df_chart <- data.frame(
    pregunta_lab = c(rep("a", 4), rep("b", 4)),
    x_other = c(rep("x", 4), rep("y", 4)),
    prop = c(-0.1, 0.3, 0.4, 0.1, -0.3, 0.1, 0.4, 0.05),
    pregunta_cat = factor(
      rep(c("bajo", "medio", "alto", "ns"), 2),
      levels = c("bajo", "medio", "alto", "ns")
    )
  )

  gg <- gg_bar_3_niveles_stack(df_chart, missing = "ns")

  etiquetas <- lapply(
    seq_along(gg$layers),
    function(i) ggplot2::layer_data(gg, i)$label
  )
  ns <- df_chart$prop[df_chart$pregunta_cat == "ns"]
  expect_true(any(vapply(
    etiquetas,
    function(x) setequal(suppressWarnings(as.numeric(x)), round(ns * 100)),
    logical(1)
  )))
})
