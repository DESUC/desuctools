# Tests de caracterización: salida y gráficos (R/output_print.R,
# R/graficos_output.R, R/include_graphics2.R). Fijan el comportamiento ACTUAL.
# Sin red: las descargas se simulan con local_mocked_bindings().

# frq_trunc ---------------------------------------------------------------

test_that("RULE-055: frq_trunc cuenta valores y etiquetas, con NA al final y etiquetas truncadas", {
  x <- haven::labelled(
    c(1, 1, 2, NA),
    c(
      "Una etiqueta muy larga que supera el ancho permitido de cincuenta" = 1,
      Dos = 2,
      Tres = 3
    )
  )

  out <- frq_trunc(x)

  expect_identical(
    out,
    data.frame(
      val = c(1, 2, 3, NA),
      label = c(
        "Una etiqueta muy larga que supera el ancho perm...",
        "Dos",
        "Tres",
        NA
      ),
      frq = c(2L, 1L, 0L, 1L),
      raw.prc = c(50, 25, 0, 25),
      cum.prc = c(50, 75, 75, NA)
    )
  )
})

test_that("RULE-055: frq_trunc sin etiquetas y con width propio", {
  out <- frq_trunc(c(3, 1, 3))
  expect_identical(out$val, c(1, 3, NA))
  expect_identical(out$label, rep(NA_character_, 3))
  expect_identical(out$frq, c(1L, 2L, 0L))
  expect_equal(out$raw.prc, c(33.33, 66.67, 0))
  expect_equal(out$cum.prc, c(33.33, 100, NA))

  out_w <- frq_trunc(
    haven::labelled(1, c(Abcdefghij = 1)),
    width = 6,
    ellipsis = "~"
  )
  expect_identical(out_w$label, c("Abcde~", NA))
})

# kable_desuc -------------------------------------------------------------

df_kable <- data.frame(a = c(1234.56, 2), b = c("x", "y"))

test_that("RULE-057: kable_desuc HTML usa 1 decimal, ',' decimal, '.' de miles y letra 8", {
  withr::local_options(knitr.table.format = "html")

  out <- kable_desuc(df_kable)

  expect_identical(class(out), c("kableExtra", "knitr_kable"))
  expect_match(out, "1.234,6", fixed = TRUE)
  expect_match(out, "2,0", fixed = TRUE)
  expect_match(out, "font-size: 8px", fixed = TRUE)
  # Las versiones nuevas de knitr agregan scope="col" a <th>.
  expect_snapshot(
    cat(out),
    transform = \(x) gsub(' scope="col"', "", x, fixed = TRUE)
  )
})

test_that("RULE-057: kable_desuc LaTeX con booktabs, caption y hold_position", {
  withr::local_options(knitr.table.format = "latex")

  out <- kable_desuc(
    df_kable,
    caption = "Tabla de prueba",
    digits = 2,
    font_size = 10
  )

  expect_match(out, "\\begin{table}[!h]", fixed = TRUE)
  expect_match(out, "\\toprule", fixed = TRUE)
  expect_match(out, "1.234,56", fixed = TRUE)
  expect_match(out, "\\fontsize{10}{12}", fixed = TRUE)
  expect_snapshot(cat(out))
})

# tabla_columnas ----------------------------------------------------------

test_that("RULE-056: tabla_columnas reparte filas + total en 2 columnas cuando calza", {
  df <- data.frame(a = letters[1:9], n = 1:9)

  out <- suppressMessages(tabla_columnas(df, ncols = 2))

  expect_s3_class(out, "tbl_df")
  expect_identical(names(out), c("a", "n", "a", "n"))
  expect_identical(nrow(out), 5L)
  expect_identical(out[[1]], c("a", "b", "c", "d", "e"))
  expect_identical(out[[2]], 1:5)
  expect_identical(out[[3]], c("f", "g", "h", "i", "Total"))
  expect_identical(out[[4]], c(6:9, 45L))
})

test_that("RULE-056: tabla_columnas falla si nrow + 1 no es divisible por ncols", {
  # defecto conocido: RULE-056 tabla_columnas crash (cambia en Fase 4)
  expect_error(
    suppressMessages(tabla_columnas(
      data.frame(a = letters[1:10], n = 1:10),
      ncols = 2
    )),
    "Can't recycle"
  )
})

# chunk_size --------------------------------------------------------------

test_that("chunk_size devuelve pdf_document con hook 'size'", {
  fmt <- chunk_size()

  expect_s3_class(fmt, "rmarkdown_output_format")
  expect_type(fmt$knitr$knit_hooks$size, "closure")
  expect_identical(
    fmt$knitr$knit_hooks$size(TRUE, list(size = "small"), NULL),
    "\n \\small\n\n"
  )
  expect_identical(
    fmt$knitr$knit_hooks$size(FALSE, list(size = "small"), NULL),
    "\n\n \\normalsize \n"
  )
})

test_that("chunk_size pasa argumentos a rmarkdown::pdf_document", {
  fmt <- chunk_size(latex_engine = "xelatex")

  expect_identical(fmt$pandoc$latex_engine, "xelatex")
})

# include_graphics2 -------------------------------------------------------

local_latex_output <- function(label = "fig1", env = parent.frame()) {
  old_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  old_label <- knitr::opts_current$get("label")
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  knitr::opts_current$set(label = label)
  withr::defer(
    {
      knitr::opts_knit$set(rmarkdown.pandoc.to = old_to)
      knitr::opts_current$set(label = old_label)
    },
    envir = env
  )
}

test_that("RULE-060: include_graphics2 fuera de LaTeX inserta la figura tal cual", {
  withr::local_dir(withr::local_tempdir())
  file.create("x.gif")

  out <- include_graphics2("x.gif")

  expect_identical(
    out,
    structure("x.gif", class = c("knit_image_paths", "knit_asis"))
  )
  expect_error(
    include_graphics2("no-existe.gif"),
    "Cannot find the file",
    fixed = TRUE
  )
})

test_that("RULE-060: include_graphics2 en LaTeX usa handler sin alt_path", {
  local_latex_output()
  expect_true(knitr::is_latex_output())

  out <- include_graphics2("x.gif")

  expect_identical(
    out,
    structure("View gif at x.gif", class = "knit_asis", knit_cacheable = NA)
  )
  expect_identical(
    include_graphics2("x.svg", handler = function(path) paste("sin", path)),
    "sin x.svg"
  )
})

test_that("RULE-060: include_graphics2 en LaTeX usa alt_path y rechaza alternativas inválidas", {
  withr::local_dir(withr::local_tempdir())
  local_latex_output()
  file.create("x.png")

  expect_identical(
    include_graphics2("x.gif", alt_path = "x.png"),
    structure("x.png", class = c("knit_image_paths", "knit_asis"))
  )
  expect_error(
    include_graphics2("x.gif", alt_path = "y.svg"),
    "is not TRUE",
    fixed = TRUE
  )
})

test_that("RULE-060: include_graphics2 en LaTeX acepta 'Svg' (mayúscula mixta) como válida", {
  withr::local_dir(withr::local_tempdir())
  local_latex_output()
  file.create("x.Svg")

  expect_identical(
    include_graphics2("x.Svg"),
    structure("x.Svg", class = c("knit_image_paths", "knit_asis"))
  )
})

test_that("RULE-061: include_graphics2 en LaTeX descarga alt_path remoto a downloadFigs4latex_<doc>/<chunk>", {
  withr::local_dir(withr::local_tempdir())
  local_latex_output(label = "fig1")

  llamadas <- list()
  local_mocked_bindings(
    current_input = function(...) "informe.Rmd",
    download.file = function(url, destfile, ...) {
      llamadas[[length(llamadas) + 1]] <<- list(
        url = url,
        destfile = destfile,
        args = list(...)
      )
      file.create(destfile)
      0L
    }
  )

  out <- include_graphics2("x.gif", alt_path = "https://example.invalid/a.png")

  expect_identical(
    out,
    structure(
      "downloadFigs4latex_informe/fig1.png",
      class = c("knit_image_paths", "knit_asis")
    )
  )
  expect_true(dir.exists("downloadFigs4latex_informe"))
  expect_length(llamadas, 1)
  expect_identical(llamadas[[1]]$url, "https://example.invalid/a.png")
  expect_identical(
    llamadas[[1]]$destfile,
    "downloadFigs4latex_informe/fig1.png"
  )
  # Con mode = "wb": sin él, Windows corrompe las imágenes (RULE-061).
  expect_identical(llamadas[[1]]$args, list(mode = "wb"))
})

# gg_bar_3_niveles_stack --------------------------------------------------

df_chart <- data.frame(
  pregunta_lab = c(rep("a", 4), rep("b", 4)),
  prop = c(-0.1, 0.3, 0.4, 0.1, -0.3, 0.1, 0.4, 0.05),
  pregunta_cat = factor(
    rep(c("bajo", "medio", "alto", "ns"), 2),
    levels = c("bajo", "medio", "alto", "ns")
  )
)

test_that("RULE-058: gg_bar_3_niveles_stack valida columnas y niveles", {
  # El mensaje tiene tildes: se compara solo la parte ASCII (D15).
  expect_error(
    gg_bar_3_niveles_stack(df_chart[, -2]),
    "alguna de las variables 'pregunta_lab', 'prop', 'pregunta_cat'",
    fixed = TRUE
  )
  expect_error(gg_bar_3_niveles_stack(df_chart), "4 niveles o m", fixed = TRUE)
})

test_that("RULE-058: gg_bar_3_niveles_stack arma barras, etiquetas abs(round(prop*100)) y missing aparte", {
  g <- gg_bar_3_niveles_stack(
    df_chart,
    missing = "ns",
    title = "T",
    font_family = NULL
  )
  expect_s3_class(g, "ggplot")

  b <- ggplot2::ggplot_build(g)

  barras <- b$data[[1]]
  expect_identical(nrow(barras), 6L)
  expect_equal(barras$ymin, c(-0.1, 0, 0.3, -0.3, 0, 0.1))
  expect_equal(barras$ymax, c(0, 0.3, 0.7, 0, 0.1, 0.5))
  expect_identical(barras$fill, rep(c("#ec363e", "#dba008", "#0b5ed6"), 2))

  etiquetas <- b$data[[3]]
  expect_identical(
    as.character(etiquetas$label),
    c("10", "30", "40", "30", "10", "40")
  )

  ns <- b$data[[4]]
  expect_identical(as.character(ns$label), c("10", "5"))
  expect_equal(ns$y, c(1.1, 1.1))

  anotacion <- b$data[[5]]
  expect_identical(anotacion$label, "ns")
  expect_equal(anotacion$x, 2.6)
  expect_equal(anotacion$y, 1.1)

  expect_identical(g$labels$title, "T")
  expect_s3_class(g$coordinates, "CoordFlip")
})

test_that("RULE-058: gg_bar_3_niveles_stack con flip = FALSE y 3 niveles sin missing", {
  df3 <- droplevels(df_chart[df_chart$pregunta_cat != "ns", ])

  g <- gg_bar_3_niveles_stack(df3, flip = FALSE, font_family = NULL)

  expect_s3_class(g$coordinates, "CoordCartesian")
  expect_false(inherits(g$coordinates, "CoordFlip"))
  expect_length(g$layers, 3)
})
