# Sin red: la estructura imita la respuesta de la API v5 de Alchemer.

pregunta <- function(id, question, ...) {
  list(id = id, type = "x", question = question, ...)
}

encuestas <- list(
  data = list(
    list(
      id = "1",
      status = "Complete",
      survey_data = list(
        "2" = pregunta(2, "<b>Sexo</b>", answer = "Mujer"),
        "3" = pregunta(
          3,
          "Medios",
          options = list(
            "10" = list(id = 10, option = "Radio", answer = "Radio"),
            "11" = list(id = 11, option = "TV", answer = "TV")
          )
        ),
        "4" = pregunta(
          4,
          "Conf&amp;ianza",
          subquestions = list(
            "5" = pregunta(5, "Iglesia", answer = "Mucha"),
            "6" = pregunta(6, "Prensa", answer = NULL)
          )
        ),
        "7" = pregunta(
          7,
          "Grilla",
          subquestions = list(
            "8" = list(
              "20" = list(id = 20, option = "A", answer = "A"),
              "21" = list(id = 21, option = "B", answer = "B")
            )
          )
        )
      )
    ),
    list(
      id = "2",
      status = "Partial",
      survey_data = list(
        "2" = pregunta(2, "<b>Sexo</b>"),
        "4" = pregunta(
          4,
          "Conf&amp;ianza",
          subquestions = list("6" = pregunta(6, "Prensa", answer = 3L))
        ),
        "9" = pregunta(9, "Lista", answer = list("x", "y"))
      )
    )
  )
)

test_that("expandir = TRUE crea una columna por subpregunta y une las múltiples", {
  out <- alch_create_df(encuestas, expandir = TRUE)

  expect_s3_class(out, "tbl_df")
  expect_named(
    out,
    c("name", "id", "status", paste0("var", c("2", "3", "4_5", "4_6", "7_8", "9")))
  )
  expect_identical(as.vector(out$var2), c("Mujer", NA))
  expect_identical(as.vector(out$var3), c("Radio | TV", NA))
  expect_identical(as.vector(out$var4_5), c("Mucha", NA))
  expect_identical(as.vector(out$var4_6), c(NA, "3"))
  expect_identical(as.vector(out$var7_8), c("A | B", NA))
  expect_identical(as.vector(out$var9), c(NA, "x | y"))
})

test_that("expandir = TRUE etiqueta con la pregunta y la subpregunta, sin HTML", {
  out <- alch_create_df(encuestas, expandir = TRUE)

  expect_identical(attr(out$var2, "label"), "Sexo")
  expect_identical(attr(out$var4_5, "label"), "Conf&ianza - Iglesia")
  # La subpregunta de una grilla de casillas no trae texto propio.
  expect_identical(attr(out$var7_8, "label"), "Grilla")
})

test_that("expandir = TRUE usa `sep` y une las preguntas repetidas", {
  repetida <- list(
    data = list(list(
      id = "1",
      survey_data = list(
        "2-1" = pregunta(2, "Hijo", answer = "Ana"),
        "2-2" = pregunta(2, "Hijo", answer = "Luis")
      )
    ))
  )

  out <- alch_create_df(repetida, expandir = TRUE, sep = "; ")

  expect_identical(as.vector(out$var2), "Ana; Luis")
})

test_that("por defecto no se incluyen subpreguntas ni opciones", {
  sola <- list(data = encuestas$data[1])

  out <- alch_create_df(sola)

  expect_named(out, c("name", "id", "status", paste0("var", c(2, 3, 4, 7))))
  expect_identical(as.vector(out$var2), "Mujer")
  expect_identical(as.vector(out$var3), NA_character_)
  expect_identical(as.vector(out$var4), NA_character_)
})

test_that("defecto conocido: por defecto falla si `answer` es texto en una encuesta y lista en otra", {
  expect_error(alch_create_df(encuestas), "Can't combine", fixed = TRUE)
})

test_that("alch_limpiar_html quita etiquetas y mantiene los NA", {
  expect_identical(
    alch_limpiar_html(c("<p>a&nbsp; b</p> ", NA, "1 &lt; 2")),
    c("a b", NA, "1 < 2")
  )
})

test_that("alch_valor_texto acepta valores sueltos y omite los NA", {
  expect_identical(alch_valor_texto("a", " | "), "a")
  expect_identical(alch_valor_texto(list("a", NA, 2), " | "), "a | 2")
  expect_identical(alch_valor_texto(NULL, " | "), NA_character_)
})
