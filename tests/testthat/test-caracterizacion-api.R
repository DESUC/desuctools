# Tests de caracterización: clientes API (R/alchemer_functions.R,
# R/sg_get.R, R/sg_get_data.R, R/sg_date.R). Fijan el comportamiento ACTUAL.
#
# Sin red: toda solicitud HTTP se simula con httr2::local_mocked_responses()
# o testthat::local_mocked_bindings(). Credenciales: valores falsos
# ("test-token", "test-secret", "test-key", "test-user", "test-pass").

# Alchemer: validación previa (sin red) -----------------------------------

test_that("RULE-040: alch_get_survey_responses exige credenciales no vacías", {
  withr::local_envvar(ALCHEMER_API_KEY = "", ALCHEMER_API_SECRET = "")
  httr2::local_mocked_responses(function(req) stop("no debe llamar a la red"))

  # El mensaje tiene tilde ("vacías"): se compara solo la parte ASCII (D15).
  expect_error(
    alch_get_survey_responses(survey_id = 1),
    "Revisa tus variables de entorno.",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_contacts(
      api_token = "test-token",
      api_token_secret = "",
      survey_id = 1,
      campaign_id = 2
    ),
    "'api_token' y 'api_token_secret' no pueden estar vac",
    fixed = TRUE
  )
})

test_that("RULE-040: alch_* validan IDs numéricos de largo 1", {
  withr::local_envvar(
    ALCHEMER_API_KEY = "test-token",
    ALCHEMER_API_SECRET = "test-secret"
  )
  httr2::local_mocked_responses(function(req) stop("no debe llamar a la red"))

  expect_error(
    alch_get_survey_responses(survey_id = "123"),
    "'survey_id' debe ser un",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_responses(survey_id = c(1, 2)),
    "'survey_id' debe ser un",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_contacts(survey_id = 1, campaign_id = "2"),
    "'campaign_id' debe ser un",
    fixed = TRUE
  )
})

test_that("RULE-040: alch_* validan results_per_page y page", {
  withr::local_envvar(
    ALCHEMER_API_KEY = "test-token",
    ALCHEMER_API_SECRET = "test-secret"
  )
  httr2::local_mocked_responses(function(req) stop("no debe llamar a la red"))

  expect_error(
    alch_get_survey_responses(survey_id = 1, results_per_page = 600),
    "entre 1 y 500.",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_responses(survey_id = 1, results_per_page = 0),
    "entre 1 y 500.",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_responses(survey_id = 1, page = 0),
    "'page' debe ser la cadena \"all\"",
    fixed = TRUE
  )
  expect_error(
    alch_get_survey_responses(survey_id = 1, page = "todas"),
    "'page' debe ser la cadena \"all\"",
    fixed = TRUE
  )
})

# Alchemer: respuestas simuladas ------------------------------------------

alch_respuesta <- function(total_count, total_pages, por_pagina = 2) {
  urls <- character()
  mock <- function(req) {
    urls <<- c(urls, req$url)
    page <- as.integer(httr2::url_parse(req$url)$query$page)
    n <- if (total_count == 0) {
      0
    } else {
      min(por_pagina, total_count - (page - 1) * por_pagina)
    }
    httr2::response_json(
      body = list(
        result_ok = TRUE,
        total_count = total_count,
        page = page,
        total_pages = total_pages,
        results_per_page = por_pagina,
        data = lapply(seq_len(n), function(i) {
          list(id = (page - 1) * por_pagina + i)
        })
      )
    )
  }
  list(mock = mock, urls = function() urls)
}

test_that("RULE-041: alch_get_survey_responses con page = 'all' concatena páginas y ajusta metadatos", {
  withr::local_envvar(
    ALCHEMER_API_KEY = "test-token",
    ALCHEMER_API_SECRET = "test-secret"
  )
  m <- alch_respuesta(total_count = 5, total_pages = 3)
  httr2::local_mocked_responses(m$mock)

  out <- alch_get_survey_responses(survey_id = 10, results_per_page = 2)

  expect_identical(out$page, "all")
  expect_identical(out$results_per_page, 5L)
  expect_identical(vapply(out$data, \(x) x$id, integer(1)), 1:5)
  expect_identical(
    m$urls(),
    paste0(
      "https://api.alchemer.com/v5/survey/10/surveyresponse?resultsperpage=2&page=",
      1:3,
      "&api_token=test-token&api_token_secret=test-secret"
    )
  )
})

test_that("RULE-041: alch_get_survey_contacts con página numérica pide solo esa página", {
  m <- alch_respuesta(total_count = 5, total_pages = 3)
  httr2::local_mocked_responses(m$mock)

  out <- alch_get_survey_contacts(
    api_token = "test-token",
    api_token_secret = "test-secret",
    survey_id = 10,
    campaign_id = 20,
    results_per_page = 2,
    page = 3
  )

  expect_identical(out$page, 3L)
  expect_identical(vapply(out$data, \(x) x$id, integer(1)), 5L)
  expect_identical(
    m$urls(),
    "https://api.alchemer.com/v5/survey/10/surveycampaign/20/surveycontact?resultsperpage=2&page=3&api_token=test-token&api_token_secret=test-secret"
  )
})

test_that("RULE-041: total_count = 0 devuelve la primera página tal cual", {
  m <- alch_respuesta(total_count = 0, total_pages = 0)
  httr2::local_mocked_responses(m$mock)

  out <- alch_get_survey_responses("test-token", "test-secret", survey_id = 10)

  expect_identical(out$page, 1L)
  expect_length(out$data, 0)
  expect_length(m$urls(), 1)
})

test_that("RULE-042: result_ok = FALSE solo se detecta con page = 'all'", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(
      body = list(result_ok = FALSE, message = "Invalid survey")
    )
  })

  expect_error(
    alch_get_survey_responses("test-token", "test-secret", survey_id = 123),
    "(survey/123/surveyresponse): Invalid survey",
    fixed = TRUE
  )
  expect_identical(
    alch_get_survey_responses(
      "test-token",
      "test-secret",
      survey_id = 123,
      page = 1
    ),
    list(result_ok = FALSE, message = "Invalid survey")
  )

  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(result_ok = FALSE))
  })
  expect_error(
    alch_get_survey_responses("test-token", "test-secret", survey_id = 123),
    "sin mensaje.",
    fixed = TRUE
  )
})

# alch_create_df ----------------------------------------------------------

test_that("alch_create_df arma tibble ancho con var<id>, metadatos y etiquetas sin HTML", {
  ls_alchemer <- list(
    data = list(
      list(
        id = "1",
        status = "Complete",
        survey_data = list(
          "2" = list(
            id = 2,
            type = "RADIO",
            question = "<b>Sexo</b>&nbsp;del  entrevistado",
            answer = "Mujer"
          ),
          "3" = list(
            id = 3,
            type = "TEXTBOX",
            question = "Edad &amp; a&lt;b&gt;",
            answer = "34"
          )
        )
      ),
      list(
        id = "2",
        status = "Partial",
        survey_data = list(
          "2" = list(
            id = 2,
            type = "RADIO",
            question = "<b>Sexo</b>&nbsp;del  entrevistado",
            answer = "Hombre"
          ),
          "3" = list(
            id = 3,
            type = "TEXTBOX",
            question = "Edad &amp; a&lt;b&gt;"
          )
        )
      )
    )
  )

  out <- alch_create_df(ls_alchemer)

  expect_s3_class(out, "tbl_df")
  expect_identical(names(out), c("name", "id", "status", "var2", "var3"))
  expect_identical(out$name, 1:2)
  expect_identical(out$id, c("1", "2"))
  expect_identical(out$status, c("Complete", "Partial"))
  expect_identical(as.vector(out$var2), c("Mujer", "Hombre"))
  expect_identical(as.vector(out$var3), c("34", NA))
  expect_identical(attr(out$var2, "label"), "Sexo del entrevistado")
  expect_identical(attr(out$var3, "label"), "Edad & a<b>")
})

# alch_read_spss ----------------------------------------------------------

test_that("alch_read_spss descarga el zip (mode = 'wb'), lo descomprime y lee spss.sav", {
  skip_if(
    Sys.which("zip") == "",
    "se necesita el binario 'zip' para armar el fixture"
  )

  dir_fixture <- withr::local_tempdir()
  zip_fixture <- file.path(dir_fixture, "export.zip")
  haven::write_sav(
    data.frame(x = haven::labelled(c(1, 2), c(Si = 1, No = 2))),
    file.path(dir_fixture, "spss.sav")
  )
  withr::with_dir(
    dir_fixture,
    utils::zip(zip_fixture, "spss.sav", flags = "-q")
  )

  # alch_read_spss() descomprime en tempdir(); se limpia al terminar.
  withr::defer(unlink(file.path(tempdir(), "spss.sav")))

  llamadas <- list()
  local_mocked_bindings(
    download.file = function(url, destfile, mode, ...) {
      llamadas[[length(llamadas) + 1]] <<- list(url = url, mode = mode)
      file.copy(zip_fixture, destfile, overwrite = TRUE)
      0L
    }
  )

  out <- alch_read_spss("https://example.invalid/export.zip")

  expect_s3_class(out, "tbl_df")
  expect_identical(names(out), "x")
  expect_identical(as.numeric(unclass(out$x)), c(1, 2))
  expect_identical(attr(out$x, "labels"), c(Si = 1, No = 2))
  expect_identical(
    llamadas,
    list(list(url = "https://example.invalid/export.zip", mode = "wb"))
  )
})

# sg_date -----------------------------------------------------------------

test_that("RULE-035: sg_date con POSIXct en America/Santiago usa el offset de la fecha (invierno -04, verano -03)", {
  withr::local_timezone("America/Santiago")

  expect_identical(
    sg_date(as.POSIXct("2024-07-15 10:30:00", tz = "America/Santiago")),
    "2024-07-15T10:30:00.0000000-04:00"
  )
  expect_identical(
    sg_date(as.POSIXct("2024-01-15 10:30:00", tz = "America/Santiago")),
    "2024-01-15T10:30:00.0000000-03:00"
  )
  # Con POSIXct se ignora `hora`.
  expect_identical(
    sg_date(
      as.POSIXct("2024-01-15 10:30:00", tz = "America/Santiago"),
      hora = "tarde"
    ),
    "2024-01-15T10:30:00.0000000-03:00"
  )
})

test_that("RULE-035: sg_date trunca fracciones de segundo con %OS7", {
  withr::local_timezone("America/Santiago")

  expect_identical(
    sg_date(as.POSIXct("2024-01-15 10:30:00.123", tz = "America/Santiago")),
    "2024-01-15T10:30:00.1229990-03:00"
  )
})

test_that("RULE-035: sg_date con Date usa el offset de hoy (Sys.time), no el de la fecha", {
  # defecto conocido: RULE-035 (cambia en Fase 5)
  withr::local_timezone("America/Santiago")

  tz_hoy <- format(Sys.time(), "%z")
  offset_hoy <- paste0(substr(tz_hoy, 1, 3), ":", substr(tz_hoy, 4, 5))

  # Invierno y verano reciben el mismo offset: el de la fecha de ejecución.
  expect_identical(
    sg_date(as.Date("2024-07-15")),
    paste0("2024-07-15T00:00:00.0000000", offset_hoy)
  )
  expect_identical(
    sg_date(as.Date("2024-01-15"), hora = "tarde"),
    paste0("2024-01-15T23:59:59.9990000", offset_hoy)
  )
  expect_identical(
    sg_date(as.Date("2024-07-15"), hora = "mañana"),
    paste0("2024-07-15T00:00:00.0000000", offset_hoy)
  )
})

test_that("RULE-035: sg_date valida date y hora", {
  # Mensajes con tilde: se compara solo la parte ASCII (D15).
  expect_error(
    sg_date("2024-08-26"),
    "'date' debe ser un objeto de tipo Date o POSIXct.",
    fixed = TRUE
  )
  expect_error(
    sg_date(as.Date("2024-08-26"), hora = "noche"),
    "'hora' debe ser 'ma",
    fixed = TRUE
  )
  expect_error(
    sg_date(as.Date("2024-08-26"), hora = c("tarde", "tarde")),
    "'hora' debe ser 'ma",
    fixed = TRUE
  )
})

# sg_get ------------------------------------------------------------------

sg_get_fake <- function(...) {
  sg_get(
    api_operation = "SimpleExport",
    query = list(surveyID = "abc"),
    api_key = "test-key",
    user = "test-user",
    pass = "test-pass",
    ...
  )
}

test_that("RULE-036 RULE-037: sg_get arma URL, Accept y auth básica 'key/user:pass'", {
  pedidos <- list()
  httr2::local_mocked_responses(function(req) {
    pedidos[[length(pedidos) + 1]] <<- req
    httr2::response_json(body = list(ok = TRUE))
  })

  expect_identical(sg_get_fake(), list(ok = TRUE))
  expect_length(pedidos, 1)
  req <- pedidos[[1]]
  expect_identical(
    req$url,
    "https://api.dooblo.net/newapi/SimpleExport?surveyID=abc"
  )
  expect_identical(req$headers$Accept, "application/json")
  expect_identical(req$headers$`Accept-Charset`, "utf-8")
  # Base64 de "test-key/test-user:test-pass" (credenciales falsas).
  expect_identical(
    httr2::req_get_headers(req, redacted = "reveal")$Authorization,
    "Basic dGVzdC1rZXkvdGVzdC11c2VyOnRlc3QtcGFzcw=="
  )
})

test_that("RULE-036: sg_get valida type y acepta varios tipos válidos", {
  expect_error(
    sg_get_fake(type = "text/html"),
    "\"type\" must be one of",
    fixed = TRUE
  )

  httr2::local_mocked_responses(function(req) {
    httr2::response(
      headers = list(`Content-Type` = "text/csv"),
      body = charToRaw("a,b\n1,x\n")
    )
  })
  expect_identical(sg_get_fake(type = "text/csv"), data.frame(a = 1L, b = "x"))
})

test_that("RULE-037: sg_get informa la operación ante HTTP 401", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 401)
  })

  expect_error(
    sg_get_fake(),
    "SurveyToGo 'SimpleExport': HTTP 401",
    fixed = TRUE
  )
})

test_that("RULE-037: sg_get con octet-stream parsea JSON y con text/html avisa y devuelve NULL", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      headers = list(`Content-Type` = "application/octet-stream"),
      body = charToRaw('{"a":[1,2]}')
    )
  })
  expect_identical(sg_get_fake(), list(a = list(1L, 2L)))

  httr2::local_mocked_responses(function(req) {
    httr2::response(
      headers = list(`Content-Type` = "text/html"),
      body = charToRaw("<p>x</p>")
    )
  })
  expect_warning(
    out <- sg_get_fake(),
    "('text/html'); se devuelve NULL.",
    fixed = TRUE
  )
  expect_null(out)
})

# sg_get_data -------------------------------------------------------------

test_that("RULE-039: sg_get_data divide 250 IDs en lotes 99/99/52 y aplana Subjects", {
  ids_pedidos <- character()
  httr2::local_mocked_responses(function(req) {
    ids <- httr2::url_parse(req$url)$query$subjectIDs
    ids_pedidos <<- c(ids_pedidos, ids)
    primero <- strsplit(ids, ",", fixed = TRUE)[[1]][1]
    httr2::response_json(
      body = list(
        Subjects = list(list(SubjectID = primero), list(SubjectID = "x"))
      )
    )
  })

  out <- sg_get_data(
    interview_ids = 1:250,
    api_key = "test-key",
    user = "test-user",
    pass = "test-pass"
  )

  lotes <- strsplit(ids_pedidos, ",", fixed = TRUE)
  expect_identical(lengths(lotes), c(99L, 99L, 52L))
  expect_identical(lotes[[3]][1], "199")
  expect_identical(lotes[[3]][52], "250")
  expect_length(out, 6)
  expect_identical(
    vapply(out, \(x) x$SubjectID, character(1)),
    c("1", "x", "100", "x", "199", "x")
  )
})

test_that("RULE-039: sg_get_data con OperationData devuelve las respuestas sin combinar", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(Subjects = list(list(SubjectID = "1"))))
  })

  out <- sg_get_data(
    api_operation = "OperationData",
    interview_ids = 1:100,
    extra = "y",
    api_key = "test-key",
    user = "test-user",
    pass = "test-pass"
  )

  expect_length(out, 2)
  expect_identical(out[[1]], list(Subjects = list(list(SubjectID = "1"))))
})

test_that("RULE-039: sg_get_data pasa argumentos extra al query", {
  urls <- character()
  httr2::local_mocked_responses(function(req) {
    urls <<- c(urls, req$url)
    httr2::response_json(body = list(Subjects = list()))
  })

  sg_get_data(
    interview_ids = c(5, 6),
    surveyID = "abc",
    api_key = "test-key",
    user = "test-user",
    pass = "test-pass"
  )

  expect_identical(
    urls,
    "https://api.dooblo.net/newapi/SimpleExport?subjectIDs=5%2C6&surveyID=abc"
  )
})

test_that("RULE-039: sg_get_data rechaza operaciones no soportadas y falla con dos operaciones", {
  expect_error(
    sg_get_data(
      api_operation = "Surveys",
      interview_ids = 1,
      api_key = "k",
      user = "u",
      pass = "p"
    ),
    "\"api_operation\" must be one of",
    fixed = TRUE
  )

  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(Subjects = list()))
  })
  expect_error(
    sg_get_data(
      api_operation = c("SimpleExport", "OperationData"),
      interview_ids = 1,
      api_key = "test-key",
      user = "test-user",
      pass = "test-pass"
    )
  )
})
