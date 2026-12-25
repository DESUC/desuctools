#' Funciones para el trabajo con Alchemer
#' Servicio de encuestas web
#' <https://app.alchemer.com/>

#' @title read Alchemer SPSS export
#'
#' @description
#' Lee el archivo .sav a partir del _distribution link_ de un reporte de
#' exportación de una encuesta programada en Alchemer.
#' <https://help.alchemer.com/help/spss>
#'
#' Compatibility
#' - Comments are not available in SPSS exports.
#' - The Conjoint question is not available in SPSS exports.
#' - "Other, Write-In" rows in grid questions as not available in SPSS exports.
#' - The Time Started field is not includes as part of the SPSS export.
#'
#'
#' @param url `chr` Distribution link del reporte de base de datos en SPSS.
#'
#' @return tibble
#'
#' @importFrom haven read_sav
#'
#' @export
#'
alch_read_spss <- function(url) {
  temp_zip <- tempfile(fileext = ".zip") # Descargo archivo zip

  download.file(url, destfile = temp_zip, mode = "wb")

  temp_dir <- tempdir() # Descomprimo archivo descargado

  utils::unzip(temp_zip, exdir = temp_dir)

  haven::read_sav(file.path(temp_dir, "spss.sav"))
}


#' @title Obtener respuestas de una encuesta de Alchemer
#' @description
#' Recupera las respuestas de una encuesta en Alchemer. Permite descargar una
#' página concreta de resultados o todas las páginas (combinadas) cuando
#' \code{page = "all"}. La función valida parámetros y devuelve el objeto
#' parseado por la API (lista con metadatos y elemento \code{data} con las
#' respuestas).
#'
#' @param api_token `chr` Clave pública de API de Alchemer. Por defecto toma
#'   \code{Sys.getenv("ALCHEMER_API_KEY")}.
#' @param api_token_secret `chr` Clave secreta de API. Por defecto toma
#'   \code{Sys.getenv("ALCHEMER_API_SECRET")}.
#' @param survey_id `int` ID de la encuesta de la que se desean obtener las respuestas.
#' @param results_per_page `int` Número de respuestas por página (1..500). Valor por
#'   defecto: 500.
#' @param page `int` o \code{"all"}. Número de página a descargar, o
#'   \code{"all"} para recuperar y combinar todas las páginas.
#'
#' @return `list`. Objeto devuelto por la API (parseado a lista). Si
#'   \code{page = "all"} el elemento \code{data} contendrá las respuestas de
#'   todas las páginas combinadas.
#'
#' @details
#' - Valida que las credenciales y parámetros sean correctos antes de llamar a la API.
#' - Cuando \code{page = "all"} hace múltiples llamadas (si procede) y concatena
#'   todos los elementos \code{data} en la respuesta retornada.
#'
#' @examples
#' \dontrun{
#' # definir credenciales (mejor usar variables de entorno en tu sistema)
#' Sys.setenv(ALCHEMER_API_KEY = "tu_api_token")
#' Sys.setenv(ALCHEMER_API_SECRET = "tu_api_secret")
#'
#' # obtener la primera página
#' resp_page1 <- alch_get_survey_responses(survey_id = 123456, page = 1)
#' str(resp_page1)
#'
#' # obtener todas las páginas combinadas
#' resp_all <- alch_get_survey_responses(survey_id = 123456, page = "all")
#' length(resp_all$data)    # número total de respuestas descargadas
#' }
#'
#' @importFrom httr2 request req_url_path_append req_url_query req_perform resp_body_json
#' @importFrom purrr map
#' @export
alch_get_survey_responses <- function(
  api_token = Sys.getenv("ALCHEMER_API_KEY"),
  api_token_secret = Sys.getenv("ALCHEMER_API_SECRET"),
  survey_id,
  results_per_page = 500,
  page = "all"
) {
  alch_validar_credenciales(api_token, api_token_secret)
  alch_validar_id(survey_id, "survey_id")
  alch_validar_paginacion(results_per_page, page)

  alch_get_paginado(
    path = list("survey", survey_id, "surveyresponse"),
    api_token = api_token,
    api_token_secret = api_token_secret,
    results_per_page = results_per_page,
    page = page
  )
}


#' @title Obtener contactos de una campaña de encuesta en Alchemer
#' @description
#' Recupera los contactos asociados a una campaña de encuesta en Alchemer.
#' Permite descargar una página concreta de contactos o todas las páginas
#' (combinadas) cuando \code{page = "all"}. La función valida parámetros y
#' devuelve el objeto parseado por la API (lista con metadatos y elemento
#' \code{data} con los contactos).
#'
#' @param api_token `chr` Clave pública de API de Alchemer. Por defecto toma
#'   \code{Sys.getenv("ALCHEMER_API_KEY")}.
#' @param api_token_secret `chr` Clave secreta de API. Por defecto toma
#'   \code{Sys.getenv("ALCHEMER_API_SECRET")}.
#' @param survey_id `int` ID de la encuesta a la que pertenece la campaña.
#' @param campaign_id `int` ID de la campaña de la que se desean obtener los contactos.
#' @param results_per_page `int` Número de contactos por página (1..500). Valor por
#'   defecto: 500.
#' @param page `int` o \code{"all"}. Número de página a descargar, o
#'   \code{"all"} para recuperar y combinar todas las páginas.
#'
#' @return `list`. Objeto devuelto por la API (parseado a lista). Si
#'   \code{page = "all"} el elemento \code{data} contendrá los contactos de
#'   todas las páginas combinadas.
#'
#' @details
#' - Valida que las credenciales y parámetros sean correctos antes de llamar a la API.
#' - Cuando \code{page = "all"} hace múltiples llamadas (si procede) y concatena
#'   todos los elementos \code{data} en la respuesta retornada.
#' - Los contactos pueden incluir campos como \code{id}, \code{email_address},
#'   \code{first_name}, \code{last_name}, etc., según la configuración de la campaña.
#'
#' @examples
#' \dontrun{
#' # definir credenciales (mejor usar variables de entorno en tu sistema)
#' Sys.setenv(ALCHEMER_API_KEY = "tu_api_token")
#' Sys.setenv(ALCHEMER_API_SECRET = "tu_api_secret")
#'
#' # obtener la primera página de contactos
#' contactos_page1 <- alch_get_survey_contacts(
#'   survey_id = 8529571,
#'   campaign_id = 24631558,
#'   page = 1
#' )
#' str(contactos_page1)
#'
#' # obtener todos los contactos combinados
#' contactos_all <- alch_get_survey_contacts(
#'   survey_id = 8529571,
#'   campaign_id = 24631558,
#'   page = "all"
#' )
#' length(contactos_all$data)    # número total de contactos descargados
#' }
#'
#' @importFrom httr2 request req_url_path_append req_url_query req_perform resp_body_json
#' @importFrom purrr map
#' @export

alch_get_survey_contacts <- function(
  api_token = Sys.getenv("ALCHEMER_API_KEY"),
  api_token_secret = Sys.getenv("ALCHEMER_API_SECRET"),
  survey_id,
  campaign_id,
  results_per_page = 500,
  page = "all"
) {
  alch_validar_credenciales(api_token, api_token_secret)
  alch_validar_id(survey_id, "survey_id")
  alch_validar_id(campaign_id, "campaign_id")
  alch_validar_paginacion(results_per_page, page)

  alch_get_paginado(
    path = list(
      "survey",
      survey_id,
      "surveycampaign",
      campaign_id,
      "surveycontact"
    ),
    api_token = api_token,
    api_token_secret = api_token_secret,
    results_per_page = results_per_page,
    page = page
  )
}


# Paginación de la API de Alchemer ------------------------------------------
#
# Las funciones `alch_get_*()` comparten un mismo flujo de descarga. Los estados
# posibles están explícitos en `alch_get_paginado()`:
#
#   validar -> pagina_unica                      (page numérico)
#   validar -> pagina_1 -> sin_datos             (page = "all", total_count == 0)
#                       -> una_pagina            (page = "all", total_pages <= 1)
#                       -> paginas_restantes     (page = "all", total_pages > 1)
#                       -> error_api             (result_ok == FALSE)
#
# Para agregar un nuevo endpoint paginado basta con validar sus ids y llamar a
# `alch_get_paginado()` con el `path` correspondiente.

alch_validar_credenciales <- function(api_token, api_token_secret) {
  if (api_token == "" || api_token_secret == "") {
    stop(
      "Error: Las credenciales 'api_token' y 'api_token_secret' no pueden estar vac\u00edas. Revisa tus variables de entorno.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

alch_validar_id <- function(x, nombre) {
  if (!is.numeric(x) || length(x) != 1) {
    stop(
      "Error: '",
      nombre,
      "' debe ser un \u00fanico valor num\u00e9rico.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

alch_validar_paginacion <- function(results_per_page, page) {
  if (
    !is.numeric(results_per_page) ||
      results_per_page <= 0 ||
      results_per_page > 500
  ) {
    stop(
      "Error: 'results_per_page' debe ser un n\u00famero entero entre 1 y 500.",
      call. = FALSE
    )
  }

  if (
    !identical(page, "all") &&
      (!is.numeric(page) || length(page) != 1 || page <= 0)
  ) {
    stop(
      "Error: 'page' debe ser la cadena \"all\" o un n\u00famero entero positivo.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Descarga una página o todas las páginas de un endpoint de Alchemer API v5.
# `path` es una lista con los segmentos del endpoint.
alch_get_paginado <- function(
  path,
  api_token,
  api_token_secret,
  results_per_page,
  page
) {
  get_page <- function(page_num) {
    req <- httr2::request("https://api.alchemer.com/v5")
    req <- do.call(httr2::req_url_path_append, c(list(req), path))
    req <- httr2::req_url_query(
      req,
      resultsperpage = results_per_page,
      page = page_num,
      api_token = api_token,
      api_token_secret = api_token_secret
    )

    httr2::resp_body_json(httr2::req_perform(req))
  }

  # Estado: pagina_unica. Se devuelve la respuesta completa tal cual.
  if (is.numeric(page)) {
    return(get_page(page))
  }

  # Desde aquí page == "all" (garantizado por `alch_validar_paginacion()`).
  resp_page1 <- get_page(1)

  # Estado: error_api. La API responde HTTP 200 con `result_ok = FALSE`.
  if (isFALSE(resp_page1[["result_ok"]])) {
    stop(
      "Error: la API de Alchemer rechaz\u00f3 la consulta (",
      paste(path, collapse = "/"),
      "): ",
      resp_page1[["message"]] %||% "sin mensaje.",
      call. = FALSE
    )
  }

  # Estado: sin_datos. Se devuelve la respuesta de la primera página tal cual.
  if (resp_page1[["total_count"]] == 0) {
    return(resp_page1)
  }

  all_data <- resp_page1[["data"]]
  total_pages <- resp_page1[["total_pages"]]

  # Estado: paginas_restantes. Se descargan y concatenan las páginas 2..n.
  if (total_pages > 1) {
    remaining_pages_resp <- purrr::map(2:total_pages, get_page)

    remaining_pages_data <- unlist(
      purrr::map(remaining_pages_resp, "data"),
      recursive = FALSE
    )

    all_data <- c(all_data, remaining_pages_data)
  }

  # Los metadatos reflejan que se combinaron todas las páginas.
  resp_page1[["data"]] <- all_data
  resp_page1[["page"]] <- "all"
  resp_page1[["results_per_page"]] <- resp_page1[["total_count"]]

  resp_page1
}


#' @title Construye tibble de respuestas desde la lista de Alchemer
#'
#' @description
#'
#' Construye una tabla (tibble) a partir de la salida de la API de Alchemer
#' (objeto devuelto por \code{alch_get_survey_responses}). Extrae para cada
#' pregunta los campos \code{id}, \code{question} y \code{answer}, pivotea las
#' respuestas a formato ancho (una fila por respuesta) creando columnas
#' \code{var<id>} y asigna la etiqueta de variable (atributo \code{"label"})
#' con el texto de la pregunta (etiquetas HTML son limpiadas).
#'
#' @param ls_alchemer List. Objeto parseado de la API de Alchemer; debe contener
#'   el elemento \code{data} con las respuestas (lista de respuestas).
#' @param expandir logical. Si es \code{TRUE}, crea una columna de texto por
#'   subpregunta y reúne en un texto las respuestas múltiples. Por defecto
#'   \code{FALSE}.
#' @param sep character. Separador de las respuestas múltiples cuando
#'   \code{expandir = TRUE}.
#'
#' @return Tibble. Una fila por respuesta de encuesta con las columnas de
#'   metadatos originales y columnas de respuesta llamadas \code{var<id>}.
#'   Cada columna de respuesta recibe el atributo \code{"label"} con la
#'   pregunta correspondiente (texto limpio).
#'
#' @details
#' - Si una pregunta no tiene \code{answer}, el valor resultante será \code{NA}.
#' - Con \code{expandir = FALSE}, las subpreguntas y las opciones marcadas que
#'   Alchemer entrega fuera de \code{answer} no se incluyen. Un \code{answer} con
#'   varios valores queda como columna de lista, y la función falla si esa misma
#'   respuesta viene como texto en otra encuesta: usar \code{expandir = TRUE}.
#' - Con \code{expandir = TRUE}, cada subpregunta (matrices y grillas) queda en
#'   una columna \code{var<id>_<id de la subpregunta>}, con la etiqueta
#'   \code{"pregunta - subpregunta"}. Las opciones marcadas de una misma pregunta
#'   se unen con \code{sep}. Todas las columnas \code{var*} son de texto.
#' - La función asume que \code{ls_alchemer[["data"]]} es una lista con la
#'   estructura estándar de la API (cada elemento contiene sub-listas con
#'   elementos \code{id}, \code{question}, \code{answer} entre otros).
#'
#' @examples
#' \dontrun{
#' resp <- alch_get_survey_responses(survey_id = 8487186)
#' df <- alch_create_df(resp)
#' head(df)
#' # una columna por subpregunta y respuestas múltiples en un texto
#' alch_create_df(resp, expandir = TRUE)
#' # ver label de la columna var3
#' attr(df$var3, "label")
#' }
#'
#' @importFrom rlang .data
#' @importFrom purrr map
#' @importFrom tibble enframe
#' @importFrom tidyr unnest_wider pivot_wider
#' @importFrom dplyr bind_rows bind_cols select distinct mutate across starts_with
#' @export
alch_create_df <- function(ls_alchemer, expandir = FALSE, sep = " | ") {
  # Función interna para extraer y construir la base de datos de
  # respuestas de Alchemer
  .procesar_encuestas <- function(lista_encuestas) {
    # Itera sobre cada respuesta de encuesta y combina los resultados en un tibble
    # El argumento .id = "resp_id" crea una columna con el índice de cada respuesta
    ls_resp <- purrr::map(lista_encuestas, function(x) {
      # Convierte la lista de preguntas de una respuesta en un tibble
      tibble::enframe(x, name = "pregunta_original_id", value = "data") |>
        # Modifica la columna de lista para quedarse solo con los elementos deseados
        dplyr::mutate(
          data = map(data, ~ .x[c("id", "question", "answer")])
        ) |>
        # Expande la columna de lista "data" en múltiples columnas
        tidyr::unnest_wider(col = data, names_sep = "_")
    })

    # Creo un diccionario con las preguntas y sus etiquetas limpias
    labels <- dplyr::bind_rows(ls_resp, .id = "resp_id") |>
      dplyr::distinct(.data[["data_id"]], .data[["data_question"]]) |>
      dplyr::mutate(
        data_id = paste0("var", .data[["data_id"]]),
        data_question = alch_limpiar_html(.data[["data_question"]])
      )

    # Creo un vector nombrado para renombrar las columnas
    labels_vec <- stats::setNames(
      as.character(labels[["data_question"]]),
      as.character(labels[["data_id"]])
    )

    rm(labels)

    # Combino todas las respuestas en un solo tibble
    df_wide <- purrr::map(ls_resp, function(x) {
      x |>
        dplyr::select(data_id, data_answer) |>
        tidyr::pivot_wider(
          id_cols = NULL,
          names_from = data_id,
          values_from = data_answer,
          names_prefix = "var"
        )
    }) |>
      dplyr::bind_rows()

    # Agregar etiquetas de variable
    for (nm in names(labels_vec)) {
      attr(df_wide[[nm]], "label") <- labels_vec[[nm]]
    }

    return(df_wide)
  }

  # Convertimos la lista general en un tibble
  df0 <- ls_alchemer[["data"]] |>
    tibble::enframe() |>
    tidyr::unnest_wider(value)

  # Procesamos survey_data ya que ahí están todas las respuestas de
  # las encuestas
  df1 <- if (expandir) {
    alch_expandir_respuestas(df0[["survey_data"]], sep = sep)
  } else {
    .procesar_encuestas(df0[["survey_data"]])
  }

  # Combinamos la info general con las respuestas procesadas
  df_final <- df0 |>
    dplyr::select(!survey_data) |>
    dplyr::bind_cols(df1)

  # Retornamos la base final
  return(df_final)
}

# Elimina etiquetas HTML, traduce entidades comunes y normaliza espacios.
alch_limpiar_html <- function(x) {
  entities <- c(
    "&nbsp;" = " ",
    "&amp;" = "&",
    "&lt;" = "<",
    "&gt;" = ">",
    "&quot;" = "\"",
    "&#39;" = "'"
  )
  s <- gsub("<[^>]+>", "", as.character(x), perl = TRUE)
  for (k in names(entities)) {
    s <- gsub(k, entities[[k]], s, fixed = TRUE)
  }
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

# Valor de una pregunta o subpregunta como texto. Las preguntas de opción
# múltiple no traen `answer`: las opciones marcadas están en `options`. Las
# grillas de casillas son una lista de opciones, cada una con su `answer`.
alch_valor_texto <- function(x, sep) {
  if (is.list(x)) {
    if (!is.null(x[["answer"]])) {
      x <- x[["answer"]]
    } else if (is.list(x[["options"]])) {
      x <- purrr::map(x[["options"]], "answer")
    } else if (is.null(x[["id"]])) {
      x <- purrr::map(x, \(y) if (is.list(y)) y[["answer"]] else y)
    } else {
      x <- NULL
    }
  }
  x <- as.character(unlist(x, use.names = FALSE))
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_character_ else paste(x, collapse = sep)
}

# Formato ancho con una columna de texto por pregunta o subpregunta.
alch_expandir_respuestas <- function(lista_encuestas, sep) {
  una_pregunta <- function(q, id) {
    id <- as.character(q[["id"]] %||% id)
    texto <- as.character(q[["question"]] %||% NA)[1]
    subs <- q[["subquestions"]]

    if (length(subs) == 0) {
      return(list(
        col = paste0("var", id),
        lab = texto,
        val = alch_valor_texto(q, sep)
      ))
    }

    sub_lab <- purrr::map_chr(
      subs,
      \(s) as.character((if (is.list(s)) s[["question"]]) %||% NA)[1]
    )
    list(
      col = paste0("var", id, "_", names(subs)),
      lab = ifelse(is.na(sub_lab), texto, paste(texto, "-", sub_lab)),
      val = purrr::map_chr(subs, alch_valor_texto, sep = sep)
    )
  }

  largo <- purrr::imap(lista_encuestas, function(encuesta, fila) {
    partes <- purrr::imap(encuesta, una_pregunta)
    list(
      fila = rep(fila, sum(lengths(purrr::map(partes, "col")))),
      col = unlist(purrr::map(partes, "col"), use.names = FALSE),
      lab = unlist(purrr::map(partes, "lab"), use.names = FALSE),
      val = unlist(purrr::map(partes, "val"), use.names = FALSE)
    )
  })
  juntar <- \(campo) unlist(purrr::map(largo, campo), use.names = FALSE)
  fila <- juntar("fila")
  col <- juntar("col")
  lab <- juntar("lab")
  val <- juntar("val")

  columnas <- unique(col)
  labels <- alch_limpiar_html(lab[match(columnas, col)])

  out <- purrr::map2(columnas, labels, function(columna, label) {
    i <- which(col == columna & !is.na(val))
    v <- rep(NA_character_, length(lista_encuestas))
    # Una misma pregunta puede venir más de una vez en una encuesta.
    juntos <- tapply(val[i], fila[i], paste, collapse = sep)
    v[as.integer(names(juntos))] <- as.vector(juntos)
    attr(v, "label") <- label
    v
  })
  tibble::as_tibble(
    stats::setNames(out, columnas),
    .rows = length(lista_encuestas)
  )
}
