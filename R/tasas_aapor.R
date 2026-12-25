#' @title Tasas de resultado AAPOR
#'
#' @description
#' Calcula las tasas de respuesta (RR), cooperación (COOP), rechazo (REF) y contacto (CON) de
#' AAPOR a partir de los códigos de disposición final. Agrupa los códigos con [rec_cdf()].
#'
#' @details
#' Con I = entrevistas completas (grupo 11), P = parciales (12), R = rechazos (21),
#' NC = no contacto (22), O = otros (23) y U = elegibilidad desconocida (31 y 39):
#'
#' ```
#' RR1   = I / (I + P + R + NC + O + U)       RR2   = (I + P) / mismo denominador
#' RR3   = I / (I + P + R + NC + O + e * U)   RR4   = (I + P) / mismo denominador
#' RR5   = I / (I + P + R + NC + O)           RR6   = (I + P) / mismo denominador
#' COOP1 = I / (I + P + R + O)                COOP2 = (I + P) / mismo denominador
#' COOP3 = I / (I + P + R)                    COOP4 = (I + P) / mismo denominador
#' REF1, REF2, REF3 = R / denominador de RR1, RR3 y RR5
#' CON1, CON2, CON3 = (I + P + R + O) / denominador de RR1, RR3 y RR5
#' ```
#'
#' Los casos no elegibles (40) no entran en ninguna tasa.
#'
#' `e` es la proporción de casos de elegibilidad desconocida que se estima elegible. No tiene
#' valor por defecto porque depende del estudio: sin `e`, las tasas que la usan (RR3, RR4, REF2
#' y CON2) son `NA`. Una opción habitual es la proporción de elegibles entre los casos de
#' elegibilidad conocida; AAPOR pide informar cómo se obtuvo.
#'
#' Cada caso debe aparecer una vez, con su disposición final. Los casos sin grupo AAPOR y los
#' `NA` se excluyen con un warning, lo que puede inflar las tasas: conviene clasificarlos antes.
#'
#' @param codigo Código de disposición final de cada caso (110, 2111, ...), o el grupo que
#'   entrega [rec_cdf()] (11, 12, 21, ...).
#' @param tabla Vector con nombres para traducir códigos propios del cuestionario a códigos
#'   AAPOR, como `c("1" = 2111, "2" = 223)`. Los códigos de `codigo` que no están en los nombres
#'   se usan tal cual, por lo que `tabla` no debe reutilizar códigos AAPOR. Revisar la tabla en
#'   cada estudio: los códigos de la selección Kish no son iguales en todos los cuestionarios.
#' @param e numeric entre 0 y 1. Proporción estimada de elegibles entre los casos de
#'   elegibilidad desconocida.
#' @param wt numeric. Ponderador de cada caso, normalmente el inverso de la probabilidad de
#'   selección. Por defecto todos los casos pesan 1.
#'
#' @return tibble con una fila por tasa y las columnas `tasa`, `numerador`, `denominador` y
#'   `valor` (proporción). `valor` es `NA` si el denominador es 0.
#'
#' @source
#' The American Association for Public Opinion Research, *Standard Definitions: Final
#' Dispositions of Case Codes and Outcome Rates for Surveys*.
#'
#' @export
#'
#' @examples
#' codigos <- rep(c(110, 120, 2111, 223, 231, 317, 461), c(60, 5, 20, 10, 5, 8, 12))
#' tasas_aapor(codigos)
#' tasas_aapor(codigos, e = 0.9)
#'
#' # Códigos propios del cuestionario: 1 es rechazo del hogar y 2, sin acceso
#' tasas_aapor(c(110, 110, 1, 2), tabla = c("1" = 2111, "2" = 223))
tasas_aapor <- function(codigo, tabla = NULL, e = NULL, wt = NULL) {
  if (
    !is.null(e) && (!is.numeric(e) || length(e) != 1 || is.na(e) || e < 0 || e > 1)
  ) {
    stop("`e` debe ser un n\u00famero entre 0 y 1.", call. = FALSE)
  }
  wt <- wt %||% rep(1, length(codigo))
  if (length(wt) != length(codigo)) {
    stop("`wt` debe tener el largo de `codigo`.", call. = FALSE)
  }

  codigo <- if (is.factor(codigo)) {
    as.character(codigo)
  } else {
    as.vector(unclass(codigo))
  }

  if (!is.null(tabla)) {
    if (is.null(names(tabla)) || anyDuplicated(names(tabla))) {
      stop("`tabla` debe tener nombres, sin repetir.", call. = FALSE)
    }
    pos <- match(as.character(codigo), names(tabla))
    codigo <- ifelse(
      is.na(pos),
      as.character(codigo),
      as.character(tabla)[pos]
    )
  }

  # Los grupos de rec_cdf() tienen dos dígitos: no se confunden con códigos.
  num <- desuc_codigo_numerico(codigo)
  es_grupo <- num %in% c(11, 12, 21, 22, 23, 31, 39, 40)
  grupo <- ifelse(es_grupo, num, NA_real_)
  grupo[!es_grupo] <- as.vector(unclass(rec_cdf(codigo[!es_grupo])))

  n_na <- sum(is.na(grupo))
  if (n_na > 0) {
    warning(
      "Se excluyeron ",
      n_na,
      " casos sin grupo AAPOR; las tasas no los consideran.",
      call. = FALSE
    )
  }
  desuc_advertir_pesos_na(wt[!is.na(grupo)])

  suma <- function(g) sum(wt[grupo %in% g], na.rm = TRUE)
  i <- suma(11)
  p <- suma(12)
  r <- suma(21)
  nc <- suma(22)
  o <- suma(23)
  u <- suma(c(31, 39))

  elegibles <- i + p + r + nc + o
  den <- c(elegibles + u, elegibles + (e %||% NA_real_) * u, elegibles)

  out <- tibble::tibble(
    tasa = c(
      paste0("RR", 1:6),
      paste0("COOP", 1:4),
      paste0("REF", 1:3),
      paste0("CON", 1:3)
    ),
    numerador = c(
      rep(c(i, i + p), 5),
      rep(r, 3),
      rep(i + p + r + o, 3)
    ),
    denominador = c(
      rep(den, each = 2),
      rep(c(i + p + r + o, i + p + r), each = 2),
      den,
      den
    )
  )
  out$valor <- ifelse(
    out$denominador %in% 0,
    NA_real_,
    out$numerador / out$denominador
  )
  out
}
