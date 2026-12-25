#' @title Repartir un total en enteros proporcionales
#'
#' @description
#' Reparte `n` unidades (por ejemplo, encuestas o puntos muestrales) en proporción a `pob`, con
#' el método del mayor resto. La suma del resultado es siempre exactamente `n`.
#'
#' @details
#' Con `minimo`, los grupos cuya cuota proporcional es menor que el mínimo reciben el mínimo, y
#' el resto se reparte en proporción a `pob` entre los demás grupos. El paso se repite hasta que
#' ningún grupo queda bajo el mínimo. Por eso, con `minimo` la asignación deja de ser
#' proporcional y los ponderadores deben corregirlo.
#'
#' Los grupos con población 0 reciben 0, también si hay un mínimo. Los empates se resuelven por
#' orden de aparición. No se verifica que la asignación sea menor que la población del grupo.
#'
#' @param pob numeric. Tamaño de cada grupo: población, viviendas o proporciones. Sin `NA` ni
#'   valores negativos.
#' @param n Entero. Total que se reparte.
#' @param minimo Entero. Asignación mínima de cada grupo con población. Por defecto 0.
#'
#' @return integer del largo de `pob` y con sus nombres.
#'
#' @export
#'
#' @examples
#' repartir_enteros(c(norte = 500, centro = 300, sur = 200), n = 7)
#'
#' # Al menos 2 en cada grupo
#' repartir_enteros(c(norte = 900, centro = 80, sur = 20), n = 10, minimo = 2)
repartir_enteros <- function(pob, n, minimo = 0) {
  es_entero <- function(x) {
    is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 0 && x == round(x)
  }
  if (!is.numeric(pob) || any(!is.finite(pob)) || any(pob < 0)) {
    stop("`pob` debe ser num\u00e9rico, sin NA ni valores negativos.", call. = FALSE)
  }
  if (!es_entero(n) || !es_entero(minimo)) {
    stop("`n` y `minimo` deben ser enteros mayores o iguales que 0.", call. = FALSE)
  }

  activo <- pob > 0
  if (n > 0 && !any(activo)) {
    stop("No hay grupos con poblaci\u00f3n para repartir `n`.", call. = FALSE)
  }
  if (minimo * sum(activo) > n) {
    stop(
      "`n` no alcanza para el m\u00ednimo: se necesitan ",
      minimo * sum(activo),
      ".",
      call. = FALSE
    )
  }

  cuota <- stats::setNames(numeric(length(pob)), names(pob))
  libre <- activo
  repeat {
    resto_n <- n - minimo * sum(activo & !libre)
    cuota[libre] <- resto_n * (pob[libre] / sum(pob[libre]))
    bajo <- libre & cuota < minimo - 1e-9
    if (!any(bajo)) {
      break
    }
    cuota[bajo] <- minimo
    libre <- libre & !bajo
  }

  # La tolerancia evita que 3 quede como 2.999999 y pierda una unidad.
  base <- floor(cuota + 1e-9)
  faltan <- n - sum(base)
  orden <- order(-round(cuota - base, 9))
  base[orden[seq_len(faltan)]] <- base[orden[seq_len(faltan)]] + 1

  storage.mode(base) <- "integer"
  base
}
