# Funciones para formato de dinero ----------------------------------------
#
# @title Funcion para cambiar formato de número.
#
# @description
# Uso interno para funciones específicas.
#

format_prefix <- function(x, prefix, digits, trim = FALSE) {
  x <- round(x, digits = digits)

  if (is.null(prefix)) {
    prefix <- ""
  } else {
    prefix <- paste0(prefix, " ")
  }

  paste0(
    prefix,
    format(
      x,
      trim = trim,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE
    )
  )
}

#' @title Dinero en formato CLP
#'
#' @description
#' Transforma número a texto como `CLP` con separación
#' de miles con `.` y decimales con `,`.
#'
#' @name format_clp
#'
#' @param x numeric
#' @param digits cantidad de dígitos del número entero que se quiere obtener.
#'        Por defecto digits = 0.
#' @param trim logical. Si es `FALSE` (por defecto), los textos se rellenan con espacios
#'        para que todos tengan el mismo ancho. Con `TRUE` no se agregan espacios, lo que
#'        conviene para insertar los valores en un párrafo.
#'
#' @return character
#'
#' @export
#'
#' @examples
#'
#' format_clp(1000000)
#' format_clp(c(1, 1000000), trim = TRUE)
#'
format_clp <- function(x, digits = 0, trim = FALSE) {
  format_prefix(x, prefix = "CLP", digits = digits, trim = trim)
}


#' @title Dinero en formato $
#'
#' @description
#' Transforma número a texto como `$` con separación
#' de miles con `.` y decimales con `,`.
#'
#' @name format_dinero
#'
#' @param x numeric
#' @param digits cantidad de dígitos del número entero que se quiere obtener.
#'        Por defecto digits = 0.
#' @param trim logical. Si es `FALSE` (por defecto), los textos se rellenan con espacios
#'        para que todos tengan el mismo ancho. Con `TRUE` no se agregan espacios, lo que
#'        conviene para insertar los valores en un párrafo.
#'
#' @return character
#'
#' @export
#'
#' @examples
#'
#' format_dinero(1000000)
#'
format_dinero <- function(x, digits = 0, trim = FALSE) {
  format_prefix(x, prefix = "$", digits = digits, trim = trim)
}


#' @title Número en formato para texto
#'
#' @description
#' Transforma número a texto con separación
#' de miles con `.` y decimales con `,`.
#'
#' @name format_num
#'
#' @param x numeric
#' @param digits cantidad de dígitos del número entero que se quiere obtener.
#'        Por defecto digits = 0.
#' @param trim logical. Si es `FALSE` (por defecto), los textos se rellenan con espacios
#'        para que todos tengan el mismo ancho. Con `TRUE` no se agregan espacios, lo que
#'        conviene para insertar los valores en un párrafo.
#'
#' @return character
#'
#' @export
#'
#' @examples
#'
#' format_num(1000000)
#'
format_num <- function(x, digits = 0, trim = FALSE) {
  format_prefix(x, prefix = NULL, digits = digits, trim = trim)
}
