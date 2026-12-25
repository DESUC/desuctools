#' @title edad_rut
#'
#' @description
#' Función para calcular una edad estimada según el rut de la persona.
#' Es solo una aproximación. Puede ser inexacta para personas migrantes.
#'
#' @importFrom lubridate date_decimal
#'
#' @param .rut `ìnt`: Vector numérico con el rut (sin dígito verificador).
#' @param fecha_referencia `date`: Vector que contiene la fecha de referencia que determina la edad.
#'  Pueden ser una fecha pasada, actual o futura. También acepta fecha-hora (`POSIXct`);
#'  se usa el día en la zona horaria del vector. Con fecha `NA` la edad es `NA`.
#'
#' @source
#' https://rutificador-chile.com/wp-content/uploads/2022/06/rut-a-edad.html
#'
#' @return
#' integer
#'
#' @examples
#'
#' # Importante: el rut no debe contar con el dígito verificador
#' x <- 20117419
#' fecha <- as.Date("2024-01-31")
#'
#' edad_rut(.rut = x,
#'          fecha_referencia = fecha)
#'
#' @export
edad_rut <- function(.rut, fecha_referencia) {
  # Early return for NA inputs
  if (all(is.na(.rut))) {
    return(rep(NA_integer_, length(.rut)))
  }

  # Coeficientes de la fórmula de conversión
  slope <- 3.3363697569700348e-06
  intercept <- 1932.2573852507373

  # Vectorized calculation
  birth_decimal <- .rut * slope + intercept

  # Crear fechas de nacimiento estimadas
  birth_dates <- lubridate::date_decimal(birth_decimal) |>
    as.Date()

  # Fecha-hora a día: restar segundos daría edades absurdas.
  if (inherits(fecha_referencia, "POSIXt")) {
    tz <- attr(as.POSIXct(fecha_referencia), "tzone")[1] %||% ""
    fecha_referencia <- as.Date(fecha_referencia, tz = tz)
  }

  if (!length(fecha_referencia) %in% c(1, length(.rut))) {
    warning(
      "Length of fecha_referencia doesn't match length of .rut. Recycling fecha_referencia."
    )
  }
  ref_dates <- rep(fecha_referencia, length.out = length(.rut))

  # Años cumplidos; 0 si la fecha es anterior al nacimiento estimado.
  dias <- as.numeric(ref_dates - birth_dates)
  as.integer(pmax(floor(dias / 365.25), 0))
}
