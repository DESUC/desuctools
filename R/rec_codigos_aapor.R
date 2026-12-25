#' @title Codigos de disposición final según AAPOR
#'
#' @description
#' Recodificación de códigos de disposición final de casos según AAPOR.
#'
#' El grupo se obtiene de los dos primeros dígitos del código: 11, 12, 21, 22, 23, 31 y 39.
#' Los códigos 400 a 499 son 40, no elegible. Hay tres excepciones: 2111 y 2112 (rechazo del
#' hogar y del seleccionado) son 21, rechazo, y 240 es 22, no contacto.
#'
#' El 240 no es un código de AAPOR, sino de los cuestionarios DESUC: persona seleccionada no
#' ubicable o que no puede atender. Equivale a 2.21, *Selected respondent unavailable*, que
#' AAPOR (2023) ubica en 2.20, *Non-contact*.
#'
#' Los demás códigos (por ejemplo, 201 o 320 a 389) no tienen grupo: quedan en `NA` y se
#' informan con un warning. Los `NA` de entrada se mantienen sin warning.
#'
#' Tabla de códigos a partir de Casen 2015:
#'
#' ```
#' val                                                      label
#' 110                                        Entrevista completa
#' 120                                         Entrevista parcial
#' 211                                   Se rechazó la entrevista
#' 2111                            Se rechazó la entrevista Hogar
#' 2112                     Se rechazó la entrevista Seleccionado
#' 212                               Se interrumpió la entrevista
#' 223                            Se impidió acceso a la vivienda
#' 224                   Vivienda ocupada sin moradores presentes
#' 225                  Informante no ubicable o no puede atender
#' 231                                      Muerte del informante
#' 232           Informante impedido físico/mental para contestar
#' 233                                         Problema de idioma
#' 236                                        Otra razón elegible
#' 311                                      No se envió a terreno
#' 317                         Area peligrosa o de difícil acceso
#' 318                      No fue posible localizar la dirección
#' 390                     Otra razón de elegibilidad desconocida
#' 410                                           Fuera de muestra
#' 451            Empresa, oficina de gobierno u otra institución
#' 452     Institución (Hospital, cárcel, asilo de ancianos, etc)
#' 453      Dormitorio colectivo (Militar, de trabajo, internado)
#' 454 Vivienda en demolición, incendiada, destruida o erradicada
#' 461                             Vivienda particular desocupada
#' 462                      Vivienda de veraneo o de uso temporal
#' 463                                     Otra razón no elegible
#' ```
#'
#' @param codigo Código de disposición final de casos: número, o texto con el número.
#'
#' @return vector `haven_labelled` con los códigos agrupados.
#'
#' @seealso [tasas_aapor()] para calcular tasas de respuesta.
#' @export
#'
#' @examples rec_cdf(c(110, 212, 2111, 240))
rec_cdf <- function(codigo) {
  num <- desuc_codigo_numerico(codigo)

  cdf <- dplyr::case_when(
    num %in% c(2111, 2112) ~ 21L,
    num == 240 ~ 22L,
    num %/% 10 == 11 ~ 11L,
    num %/% 10 == 12 ~ 12L,
    num %/% 10 == 21 ~ 21L,
    num %/% 10 == 22 ~ 22L,
    num %/% 10 == 23 ~ 23L,
    num %/% 10 == 31 ~ 31L,
    num %/% 10 == 39 ~ 39L,
    num %/% 100 == 4 ~ 40L
  )

  sin_grupo <- unique(as.vector(codigo)[is.na(cdf) & !is.na(codigo)])
  if (length(sin_grupo) > 0) {
    warning(
      "C\u00f3digos sin grupo AAPOR, quedan en NA: ",
      paste(sort(sin_grupo), collapse = ", "),
      call. = FALSE
    )
  }

  haven::labelled(
    cdf,
    labels = c(
      "I - Entrevistas Completas" = 11L,
      "P - Entrevistas Parciales" = 12L,
      "R - Rechazos" = 21L,
      "NC - No Contacto" = 22L,
      "O - Otros, No Responde" = 23L,
      "UH - Elegibilidad Desconocida" = 31L,
      "OH - Elegibilidad Desconocida, Otros" = 39L,
      "NE - No Elegible" = 40L
    )
  )
}

# Código como número. El texto que no es un número queda en NA.
desuc_codigo_numerico <- function(x) {
  if (is.factor(x) || is.character(x)) {
    return(suppressWarnings(as.numeric(as.character(x))))
  }
  as.vector(unclass(x))
}
