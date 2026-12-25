#' @title Recodificación de variables labelled
#'
#' @description
#' Recodificación de un vector labelled_haven utilizando una lista de etiquetas y niveles.
#'
#' @param .vec `labelled_haven`: vector/variable a recodificar
#' @param ls_niveles `list`: lista con recodificaciones.
#'                   Cada nombre debe tener la forma `"valor-Etiqueta"`, con valor
#'                   entero (puede ser negativo: `"-88-No sabe"`). Si un valor está en
#'                   más de una categoría, se usa la primera.
#'
#' @return vector labelled_haven. Los valores que no están en `ls_niveles` quedan en `NA`
#'   con un warning que los nombra. Los `NA` de `.vec` se mantienen, sin warning, salvo que
#'   `ls_niveles` los recodifique.
#'
#' @importFrom labelled labelled var_label
#' @importFrom stringr str_match
#'
#' @examples
#' # vector etiquetado
#' v_labelled <- labelled::labelled(
#'   c(1, 2, 2, 2, 3, 4, 5, 5, 1, NA),
#'   labels = c("Muy de acuerdo" = 1,
#'              "De acuerdo" = 2,
#'              "Ni de acuerdo ni en desacuerdo" = 3,
#'              "En desacuerdo" = 4,
#'              "Muy en desacuerdo" = 5)
#' )
#'
#' # Definir la lista de recodificaciones
#' # IMPORTANTE: el formato es "val_final-Etiqueta = val_inicial"
#' # Donde:
#' #    val_final: serán los valores finales de las etiquetas.
#' #    Etiqueta: etiquetas de los valores anteriormente definidos.
#' #    val_inicial: categorías que se consideran para la recodificación (numéricos)
#'
#' ls_rec <- list(
#'   "1-Muy de acuerdo + De acuerdo" = 1:2,
#'   "2-Ni de acuerdo ni en desacuerdo" = 3,
#'   "3-En desacuerdo + Muy en desacuerdo" = 4:5,
#'   "99-NA" = NA
#' )
#'
#' # Recodificación de v_labelled según niveles de ls_rec
#' rec_labelled(.vec = v_labelled,
#'              ls_niveles = ls_rec)
#'
#' @export
#'
rec_labelled <- function(.vec, ls_niveles) {
  nombres <- names(ls_niveles) %||% rep("", length(ls_niveles))
  partes <- stringr::str_match(nombres, "^\\s*(-?\\d+)\\s*-(.*)$")

  if (length(ls_niveles) == 0 || anyNA(partes[, 1])) {
    stop(
      "Los nombres de `ls_niveles` deben tener la forma \"valor-Etiqueta\". ",
      "Revisar: ",
      paste0("'", nombres[is.na(partes[, 1])], "'", collapse = ", "),
      call. = FALSE
    )
  }

  valores <- if (is.factor(.vec)) as.character(.vec) else as.vector(unclass(.vec))

  # De la última a la primera categoría, para que gane la primera.
  posicion <- rep(NA_integer_, length(valores))
  for (i in rev(seq_along(ls_niveles))) {
    posicion[valores %in% ls_niveles[[i]]] <- i
  }

  sin_mapear <- unique(valores[is.na(posicion) & !is.na(valores)])
  if (length(sin_mapear) > 0) {
    warning(
      "Valores sin categor\u00eda en `ls_niveles`, quedan en NA: ",
      paste(sort(sin_mapear), collapse = ", "),
      call. = FALSE
    )
  }

  numeros <- as.numeric(partes[, 2])

  labelled::labelled(
    numeros[posicion],
    labels = stats::setNames(numeros, partes[, 3]),
    label = labelled::var_label(.vec)
  )
}
