#' @title Clasificación NSE AIM 2023
#'
#' @description
#'
#' Clasifica el nivel socioeconómico (GSE) según la
#' actualización AIM 2023, usando:
#'
#' - `.edu_jh`: educación del principal sostenedor del hogar (códigos del cuestionario P1: 1-10, 99 = NS/NR)
#' - `.ocu_jh`: ocupación del principal sostenedor del hogar (códigos del cuestionario P2: 1-10, 99 = NS/NR)
#' - `.tramo_ingreso`: tramo de ingreso autónomo per cápita equivalente (P4: 1-7, 99 = NS/NR). El
#'   cuestionario AIM ya pregunta el tramo según el número de personas del hogar (P3), por lo que el
#'   tramo es directamente el YPCE.
#'
#' La función recodifica los códigos del cuestionario a los niveles AIM (educación 1-5, ocupación 1-6)
#' y asigna el GSE con la matriz de la lámina 14 del manual. Un 99 o un NA en cualquier insumo da NA.
#'
#' Devuelve el GSE (E, D, C3, C2, C1b, C1a, AB) como vector labelled (1-7) o factor ordenado.
#'
#' ## Preguntas:
#'
#' ### Educación del jefe de hogar
#'
#' `edu_jh`: ¿Cuál es el nivel educacional alcanzado (último año aprobado) por el principal sostenedor del hogar?
#'
#'    - 1 a 1 Sin estudios formales
#'    - 2 a 1 Básica incompleta / primaria o preparatoria incompleta
#'    - 3 a 2 Básica completa / primaria o preparatoria completa
#'    - 4 a 3 Media científico humanista o media técnico profesional incompleta / humanidades incompleta
#'    - 5 a 3 Media científico humanista o media técnico profesional completa / humanidades completa
#'    - 6 a 4 Instituto técnico (CFT) o instituto profesional incompleto (carreras 1 a 3 años)
#'    - 7 a 4 Instituto técnico (CFT) o instituto profesional completo (carreras 1 a 3 años) / hasta suboficial de FF.AA./Carabineros
#'    - 8 a 4 Universitaria incompleta (carreras de 4 o mas años)
#'    - 9 a 5 Universitaria completa (carreras de 4 o mas años) / oficial de FF.AA./Carabineros
#'    - 10 a 5 Postgrado (Postítulo, Máster, Magíster, Doctor)
#'
#' ### Ocupación del jefe de hogar
#'
#' `ocu_jh` ¿Cuál de las siguientes ocupaciónes corresponde al trabajo del principal sostenedor del hogar?<br>
#' (SI EL PRINCIPAL SOSTENEDOR DEL HOGAR ESTA CESANTE O ES JUBILADO, PREGUNTAR POR LA ULTIMA OCUPACION REMUNERADA QUE TUVO)<br>
#' (SI EL PRINCIPAL SOSTENEDOR TIENE MAS DE 1 TRABAJO, DEBE REGISTRARSE EL DE MAYOR INGRESO)
#'
#' - 1 a 1 Trabajadores no calificados en ventas y servicios, peones agropecuarios, forestales, construcción, etc.
#' - 2 a 2 Obreros, operarios y artesanos de artes mecánicas y de otros oficios
#' - 3 a 3 Trabajadores de los servicios y vendedores de comercio y mercados
#' - 4 a 3 Agricultores y trabajadores calificados agropecuarios y pesqueros
#' - 5 a 3 Operadores de instalaciones y máquinas y montadores / conductores de vehículos
#' - 6 a 3 Otros grupos no identificados (incluye rentistas, incapacitados, etc.)
#' - 7 a 4 Empleados de oficina públicos y privados
#' - 8 a 5 Técnicos y profesionales de nivel medio (incluye hasta suboficiales FF.AA./Carabineros)
#' - 9 a 6 Alto ejecutivo (gerente general o gerente de area o sector) de empresa privadas o públicas. Director o dueño de
#'    grandes empresas. Alto directivo del poder ejecutivo, de los cuerpos legislativos y de la administracion publica
#'    (incluye oficiales de FF.AA./carabineros)
#' - 10 a 6 Profesionales, científicos e intelectuales
#'
#' @source https://aimchile.cl/wp-content/uploads/2025/06/Actualizacion-y-Manual-GSE-AIM-2023.pdf
#'
#' @param .edu_jh Integer. Vector de códigos de educación del cuestionario (P1 AIM: 1-10, 99 = NS/NR).
#' @param .ocu_jh Integer. Vector de códigos de ocupación del cuestionario (P2 AIM: 1-10, 99 = NS/NR).
#' @param .tramo_ingreso Integer. Vector de tramo de ingreso (1-7, 99 = NS/NR).
#' @param factor logical. Si es `TRUE`, retorna factor ordenado; si es `FALSE`, retorna labelled.
#'
#' @return labelled. Vector con la clasificación GSE.
#'
#' @examples
#' personas <- data.frame(
#'   edu_jh        = c(3L, 10L, 2L, 99L),
#'   ocu_jh        = c(1L, 9L, 7L, 3L),
#'   tramo_ingreso = c(4L, 7L, 3L, 2L)
#' )
#' personas$gse <- rec_nse_aim2023(
#'   personas$edu_jh,
#'   personas$ocu_jh,
#'   personas$tramo_ingreso
#' )
#' personas
#' @export
rec_nse_aim2023 <- function(.edu_jh, .ocu_jh, .tramo_ingreso, factor = FALSE) {
  ## --------------------------------------------------------------
  ## 0. Chequeos básicos
  ## --------------------------------------------------------------
  n <- length(.edu_jh)
  if (
    !all(
      length(.ocu_jh) == n,
      length(.tramo_ingreso) == n
    )
  ) {
    stop("Todas las variables deben tener la misma longitud.", call. = FALSE)
  }

  if (any(!is.na(.edu_jh) & !.edu_jh %in% c(1:10, 99))) {
    stop(
      "Hay c\u00f3digos de '.edu_jh' fuera del rango 1-10, 99 (AIM).",
      call. = FALSE
    )
  }
  if (any(!is.na(.ocu_jh) & !.ocu_jh %in% c(1:10, 99))) {
    stop(
      "Hay c\u00f3digos de '.ocu_jh' fuera del rango 1-10, 99 (AIM).",
      call. = FALSE
    )
  }
  if (any(!is.na(.tramo_ingreso) & !.tramo_ingreso %in% c(1:7, 99))) {
    stop(
      "Hay c\u00f3digos de '.tramo_ingreso' fuera del rango 1-7, 99.",
      call. = FALSE
    )
  }

  ## Recodificar educación
  map_edu <- c(1, 1, 2, 3, 3, 4, 4, 4, 5, 5)
  edu_jh_rec <- map_edu[as.integer(.edu_jh)]

  # print(edu_jh_rec)

  ## Recodificar ocupación
  ## Recodificar educación
  map_ocu <- c(1, 2, 3, 3, 3, 3, 4, 5, 6, 6)
  ocu_jh_rec <- map_ocu[as.integer(.ocu_jh)]

  # print(ocu_jh_rec)

  ## Normalizar ingreso
  tramo_clean <- ifelse(.tramo_ingreso == 99L, NA_integer_, .tramo_ingreso)

  ## --------------------------------------------------------------
  ## 1. Tabla YPCE: cruce residentes (1-8) x tramo_ingreso (1-7)
  ##    Aquí se asume YPCE = tramo_ingreso (por tramo equivalente).
  ## --------------------------------------------------------------

  tabla_ypce <- expand.grid(
    residentes = 1:8,
    tramo_ingreso = 1:7
  )
  tabla_ypce$ypce <- tabla_ypce$tramo_ingreso

  ## --------------------------------------------------------------
  ## 2. Tabla GSE AIM 2023 (códigos numéricos P1/P2) en formato ancho
  ## --------------------------------------------------------------
  # fmt: skip
  tabla_gse_wide <- data.frame(
    edu_psh = c(
      1L, 2L, 1L, 2L, 3L, 1L, 2L, 3L, 1L, 3L, 2L, 4L, 1L, 3L, 2L, 4L, 4L, 3L,
      5L, 1L, 4L, 2L, 5L, 5L, 3L, 4L, 5L, 4L, 5L, 5L
    ),
    ocu_psh = c(
      1L, 1L, 2L, 2L, 1L, 3L, 3L, 2L, 4L, 3L, 4L, 1L, 5L, 4L, 5L, 2L, 3L, 5L,
      1L, 6L, 4L, 6L, 2L, 3L, 6L, 5L, 4L, 6L, 5L, 6L
    ),
    YPCE1 = c(
      "E","E","E","E","E","E","E","E","E","E","E","E","E","E","E","D","D","D",
      "D","D","D","D","D","D","D","D","D","D","D","C3"
    ),
    YPCE2 = c(
      "E","E","D","D","D","D","D","D","D","D","D","D","D","D","D","D","D","D",
      "D","D","D","D","C3","C3","C3","C3","C3","C3","C3","C3"
    ),
    YPCE3 = c(
      "D","D","D","D","D","D","D","D","D","C3","C3","C3","C3","C3","C3","C3","C3","C3",
      "C3","C3","C3","C3","C3","C3","C3","C3","C2","C2","C2","C2"
    ),
    YPCE4 = c(
      "C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C3","C2","C2",
      "C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C1b"
    ),
    YPCE5 = c(
      "C3","C3","C3","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2",
      "C2","C2","C2","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1a"
    ),
    YPCE6 = c(
      "C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C2","C1b","C1b","C1b","C1b",
      "C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1a","C1a","C1a"
    ),
    YPCE7 = c(
      "C2","C2","C2","C2","C2","C2","C2","C2","C2","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1b","C1b",
      "C1b","C1b","C1b","C1b","C1b","C1b","C1a","C1a","C1a","C1a","C1a","AB"
    ),
    stringsAsFactors = FALSE
  )

  ## --------------------------------------------------------------
  ## 3. Pasar tabla GSE a formato largo (edu_psh, ocu_psh, ypce, gse)
  ## --------------------------------------------------------------
  tabla_gse <- stats::reshape(
    tabla_gse_wide,
    varying = paste0("YPCE", 1:7),
    v.names = "gse",
    timevar = "ypce",
    times = 1:7,
    direction = "long"
  )
  # reshape crea fila/columna id; ordenamos y limpiamos
  tabla_gse <- tabla_gse[order(tabla_gse$id, tabla_gse$ypce), ]
  rownames(tabla_gse) <- NULL
  tabla_gse$id <- NULL

  ## --------------------------------------------------------------
  ## 4. Asignar el GSE a cada fila
  ## --------------------------------------------------------------
  # Lookup por clave compuesta con match(): conserva el orden de entrada
  # (merge() reordenaba las filas repetidas y mandaba al final las sin match).
  clave_tabla <- paste(tabla_gse$edu_psh, tabla_gse$ocu_psh, tabla_gse$ypce)
  clave_df <- paste(
    as.integer(edu_jh_rec),
    as.integer(ocu_jh_rec),
    as.integer(tramo_clean)
  )
  gse_chr <- tabla_gse$gse[match(clave_df, clave_tabla)]

  ## -------------------------------
  ##  CONVERSIÓN SEGÚN factor =
  ## -------------------------------
  niveles <- c("E", "D", "C3", "C2", "C1b", "C1a", "AB")

  gse <- factor(gse_chr, levels = niveles, ordered = TRUE)

  if (isTRUE(factor)) {
    # Devolver como factor ordenado
    return(gse)
  }

  # Devolver como labelled (caracter con etiquetas)
  return(
    labelled::labelled(
      as.integer(gse),
      labels = stats::setNames(seq_along(niveles), niveles)
    )
  )
}
