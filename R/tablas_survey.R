# Funciones para análisis de datos de encuestas

#' @title Tabla con intervalos de confianza
#'
#' @description
#' Devuelve tabla de frecuencias con intervalos de confianza para un nivel
#' `level`de significancia entre las categorías de respuesta de la
#' variable `.var`.
#'
#' @name svy_tabla_var_segmento
#'
#' @param .df data frame con diseño complejo
#' @param .var Variable en la que interesa comparar categorías de respuesta.
#' @param .segmento Segmentos de interés para ver diferencias en categorías
#'        de variable `.var`. Por defecto NULL
#' @param miss chr vector. Categorías a excluir en el denominador de `prop_val` y `mean`.
#' @param vartype chr vector. Tipo de error para estimaciones (`ci`, `se`, etc.).
#' @param level double. Nivel de significancia para intervalos de confianza
#'
#' @importFrom rlang %||% .data
#'
#' @return tibble
#'
svy_tabla_var_segmento <- function(.df,
                                   .var,
                                   .segmento = NULL,
                                   miss = NULL,
                                   vartype = c('ci', 'se'),
                                   level = 0.95){

  if (!.var %in% names(.df[["variables"]])) {
    stop("La variable '", .var, "' no existe en los datos.")
  }
  if (!is.null(.segmento) && !.segmento %in% names(.df[["variables"]])) {
    stop("El segmento '", .segmento, "' no existe en los datos.")
  }

  # Columna interna de segmento: evita colisiones con columnas del usuario
  # y permite que .var y .segmento sean la misma variable.
  seg_col <- ".desuc_segmento"

  if (is.null(.segmento)) {
    .df[["variables"]][[seg_col]] <- forcats::as_factor("Total")
    segmento_var <- "Total"
    segmento_lab <- "Total"
  } else {
    .df[["variables"]][[seg_col]] <- forcats::as_factor(.df[["variables"]][[.segmento]])
    segmento_var <- .segmento
    segmento_lab <- attr(.df[["variables"]][[.segmento]], "label", exact = TRUE) %||% "-"
  }

  v_pregunta <- .df[["variables"]][[.var]]

  if (desuc_is_categorical_var(v_pregunta)) {
    v_fct <- forcats::as_factor(v_pregunta)

    if (anyNA(v_fct)) {
      v_fct <- forcats::fct_na_value_to_level(v_fct)
    }

    .df[["variables"]][[.var]] <- v_fct

    if (inherits(.df, "survey.design2")) {
      tab <- desuc_svy_tab_categorica(.df, seg_col, .var, vartype, level)
    } else {
      # Otros diseños de srvyr (p. ej. pesos replicados): ruta srvyr.
      desuc_requiere_srvyr()
      tab <- .df |>
        dplyr::group_by(pick(all_of(c(seg_col, .var))), .drop = FALSE) |>
        dplyr::summarise(
          casos_unwt = srvyr::unweighted(n()),
          casos = srvyr::survey_total(),
          prop = srvyr::survey_prop(
            vartype = vartype,
            level = level,
            proportion = TRUE,
            prop_method = "xlogit"
          ),
          .groups = "drop"
        )
    }

    if (!is.null(miss)) {
      # Para variables labelled, los códigos de `miss` (p.ej. 9) deben
      # reconocerse también por su etiqueta una vez convertidos a factor.
      labels <- attr(v_pregunta, "labels", exact = TRUE)
      miss_lab <- if (is.null(labels)) NULL else names(labels)[labels %in% miss]

      # El denominador de casos válidos se obtiene de los totales ya
      # calculados, sin una segunda agregación sobre el diseño.
      es_miss <- desuc_is_missing_category(tab[[.var]], miss = c(miss, miss_lab))

      tab$casos_val <- stats::ave(
        replace(tab$casos, es_miss, 0),
        tab[[seg_col]],
        FUN = sum
      )
      tab$prop_val <- ifelse(
        es_miss | tab$casos_val == 0,
        NA_real_,
        tab$casos / tab$casos_val
      )
    }
  } else {
    es_valido <- !is.na(v_pregunta) & !(v_pregunta %in% miss)

    .df[["variables"]][[".desuc_is_valid"]] <- es_valido
    .df[["variables"]][[".desuc_val"]] <- ifelse(es_valido, v_pregunta, NA_real_)

    if (inherits(.df, "survey.design2")) {
      tab <- desuc_svy_tab_media(.df, seg_col, vartype, level)
    } else {
      desuc_requiere_srvyr()
      tab <- .df |>
        dplyr::group_by(pick(all_of(seg_col)), .drop = FALSE) |>
        dplyr::summarise(
          casos_unwt = srvyr::unweighted(n()),
          casos = srvyr::survey_total(),
          casos_val = srvyr::survey_total(.data[[".desuc_is_valid"]]),
          mean = srvyr::survey_mean(
            .data[[".desuc_val"]],
            vartype = vartype,
            level = level,
            na.rm = TRUE
          ),
          .groups = "drop"
        )
    }

    tab$pregunta_cat <- "mean"
  }

  tab$pregunta_var <- .var
  tab$pregunta_lab <- attr(v_pregunta, "label", exact = TRUE) %||% "-"

  if (desuc_is_categorical_var(v_pregunta)) {
    names(tab)[names(tab) == .var] <- "pregunta_cat"
  }

  tab$segmento_var <- segmento_var
  tab$segmento_lab <- segmento_lab
  names(tab)[names(tab) == seg_col] <- "segmento_cat"

  if (sum(stringr::str_detect(names(tab), "_upp$|_low$")) == 2) {
    tab <- tab |>
      tidyr::nest(.by = "segmento_cat") |>
      dplyr::mutate(data = purrr::map(data, svy_diff_sig)) |>
      tidyr::unnest(data)
  }

  # Orden de variables de salida
  col_orden <- c("segmento_var", "segmento_lab", "segmento_cat",
                 "pregunta_var", "pregunta_lab", "pregunta_cat")

  col_adicionales <- setdiff(names(tab), col_orden)

  tab <- tab[c(col_orden, col_adicionales)]

  # Orden de casos
  tab[order(tab$segmento_cat, tab$pregunta_cat), ]
}


#' @title Tabla con intervalos de confianza
#'
#' @description
#' Devuelve tabla de frecuencias con intervalos de confianza para un nivel
#' `level`de significancia entre las categorías de respuesta de la
#' variable `.vars`.
#'
#' A diferencia de svy_tabla_var_segmentos, esta funcion puede procesar varias variables
#' y segmentos a la vez.
#'
#' @name svy_tabla_vars_segmentos
#'
#' @param .df `tbl_svy` o `survey.design2`, data.frame con diseño de encuesta.
#' @param .vars c(). Variables de interés respecto.
#' @param .segmentos c(). Lista de variables por las que se quiere segmentar `.vars`.
#' @param miss chr vector. Categorías a excluir en el denominador de `prop_val` y `mean`.
#' @param vartype chr vector. Tipo de error para estimaciones (`ci`, `se`, etc.).
#' @param level double. Nivel de confianza para intervalos.
#'
#' @importFrom rlang enquo
#' @importFrom tidyselect eval_select
#'
#' @return tibble
#'
#' @export
svy_tabla_vars_segmentos <- function(.df,
                                     .vars,
                                     .segmentos = NULL,
                                     miss = NULL,
                                     vartype = c('ci', 'se'),
                                     level = 0.95) {

  if (!inherits(.df, c('tbl_svy', 'survey.design2'))) {
    stop("Se necesita un data.frame con diseno complejo (`tbl_svy` o `survey.design2`).")
  }

  tabla_vars_segmentos(
    .df = .df,
    .vars = {{ .vars }},
    .segmentos = {{ .segmentos }},
    miss = miss,
    vartype = vartype,
    level = level
  )
}

#' @export
#' @rdname tabla_vars_segmentos
#' @param vartype chr vector. Tipo de error para estimaciones de encuesta.
#' @param level double. Nivel de confianza para intervalos.
tabla_vars_segmentos.tbl_svy <- function(
  .df,
  .vars,
  .segmentos = NULL,
  miss = NULL,
  vartype = c("ci", "se"),
  level = 0.95,
  ...
) {
  vars <- desuc_eval_select_names(
    data = .df[["variables"]],
    sel_quo = rlang::enquo(.vars),
    allow_null = FALSE
  )

  segmentos <- desuc_eval_select_names(
    data = .df[["variables"]],
    sel_quo = rlang::enquo(.segmentos),
    allow_null = TRUE
  )

  tab <- purrr::map(
    vars,
    \(x_v) {
      purrr::map(
        segmentos,
        \(y_s) {
          svy_tabla_var_segmento(
            .df = .df,
            .var = x_v,
            .segmento = y_s,
            miss = miss,
            vartype = vartype,
            level = level
          )
        }
      )
    }
  )

  tab |>
    purrr::list_flatten() |>
    purrr::list_rbind() |>
    tibble::as_tibble()
}

#' @export
#' @rdname tabla_vars_segmentos
tabla_vars_segmentos.survey.design2 <- function(
  .df,
  .vars,
  .segmentos = NULL,
  miss = NULL,
  vartype = c("ci", "se"),
  level = 0.95,
  ...
) {
  tabla_vars_segmentos.tbl_svy(
    .df = .df,
    .vars = {{ .vars }},
    .segmentos = {{ .segmentos }},
    miss = miss,
    vartype = vartype,
    level = level
  )
}


#' @title Comparación entre intervalos de confianza
#'
#' @description
#' Determina diferencias significativas según intervalos de confianza calculados con
#' `survey`.
#'
#' @name svy_diff_sig
#'
#' @param .df data.frame con variables `\\*_upp` y `\\*_low`
#'
#' @importFrom stringr str_detect str_which
#'
#' @return data.frame
#'
#' @export
svy_diff_sig <- function(.df){

  var_name <- colnames(.df)

  if(sum(stringr::str_detect(var_name, "_upp$|_low$")) != 2) {
    stop("Se necesita el intervalo de confianza con variables '_upp' y '_low'")
  }

  var_low <- var_name[stringr::str_which(var_name, '_low$')]
  var_upp <- var_name[stringr::str_which(var_name, '_upp$')]

  # 1 si no hay columna "casos".
  val_count <- .df[['casos']] %||% 1

  # Eliminar del cálculo de diferencias niveles en los que no hayan respuestas.
  val_low   <- ifelse(val_count == 0, NA, .df[[var_low]])
  val_upp   <- ifelse(val_count == 0, NA, .df[[var_upp]])

  suppressWarnings(
    # Aparece warnings por grupos en donde no hay valores válidos.
    .df$diff_sig <-
      min(val_upp, na.rm = TRUE) < val_low |
      max(val_low, na.rm = TRUE) > val_upp
  )

  .df
}

desuc_requiere_srvyr <- function() {
  if (!requireNamespace("srvyr", quietly = TRUE)) {
    stop("Este dise\u00f1o no es `survey.design2`: se necesita el paquete 'srvyr'.", call. = FALSE)
  }
}
