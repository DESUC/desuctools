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
#' @param casos_se logical. Si es `FALSE`, omite `casos_se` y `casos_val_se` (más rápido).
#' @param deff logical. Si es `TRUE`, agrega `deff`, `gl` y `n_upm`.
#'
#' @importFrom rlang %||% .data
#'
#' @return tibble
#'
svy_tabla_var_segmento <- function(
  .df,
  .var,
  .segmento = NULL,
  miss = NULL,
  vartype = c('ci', 'se'),
  level = 0.95,
  casos_se = TRUE,
  deff = FALSE
) {
  if (deff && !inherits(.df, "survey.design2")) {
    stop(
      "`deff = TRUE` solo est\u00e1 disponible para dise\u00f1os `survey.design2`.",
      call. = FALSE
    )
  }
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
    .df[["variables"]][[seg_col]] <- forcats::as_factor(.df[["variables"]][[
      .segmento
    ]])
    segmento_var <- .segmento
    segmento_lab <- attr(
      .df[["variables"]][[.segmento]],
      "label",
      exact = TRUE
    ) %||%
      "-"
  }

  v_pregunta <- .df[["variables"]][[.var]]

  # Códigos y etiquetas de `miss` (p. ej. 9 y "NS/NR").
  miss_todos <- c(miss, desuc_miss_etiquetas(v_pregunta, miss))

  if (desuc_is_categorical_var(v_pregunta, miss = miss)) {
    v_fct <- forcats::as_factor(v_pregunta)

    if (anyNA(v_fct)) {
      v_fct <- forcats::fct_na_value_to_level(v_fct)
    }

    .df[["variables"]][[.var]] <- v_fct

    if (inherits(.df, "survey.design2")) {
      tab <- desuc_svy_tab_categorica(
        .df,
        seg_col,
        .var,
        vartype,
        level,
        casos_se = casos_se,
        deff = deff
      )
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

    tab <- desuc_svy_ic_degenerado(tab)

    if (!is.null(miss)) {
      # Para variables labelled, los códigos de `miss` (p.ej. 9) deben
      # reconocerse también por su etiqueta una vez convertidos a factor.
      # El denominador de casos válidos se obtiene de los totales ya
      # calculados, sin una segunda agregación sobre el diseño.
      es_miss <- desuc_is_missing_category(tab[[.var]], miss = miss_todos)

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
    v_num <- desuc_como_numero(v_pregunta)
    es_valido <- !is.na(v_num) & !(v_num %in% miss)

    .df[["variables"]][[".desuc_is_valid"]] <- es_valido
    .df[["variables"]][[".desuc_val"]] <- ifelse(es_valido, v_num, NA_real_)

    if (inherits(.df, "survey.design2")) {
      tab <- desuc_svy_tab_media(
        .df,
        seg_col,
        vartype,
        level,
        casos_se = casos_se,
        deff = deff
      )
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

  if (!casos_se) {
    tab$casos_se <- NULL
    tab$casos_val_se <- NULL
  }

  tab$pregunta_var <- .var
  tab$pregunta_lab <- attr(v_pregunta, "label", exact = TRUE) %||% "-"

  es_categorica <- desuc_is_categorical_var(v_pregunta, miss = miss)
  if (es_categorica) {
    names(tab)[names(tab) == .var] <- "pregunta_cat"
  }

  tab$segmento_var <- segmento_var
  tab$segmento_lab <- segmento_lab
  names(tab)[names(tab) == seg_col] <- "segmento_cat"

  if (sum(stringr::str_detect(names(tab), "_upp$|_low$")) == 2) {
    if (es_categorica) {
      # RULE-015: dentro de cada segmento, contra la primera categoría válida.
      tab <- tab |>
        tidyr::nest(.by = "segmento_cat") |>
        dplyr::mutate(
          data = purrr::map(data, \(x) svy_diff_sig(x, miss = miss_todos))
        ) |>
        tidyr::unnest(data)
    } else {
      # RULE-015: en medias (una fila por segmento), contra el primer segmento.
      tab <- svy_diff_sig(tab)
    }
  }

  # Orden de variables de salida
  col_orden <- c(
    "segmento_var",
    "segmento_lab",
    "segmento_cat",
    "pregunta_var",
    "pregunta_lab",
    "pregunta_cat"
  )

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
#' Puede procesar varias variables y segmentos a la vez.
#'
#' @name svy_tabla_vars_segmentos
#'
#' @param .df `tbl_svy` o `survey.design2`, data.frame con diseño de encuesta.
#' @param .vars c(). Variables de interés respecto.
#' @param .segmentos c(). Lista de variables por las que se quiere segmentar `.vars`.
#' @param miss chr vector. Categorías a excluir en el denominador de `prop_val` y `mean`.
#' @param vartype chr vector. Tipo de error para estimaciones (`ci`, `se`, etc.).
#' @param level double. Nivel de confianza para intervalos.
#' @param casos_se logical. Si es `FALSE`, omite las columnas `casos_se` y
#'   `casos_val_se` y no calcula esos errores estándar, lo que acelera el cálculo.
#'   Por defecto `TRUE`.
#' @param deff logical. Si es `TRUE`, agrega tres columnas para evaluar la precisión de cada
#'   estimación. Por defecto `FALSE`. Solo para diseños `survey.design2`.
#'   * `deff`: efecto de diseño de `prop` o `mean`. Compara la varianza estimada con la de una
#'     muestra aleatoria simple con reemplazo del mismo tamaño dentro del segmento, igual que
#'     `survey::svymean(deff = "replace")`. Es `NA` si no hay variabilidad.
#'   * `gl`: grados de libertad del segmento, UPM menos estratos con casos. Los intervalos de
#'     confianza no usan este valor, sino los grados de libertad del diseño completo.
#'   * `n_upm`: número de unidades primarias de muestreo con casos en el segmento.
#'
#'   En variables numéricas las tres columnas consideran solo los casos válidos.
#'
#' @details
#' El intervalo de `prop` no está definido si la proporción es 0 o 1: `prop_low` y `prop_upp`
#' son `NaN` y `diff_sig` es `NA`.
#'
#' @importFrom rlang enquo
#' @importFrom tidyselect eval_select
#'
#' @return tibble
#'
#' @export
svy_tabla_vars_segmentos <- function(
  .df,
  .vars,
  .segmentos = NULL,
  miss = NULL,
  vartype = c('ci', 'se'),
  level = 0.95,
  casos_se = TRUE,
  deff = FALSE
) {
  if (!inherits(.df, c('tbl_svy', 'survey.design2'))) {
    stop(
      "Se necesita un data.frame con diseno complejo (`tbl_svy` o `survey.design2`)."
    )
  }

  tabla_vars_segmentos(
    .df = .df,
    .vars = {{ .vars }},
    .segmentos = {{ .segmentos }},
    miss = miss,
    vartype = vartype,
    level = level,
    casos_se = casos_se,
    deff = deff
  )
}

#' @title Tabla con intervalos de confianza (obsoleta)
#'
#' @description
#' Nombre anterior de [svy_tabla_vars_segmentos()], retirado en 2023. Se repone para que los
#' scripts que lo usan sigan funcionando. Emite un warning de obsolescencia y entrega la
#' tabla de la función actual, por lo que las columnas y el tratamiento de los `NA` son los de
#' `svy_tabla_vars_segmentos()`.
#'
#' @param .df `tbl_svy` o `survey.design2`, data.frame con diseño de encuesta.
#' @param .var Variable de interés.
#' @param .segmentos `vars()` o `c()`. Variables por las que se quiere segmentar `.var`.
#' @param ... Otros argumentos de [svy_tabla_vars_segmentos()], como `level` o `miss`.
#'
#' @return tibble
#'
#' @keywords internal
#' @export
svy_tabla_var_segmentos <- function(.df, .var, .segmentos = NULL, ...) {
  .Deprecated("svy_tabla_vars_segmentos", package = "desuctools")

  svy_tabla_vars_segmentos(
    .df = .df,
    .vars = {{ .var }},
    .segmentos = {{ .segmentos }},
    ...
  )
}

#' @export
#' @rdname tabla_vars_segmentos
#' @param casos_se logical. Con diseño complejo, si es `FALSE` omite `casos_se` y
#'   `casos_val_se`.
#' @param deff logical. Con diseño `survey.design2`, si es `TRUE` agrega `deff`, `gl` y
#'   `n_upm`. Ver [svy_tabla_vars_segmentos()].
#' @param vartype chr vector. Tipo de error para estimaciones de encuesta.
#' @param level double. Nivel de confianza para intervalos.
tabla_vars_segmentos.tbl_svy <- function(
  .df,
  .vars,
  .segmentos = NULL,
  miss = NULL,
  vartype = c("ci", "se"),
  level = 0.95,
  casos_se = TRUE,
  deff = FALSE,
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
            level = level,
            casos_se = casos_se,
            deff = deff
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
  casos_se = TRUE,
  deff = FALSE,
  ...
) {
  tabla_vars_segmentos.tbl_svy(
    .df = .df,
    .vars = {{ .vars }},
    .segmentos = {{ .segmentos }},
    miss = miss,
    vartype = vartype,
    level = level,
    casos_se = casos_se,
    deff = deff
  )
}


#' @title Comparación entre intervalos de confianza
#'
#' @description
#' Determina diferencias significativas según intervalos de confianza calculados con
#' `survey`. Cada fila se compara contra la fila de referencia: la primera fila
#' válida (con casos, intervalo definido y que no es una categoría missing).
#' `diff_sig` es `TRUE` si los intervalos no se traslapan, `FALSE` si se traslapan
#' (o si es la referencia) y `NA` en filas sin casos, sin intervalo o missing.
#'
#' En `svy_tabla_vars_segmentos()`, las categorías se comparan dentro de cada
#' segmento contra la primera categoría; las medias se comparan contra el primer
#' segmento.
#'
#' @name svy_diff_sig
#'
#' @param .df data.frame con variables `\\*_upp` y `\\*_low`. Si tiene `casos`, las
#'   filas con 0 casos quedan en `NA`; si tiene `pregunta_cat`, las categorías missing
#'   (`NA` y las de `miss`) quedan en `NA`.
#' @param miss chr vector. Categorías de `pregunta_cat` excluidas de la comparación.
#'
#' @importFrom stringr str_detect str_which
#'
#' @return data.frame
#'
#' @export
svy_diff_sig <- function(.df, miss = NULL) {
  var_name <- colnames(.df)

  if (sum(stringr::str_detect(var_name, "_upp$|_low$")) != 2) {
    stop("Se necesita el intervalo de confianza con variables '_upp' y '_low'")
  }

  var_low <- var_name[stringr::str_which(var_name, '_low$')]
  var_upp <- var_name[stringr::str_which(var_name, '_upp$')]

  n <- nrow(.df)
  val_low <- .df[[var_low]]
  val_upp <- .df[[var_upp]]

  # Casos de cada fila; en medias cuentan los casos válidos.
  val_count <- .df[["casos"]] %||% rep(1, n)
  es_media <- !is.null(.df[["pregunta_cat"]]) &&
    all(as.character(.df[["pregunta_cat"]]) %in% "mean")
  if (es_media && !is.null(.df[["casos_val"]])) {
    val_count <- .df[["casos_val"]]
  }

  es_miss <- if (is.null(.df[["pregunta_cat"]]) || es_media) {
    rep(FALSE, n)
  } else {
    desuc_is_missing_category(.df[["pregunta_cat"]], miss = miss)
  }

  valido <- !es_miss &
    !is.na(val_count) &
    val_count > 0 &
    !is.na(val_low) &
    !is.na(val_upp)

  diff_sig <- rep(NA, n)
  ref <- which(valido)[1]
  if (!is.na(ref)) {
    diff_sig[valido] <- val_low[valido] > val_upp[ref] |
      val_upp[valido] < val_low[ref]
    diff_sig[ref] <- FALSE
  }

  .df$diff_sig <- diff_sig

  .df
}

desuc_requiere_srvyr <- function() {
  if (!requireNamespace("srvyr", quietly = TRUE)) {
    stop(
      "Este dise\u00f1o no es `survey.design2`: se necesita el paquete 'srvyr'.",
      call. = FALSE
    )
  }
}
