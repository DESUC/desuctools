# Precisión muestral ------------------------------------------------------

#' @title Margen de error muestral
#'
#' @name moe
#'
#' @description
#' Margen de error (semiancho del intervalo de confianza) de una proporción o de una media,
#' a partir del tamaño muestral. Sirve para planificar muestras y para informar la precisión
#' en propuestas. Con la base de datos disponible conviene estimar el error con el diseño, por
#' ejemplo con [svy_tabla_vars_segmentos()].
#'
#' @details
#' El error estándar es `sqrt(p * (1 - p) / n)` para una proporción (aproximación de Wald) y
#' `sd / sqrt(n)` para una media. Se multiplica por `sqrt(deff)` y por la corrección de
#' población finita, `sqrt((N - n) / (N - 1))`.
#'
#' La aproximación de Wald es poco fiable con muestras pequeñas o proporciones cercanas a 0 o 1.
#'
#' Los argumentos `n`, `p`, `sd`, `N` y `deff` aceptan vectores: deben tener largo 1 o el largo
#' del vector más largo.
#'
#' @param n numeric. Tamaño de la muestra.
#' @param p numeric. Proporción, entre 0 y 1. Por defecto 0.5, varianza máxima.
#' @param sd numeric. Desviación estándar de la variable.
#' @param N numeric. Tamaño de la población. Con `Inf` (por defecto) o `NA` no se corrige por
#'   población finita. Si `N < n` el resultado es `NA`, con un warning.
#' @param deff numeric. Efecto de diseño. Por defecto 1, muestreo aleatorio simple.
#' @param conf numeric. Nivel de confianza. Por defecto 0.95.
#' @param usar_t logical. Si es `TRUE` (por defecto), el valor crítico de la media es el de
#'   una t con `n - 1` grados de libertad; si es `FALSE`, el de una normal.
#'
#' @return numeric. Margen de error en la escala de la variable: `0.031` equivale a 3,1 puntos
#'   porcentuales.
#'
#' @examples
#' moe_prop(n = 1000)
#' moe_prop(n = c(400, 1000), N = 5000, deff = 1.5)
#' moe_mean(n = 400, sd = 12)
NULL

#' @rdname moe
#' @export
moe_prop <- function(n, p = 0.5, N = Inf, deff = 1, conf = 0.95) {
  if (any(p < 0 | p > 1, na.rm = TRUE)) {
    stop("`p` debe estar entre 0 y 1.", call. = FALSE)
  }
  desuc_moe(
    n = n,
    sd = sqrt(p * (1 - p)),
    N = N,
    deff = deff,
    conf = conf,
    usar_t = FALSE
  )
}

#' @rdname moe
#' @export
moe_mean <- function(n, sd, N = Inf, deff = 1, conf = 0.95, usar_t = TRUE) {
  if (any(sd < 0, na.rm = TRUE)) {
    stop("`sd` no puede ser negativa.", call. = FALSE)
  }
  desuc_moe(
    n = n,
    sd = sd,
    N = N,
    deff = deff,
    conf = conf,
    usar_t = usar_t
  )
}

desuc_moe <- function(n, sd, N, deff, conf, usar_t) {
  if (length(conf) != 1 || is.na(conf) || conf <= 0 || conf >= 1) {
    stop("`conf` debe ser un n\u00famero entre 0 y 1.", call. = FALSE)
  }
  if (any(n <= 0, na.rm = TRUE) || any(deff <= 0, na.rm = TRUE)) {
    stop("`n` y `deff` deben ser mayores que 0.", call. = FALSE)
  }

  args <- list(n = n, sd = sd, N = N, deff = deff)
  largo <- max(lengths(args))
  if (!all(lengths(args) %in% c(1, largo))) {
    stop(
      "Los argumentos deben tener largo 1 o ",
      largo,
      ".",
      call. = FALSE
    )
  }
  args <- lapply(args, \(x) rep_len(as.numeric(x), largo))

  # Corrección de población finita: 1 si N es NA o infinito.
  fpc <- rep(1, largo)
  con_n <- !is.na(args$n) & is.finite(args$N)
  chica <- con_n & args$N < args$n
  if (any(chica)) {
    warning("Hay casos con N < n: el margen de error es NA.", call. = FALSE)
  }
  fpc[chica] <- NA_real_
  ok <- con_n & !chica & args$N > 1
  fpc[ok] <- sqrt((args$N[ok] - args$n[ok]) / (args$N[ok] - 1))
  # Población de un caso: es un censo.
  fpc[con_n & !chica & args$N <= 1] <- 0

  critico <- rep(stats::qnorm(1 - (1 - conf) / 2), largo)
  if (usar_t) {
    # Con n = 1 no hay grados de libertad.
    gl <- ifelse(args$n > 1, args$n - 1, NA_real_)
    critico <- stats::qt(1 - (1 - conf) / 2, df = gl)
  }

  critico * args$sd / sqrt(args$n) * sqrt(args$deff) * fpc
}

#' @title Efecto de diseño de Kish por ponderación
#'
#' @description
#' Pérdida de precisión por la desigualdad de los ponderadores:
#' `n * sum(w^2) / sum(w)^2`. Vale 1 si todos los ponderadores son iguales. El tamaño de
#' muestra efectivo es `n / deff_kish(w)`.
#'
#' **No es el efecto de diseño total.** No considera la conglomeración ni la estratificación,
#' y supone que los ponderadores no se relacionan con la variable de interés. Para el efecto
#' de diseño de una estimación, ver `deff` en [svy_tabla_vars_segmentos()].
#'
#' @param w numeric. Ponderadores. Los `NA` se excluyen con un warning. Los casos con
#'   ponderador 0 no aportan información y no se cuentan en `n`.
#'
#' @return numeric de largo 1.
#'
#' @export
#'
#' @examples
#' w <- c(0.5, 0.8, 1, 1.2, 1.5)
#' deff_kish(w)
#'
#' # Tamaño de muestra efectivo
#' length(w) / deff_kish(w)
deff_kish <- function(w) {
  w <- as.numeric(w)
  desuc_advertir_pesos_na(w)
  w <- w[!is.na(w)]
  if (any(w < 0)) {
    stop("Los ponderadores no pueden ser negativos.", call. = FALSE)
  }
  w <- w[w > 0]
  if (length(w) == 0) {
    return(NA_real_)
  }
  length(w) * sum(w^2) / sum(w)^2
}
