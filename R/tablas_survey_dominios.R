# Estimación por dominios con survey (sin srvyr) --------------------------
#
# Reproduce lo que entregaba srvyr con group_by(.drop = FALSE) +
# survey_total() / survey_prop(prop_method = "xlogit") / survey_mean():
# - estimaciones con las mismas fórmulas que survey::svytotal y
#   survey::svymean sobre el subconjunto del dominio;
# - errores estándar por linealización con survey::svyrecvar sobre el diseño
#   completo (las filas fuera del dominio aportan 0), en una llamada por
#   bloque de columnas en vez de una por celda;
# - intervalos t con los grados de libertad del diseño completo
#   (survey::degf), como srvyr;
# - celdas y segmentos sin casos con 0, como srvyr.
# Solo para objetos `survey.design2`.

desuc_svy_vartype <- function(vartype) {
  match.arg(vartype, c("se", "ci", "var", "cv"), several.ok = TRUE)
}

# Error estándar de cada columna de z (z ya dividido por prob), por bloques
# de columnas para acotar memoria.
desuc_svy_se <- function(dsg, z) {
  p <- ncol(z)
  if (p == 0) {
    return(numeric(0))
  }
  bloque <- max(1L, floor(2e7 / max(1L, nrow(z))))
  se <- numeric(p)
  for (ini in seq(1L, p, by = bloque)) {
    j <- ini:min(p, ini + bloque - 1L)
    v <- survey::svyrecvar(
      z[, j, drop = FALSE],
      dsg$cluster,
      dsg$strata,
      dsg$fpc,
      postStrata = dsg$postStrata
    )
    se[j] <- sqrt(diag(as.matrix(v)))
  }
  se
}

# Códigos de segmento: los niveles del factor y, si hay NA, un grupo NA al
# final (como dplyr::group_by).
desuc_svy_segmentos <- function(s) {
  s_i <- as.integer(s)
  n_lev <- nlevels(s)
  if (anyNA(s_i)) {
    s_i[is.na(s_i)] <- n_lev + 1L
    codigos <- c(seq_len(n_lev), NA_integer_)
  } else {
    codigos <- seq_len(n_lev)
  }
  list(i = s_i, codigos = codigos, n = length(codigos))
}

desuc_svy_factor <- function(codigos, x) {
  structure(codigos, levels = levels(x), class = class(x))
}

# Columnas de error en el orden de `vartype`, con los nombres de srvyr.
desuc_svy_vartype_cols <- function(
  nombre,
  est,
  se,
  vartype,
  q,
  transform = NULL
) {
  out <- list()
  for (vt in vartype) {
    if (vt == "ci") {
      if (is.null(transform)) {
        out[[paste0(nombre, "_low")]] <- est + se * q[1]
        out[[paste0(nombre, "_upp")]] <- est + se * q[2]
      } else {
        ci <- transform(est, se, q)
        out[[paste0(nombre, "_low")]] <- ci$low
        out[[paste0(nombre, "_upp")]] <- ci$upp
      }
    } else if (vt == "se") {
      out[[paste0(nombre, "_se")]] <- se
    } else if (vt == "var") {
      out[[paste0(nombre, "_var")]] <- se^2
    } else if (vt == "cv") {
      out[[paste0(nombre, "_cv")]] <- se / est
    }
  }
  out
}

# Intervalo xlogit de survey::svyciprop: logit con método delta y vuelta
# con expit.
desuc_svy_ci_xlogit <- function(p, se, q) {
  eta <- log(p / (1 - p))
  se_eta <- se / (p * (1 - p))
  expit <- function(e) exp(e) / (1 + exp(e))
  list(low = expit(eta + se_eta * q[1]), upp = expit(eta + se_eta * q[2]))
}

# El intervalo xlogit no está definido con proporciones 0 o 1. La suma de
# ponderadores puede dar 1 +/- 1e-16 según la plataforma, y entonces el
# intervalo sale NaN o [1, 1] por azar: se deja siempre en NaN.
desuc_svy_ic_degenerado <- function(tab) {
  if ("prop_low" %in% names(tab)) {
    extremo <- tab$prop < 1e-12 | tab$prop > 1 - 1e-12
    extremo <- extremo & !is.na(extremo)
    tab$prop_low[extremo] <- NaN
    tab$prop_upp[extremo] <- NaN
  }
  tab
}

desuc_svy_q <- function(dsg, level) {
  a <- (1 - level) / 2
  stats::qt(c(a, 1 - a), df = survey::degf(dsg))
}

# Grados de libertad y número de UPM de las filas de un dominio, como
# survey::degf() sobre el subconjunto.
desuc_svy_gl_upm <- function(dsg, filas) {
  filas <- filas[is.finite(dsg$prob[filas])]
  upm <- length(unique(dsg$cluster[filas, 1]))
  c(gl = upm - length(unique(dsg$strata[filas, 1])), n_upm = upm)
}

# Efecto de diseño contra una muestra aleatoria simple con reemplazo
# (survey::svymean(deff = "replace")). `var_pob` es la varianza ponderada con
# denominador sum(w) y `n` los casos con peso del dominio.
desuc_svy_deff <- function(se, var_pob, n) {
  out <- se^2 / (var_pob / (n - 1))
  out[!is.finite(out) | n < 2 | var_pob < 1e-15] <- NA_real_
  out
}

# Variable categórica: una fila por segmento x categoría.
desuc_svy_tab_categorica <- function(
  dsg,
  seg_col,
  .var,
  vartype,
  level,
  casos_se = TRUE,
  deff = FALSE
) {
  vartype <- desuc_svy_vartype(vartype)
  datos <- dsg[["variables"]]
  x <- datos[[.var]]
  sg <- desuc_svy_segmentos(datos[[seg_col]])
  x_i <- as.integer(x)
  K <- nlevels(x)
  S <- sg$n
  n <- length(x_i)
  prob <- dsg$prob
  pw <- 1 / prob

  casos_unwt <- tabulate((sg$i - 1L) * K + x_i, nbins = S * K)
  casos <- numeric(S * K)
  prop <- numeric(S * K)
  z_tot <- matrix(0, n, if (casos_se) S * K else 0L)
  z_prop <- matrix(0, n, S * K)
  n_dom <- numeric(S)
  gl_upm <- matrix(0L, S, 2)

  for (d in seq_len(S)) {
    filas <- which(sg$i == d)
    if (length(filas) == 0) {
      next
    }
    cols <- (d - 1L) * K + seq_len(K)
    if (deff) {
      n_dom[d] <- sum(is.finite(prob[filas]))
      gl_upm[d, ] <- desuc_svy_gl_upm(dsg, filas)
    }
    ind <- outer(x_i[filas], seq_len(K), "==") * 1
    # svytotal: colSums(x / prob)
    tot <- ind / prob[filas]
    casos[cols] <- colSums(tot)
    if (casos_se) {
      z_tot[filas, cols] <- tot
    }
    # svymean sobre el dominio: colSums(x * pweights / psum)
    psum <- sum(pw[filas])
    if (psum > 0) {
      media <- colSums(ind * pw[filas] / psum)
      prop[cols] <- media
      z_prop[filas, cols] <- sweep(ind, 2, media) * pw[filas] / psum
    }
  }

  se_casos <- desuc_svy_se(dsg, z_tot)
  prop_se <- desuc_svy_se(dsg, z_prop)
  q <- desuc_svy_q(dsg, level)

  tab <- list()
  tab[[seg_col]] <- desuc_svy_factor(
    rep(sg$codigos, each = K),
    datos[[seg_col]]
  )
  tab[[.var]] <- desuc_svy_factor(rep(seq_len(K), times = S), x)
  tab$casos_unwt <- casos_unwt
  tab$casos <- casos
  if (casos_se) {
    tab$casos_se <- se_casos
  }
  tab$prop <- prop
  tab <- c(
    tab,
    desuc_svy_vartype_cols(
      "prop",
      prop,
      prop_se,
      vartype,
      q,
      transform = desuc_svy_ci_xlogit
    )
  )
  if (deff) {
    tab$deff <- desuc_svy_deff(prop_se, prop * (1 - prop), rep(n_dom, each = K))
    tab$gl <- rep(as.integer(gl_upm[, 1]), each = K)
    tab$n_upm <- rep(as.integer(gl_upm[, 2]), each = K)
  }
  tibble::as_tibble(tab)
}

# Variable numérica: una fila por segmento con la media de los válidos.
desuc_svy_tab_media <- function(
  dsg,
  seg_col,
  vartype,
  level,
  casos_se = TRUE,
  deff = FALSE
) {
  vartype <- desuc_svy_vartype(vartype)
  datos <- dsg[["variables"]]
  sg <- desuc_svy_segmentos(datos[[seg_col]])
  valido <- datos[[".desuc_is_valid"]]
  y <- datos[[".desuc_val"]]
  S <- sg$n
  n <- length(y)
  prob <- dsg$prob
  pw <- 1 / prob

  casos_unwt <- tabulate(sg$i, nbins = S)
  casos <- numeric(S)
  casos_val <- numeric(S)
  media <- numeric(S)
  z <- matrix(0, n, 3 * S)
  n_dom <- numeric(S)
  var_pob <- numeric(S)
  gl_upm <- matrix(0L, S, 2)

  for (d in seq_len(S)) {
    filas <- which(sg$i == d)
    if (length(filas) == 0) {
      next
    }
    tot <- 1 / prob[filas]
    casos[d] <- sum(tot)
    z[filas, d] <- tot
    tot_val <- valido[filas] / prob[filas]
    casos_val[d] <- sum(tot_val)
    z[filas, S + d] <- tot_val
    # svymean(na.rm = TRUE): solo las filas válidas del dominio.
    fv <- filas[valido[filas]]
    psum <- sum(pw[fv])
    if (length(fv) > 0 && psum > 0) {
      m <- sum(y[fv] * pw[fv] / psum)
      media[d] <- m
      z[fv, 2 * S + d] <- (y[fv] - m) * pw[fv] / psum
      if (deff) {
        n_dom[d] <- sum(is.finite(prob[fv]))
        var_pob[d] <- sum((y[fv] - m)^2 * pw[fv]) / psum
        gl_upm[d, ] <- desuc_svy_gl_upm(dsg, fv)
      }
    }
  }

  # Sin casos_se solo se necesita el error de la media.
  se <- if (casos_se) {
    desuc_svy_se(dsg, z)
  } else {
    c(
      rep(NA_real_, 2 * S),
      desuc_svy_se(dsg, z[, 2 * S + seq_len(S), drop = FALSE])
    )
  }
  q <- desuc_svy_q(dsg, level)

  tab <- list()
  tab[[seg_col]] <- desuc_svy_factor(sg$codigos, datos[[seg_col]])
  tab$casos_unwt <- casos_unwt
  tab$casos <- casos
  if (casos_se) {
    tab$casos_se <- se[seq_len(S)]
  }
  tab$casos_val <- casos_val
  if (casos_se) {
    tab$casos_val_se <- se[S + seq_len(S)]
  }
  tab$mean <- media
  tab <- c(
    tab,
    desuc_svy_vartype_cols("mean", media, se[2 * S + seq_len(S)], vartype, q)
  )
  if (deff) {
    tab$deff <- desuc_svy_deff(se[2 * S + seq_len(S)], var_pob, n_dom)
    tab$gl <- as.integer(gl_upm[, 1])
    tab$n_upm <- as.integer(gl_upm[, 2])
  }
  tibble::as_tibble(tab)
}
