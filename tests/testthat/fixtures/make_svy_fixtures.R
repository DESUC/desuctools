## Fixtures de diseño complejo y línea base srvyr (Fase 3) ----
##
## Genera, desde la raíz del paquete y con la versión que usa srvyr
## (Fase 1/6, antes del corte srvyr -> survey):
## - tests/testthat/fixtures/svy_datos.rds: datos de los 3 diseños.
## - tests/testthat/fixtures/svy_baseline_srvyr.rds: salida de
##   svy_tabla_vars_segmentos() con srvyr para cada caso de svy_casos().
##
## Uso: Rscript tests/testthat/fixtures/make_svy_fixtures.R
## No volver a generar la línea base después del corte: es el oráculo.

pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-svy_fixtures.R")

set.seed(20261127)

gen_datos <- function(n_estratos, psu_por_estrato, n_por_psu) {
  filas <- list()
  for (h in seq_len(n_estratos)) {
    for (j in seq_len(psu_por_estrato[h])) {
      m <- n_por_psu[(h + j) %% length(n_por_psu) + 1]
      filas[[length(filas) + 1]] <- data.frame(
        estrato = h,
        psu = h * 100 + j,
        peso = round(stats::runif(m, 20, 300), 2) * (1 + h / 5)
      )
    }
  }
  d <- do.call(rbind, filas)
  n <- nrow(d)
  efecto <- stats::rnorm(length(unique(d$psu)))[match(d$psu, unique(d$psu))]
  d$sexo <- factor(
    sample(c("Hombre", "Mujer"), n, TRUE),
    levels = c("Hombre", "Mujer")
  )
  # Segmento labelled con una etiqueta sin casos (zona 3 = "Rural extrema").
  d$zona <- haven::labelled(
    sample(1:2, n, TRUE, prob = c(0.7, 0.3)),
    labels = c("Urbana" = 1, "Rural" = 2, "Rural extrema" = 3),
    label = "Zona"
  )
  # Segmento con NA.
  d$gse <- factor(
    sample(
      c("ABC1", "C2", "C3", "D", NA),
      n,
      TRUE,
      prob = c(0.1, 0.2, 0.3, 0.3, 0.1)
    ),
    levels = c("ABC1", "C2", "C3", "D", "E")
  )
  # Factor con nivel sin casos.
  d$p_fct <- factor(
    ifelse(efecto + stats::rnorm(n) > 0, "Sí", "No"),
    levels = c("Sí", "No", "No aplica")
  )
  # Labelled con NS/NR (9) y NA.
  p <- sample(c(1:3, 9, NA), n, TRUE, prob = c(0.4, 0.3, 0.2, 0.07, 0.03))
  d$p_lab <- haven::labelled(
    p,
    labels = c("Mucho" = 1, "Algo" = 2, "Nada" = 3, "NS/NR" = 9),
    label = "Confianza"
  )
  # Character con NA.
  d$p_chr <- sample(
    c("A favor", "En contra", NA),
    n,
    TRUE,
    prob = c(0.5, 0.45, 0.05)
  )
  # Categoría muy poco frecuente (prop cercana a 0 en algunos segmentos).
  d$p_raro <- factor(ifelse(stats::runif(n) < 0.02, "Raro", "Común"))
  # Numérica continua, con NA y código 99.
  d$p_num <- round(30 + 10 * efecto + stats::rnorm(n, 0, 12))
  d$p_num_na <- d$p_num
  d$p_num_na[sample(n, round(n * 0.05))] <- NA
  d$p_num_na[sample(n, round(n * 0.05))] <- 99
  # Sin respuestas válidas en un segmento completo (Mujer).
  d$p_num_seg <- ifelse(d$sexo == "Mujer", NA, d$p_num)
  d$p_lab_seg <- haven::labelled(
    ifelse(d$sexo == "Mujer", 9, sample(1:2, n, TRUE)),
    labels = c("Sí" = 1, "No" = 2, "NS/NR" = 9)
  )
  d$N <- 4000 + 500 * d$estrato
  d
}

datos <- list(
  estrat_conglom = gen_datos(6, c(4, 5, 3, 6, 4, 5), c(8, 12, 15, 10)),
  estrat_fpc = gen_datos(4, c(6, 6, 5, 7), c(10, 14)),
  ponderado_simple = gen_datos(1, 1, 400)
)
saveRDS(datos, "tests/testthat/fixtures/svy_datos.rds", version = 3)

disenos <- svy_disenos(datos)
casos <- svy_casos()

baseline <- lapply(names(disenos), function(nd) {
  lapply(casos, function(cs) svy_correr_caso(disenos[[nd]], cs))
})
names(baseline) <- names(disenos)
saveRDS(baseline, "tests/testthat/fixtures/svy_baseline_srvyr.rds", version = 3)
cat("Casos:", length(casos), "x", length(disenos), "diseños\n")
