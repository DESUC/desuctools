# Benchmarks sintéticos de la línea base (Q-BENCH: datos sintéticos de tamaño DESUC).
# Uso: Rscript bench.R <ruta_paquete> <salida.csv>
# Sin datos reales: todo se genera con set.seed(2026).
args <- commandArgs(TRUE)
suppressMessages(pkgload::load_all(args[1], quiet = TRUE))
set.seed(2026)

n <- 2000
n_vars_df <- 100
n_vars_svy <- 20
lab <- c(
  "Muy de acuerdo" = 1,
  "De acuerdo" = 2,
  "Ni de acuerdo ni en desacuerdo" = 3,
  "En desacuerdo" = 4,
  "Muy en desacuerdo" = 5,
  "NS/NR" = 9
)
df <- data.frame(
  seg = factor(sample(paste0("s", 1:5), n, TRUE)),
  w = runif(n, 0.5, 2)
)
for (i in seq_len(n_vars_df)) {
  df[[sprintf("p%03d", i)]] <- haven::labelled(
    sample(c(1:5, 9), n, TRUE),
    lab,
    label = paste("Pregunta", i)
  )
}
dsg <- survey::svydesign(
  ids = ~1,
  weights = ~w,
  data = df[, c("seg", "w", sprintf("p%03d", seq_len(n_vars_svy)))]
)

n_big <- 1e5
edu <- sample(c(1:10, 99), n_big, TRUE)
ocu <- sample(c(1:10, 99), n_big, TRUE)
ing <- sample(c(1:7, 99), n_big, TRUE)
v_lab <- haven::labelled(sample(1:5, n_big, TRUE), lab[1:5])
ls_rec <- list("1-Acuerdo" = 1:2, "2-Neutro" = 3, "3-Desacuerdo" = 4:5)
rut <- sample(5e6:2.5e7, n_big, TRUE) # números sintéticos, no RUT reales
fecha <- as.Date("2026-01-01")

n_resp <- 1000
n_preg <- 40
alch <- list(
  data = lapply(seq_len(n_resp), function(r) {
    list(
      id = as.character(r),
      status = "Complete",
      survey_data = setNames(
        lapply(seq_len(n_preg), function(q) {
          list(
            id = q,
            type = "RADIO",
            question = paste0("<b>Pregunta</b>&nbsp;", q),
            answer = sample(c("Sí", "No", "NS"), 1)
          )
        }),
        as.character(seq_len(n_preg))
      )
    )
  })
)

cases <- list(
  tabla_df_100v_5seg = quote(tabla_vars_segmentos(
    df,
    .vars = dplyr::starts_with("p"),
    .segmentos = seg,
    .wt = w,
    miss = 9
  )),
  tabla_svy_20v_5seg = quote(svy_tabla_vars_segmentos(
    dsg,
    .vars = dplyr::starts_with("p"),
    .segmentos = seg,
    miss = 9
  )),
  rec_nse_aim2023_1e5 = quote(rec_nse_aim2023(edu, ocu, ing)),
  rec_labelled_1e5 = quote(rec_labelled(v_lab, ls_rec)),
  edad_rut_1e5 = quote(edad_rut(rut, fecha)),
  alch_create_df_1000x40 = quote(alch_create_df(alch))
)
res <- do.call(
  rbind,
  lapply(names(cases), function(nm) {
    iters <- if (nm %in% c("alch_create_df_1000x40", "tabla_svy_20v_5seg")) {
      1
    } else {
      3
    }
    t <- tryCatch(
      vapply(
        seq_len(iters),
        function(i) {
          system.time(suppressWarnings(eval(cases[[nm]])))[["elapsed"]]
        },
        0
      ),
      error = function(e) {
        message(nm, ": ", conditionMessage(e))
        NA_real_
      }
    )
    data.frame(
      caso = nm,
      iteraciones = iters,
      mediana_s = stats::median(t),
      min_s = min(t)
    )
  })
)
print(res, row.names = FALSE)
utils::write.csv(res, args[2], row.names = FALSE)
