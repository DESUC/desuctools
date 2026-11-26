## Indicadores comunales calculados desde microdatos ----
##
## Genera los archivos de data-raw/comunas_indicadores/derivados/, que se
## versionan. Los microdatos NO se versionan: se leen desde la Biblioteca de
## bases de datos DESUC, cuya ruta se indica con la variable de entorno
## DESUC_BIBLIOTECA (carpeta "Bases de datos"). Ver FUENTES.md.
##
## Uso (desde la raíz del paquete, con locale UTF-8):
##   DESUC_BIBLIOTECA="/ruta/a/Bases de datos" Rscript data-raw/comunas_indicadores/derivar_microdatos.R
##
## Estimación directa con diseño muestral complejo (paquete survey):
## - n: número de unidades (hogares o personas) sin ponderar en la comuna.
## - error_estandar: error estándar de diseño (linealización).
## - li, ls: intervalo t al 95 % con los grados de libertad del diseño
##   completo; en proporciones se trunca a [0, 1].
## - Regla de precisión (MODERNIZATION_BRIEF.md, Q-SAE6): no se publica la
##   estimación si n < 30 o si el coeficiente de variación supera 30 %.
##   Las comunas sin dato no tienen fila.

options(survey.lonely.psu = "adjust")

biblioteca <- Sys.getenv("DESUC_BIBLIOTECA")
if (!nzchar(biblioteca) || !dir.exists(biblioteca)) {
  stop("Definir DESUC_BIBLIOTECA con la ruta a la carpeta 'Bases de datos'.", call. = FALSE)
}
ruta <- function(...) {
  f <- file.path(biblioteca, ...)
  if (!file.exists(f) || file.size(f) == 0) stop("Falta o está vacío: ", f, call. = FALSE)
  f
}
dir_out <- file.path("data-raw", "comunas_indicadores", "derivados")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# Estimación directa por comuna de una variable (proporción 0/1 o media).
estimar_comunas <- function(dsg, var, comuna, proporcion = TRUE) {
  f_var <- stats::as.formula(paste0("~", var))
  f_com <- stats::as.formula(paste0("~", comuna))
  est <- survey::svyby(f_var, f_com, dsg, survey::svymean,
                       na.rm = TRUE, keep.var = TRUE, drop.empty.groups = TRUE)
  datos <- dsg$variables
  n <- tapply(!is.na(datos[[var]]), datos[[comuna]], sum)
  gl <- survey::degf(dsg)
  out <- data.frame(
    comuna18 = as.integer(as.character(est[[comuna]])),
    valor = unname(est[[var]]),
    error_estandar = unname(survey::SE(est)),
    stringsAsFactors = FALSE
  )
  out$n <- as.integer(n[as.character(out$comuna18)])
  q <- stats::qt(0.975, df = gl)
  out$li <- out$valor - q * out$error_estandar
  out$ls <- out$valor + q * out$error_estandar
  if (proporcion) {
    out$li <- pmax(out$li, 0)
    out$ls <- pmin(out$ls, 1)
  }
  cv <- ifelse(out$valor > 0, out$error_estandar / out$valor, 0)
  out[out$n >= 30 & cv <= 0.30, , drop = FALSE]
}

## Casen 2024 ----
message("Casen 2024...")
e <- new.env()
load(ruta("Casen", "Casen 2024", "Bases de datos", "casen_2024.RData"), envir = e)
casen <- as.data.frame(haven::zap_labels(e$casen_2024[, c(
  "folio", "id_persona", "pco1", "educc", "varstrat", "varunit", "expr",
  "ind_hacina", "hh_d_servbas_2015", "hh_d_entorno_2015", "allega_int", "dau"
)]))
rm(e)
e <- new.env()
load(ruta("Casen", "Casen 2024", "Bases de datos", "casen_2024_provincia_comuna.RData"), envir = e)
geo <- as.data.frame(haven::zap_labels(e$casen_2024_provincia_comuna[, c("folio", "id_persona", "expc", "comuna")]))
rm(e)
casen <- merge(casen, geo, by = c("folio", "id_persona"), all.x = TRUE, sort = FALSE)
stopifnot(!anyNA(casen$comuna), !anyNA(casen$expc))

# Hogar con algún integrante (sin servicio doméstico puertas adentro, pco1 = 15)
# con educación superior completa (educc = 6).
sup <- tapply(casen$educc == 6 & casen$pco1 != 15, casen$folio, any, na.rm = TRUE)
hog <- casen[casen$pco1 == 1, ]
stopifnot(!anyDuplicated(hog$folio))
hog$educ_sup_com <- as.numeric(sup[as.character(hog$folio)])
# Hacinamiento: 2,5 o más personas por dormitorio (ind_hacina 2 a 4), la
# misma definición de la tabla de Vivienda del MDSF; -88 (no sabe) queda NA.
hog$hacinamiento <- ifelse(hog$ind_hacina < 0, NA, as.numeric(hog$ind_hacina >= 2))
hog$allegamiento_int <- hog$allega_int
hog$carente_ser_bas <- hog$hh_d_servbas_2015
hog$carente_entorno <- hog$hh_d_entorno_2015
hog$decil <- hog$dau

dsg <- survey::svydesign(ids = ~varunit, strata = ~varstrat, weights = ~expc,
                         nest = TRUE, data = hog)
casen_ind <- c(educ_sup_com = TRUE, hacinamiento = TRUE, allegamiento_int = TRUE,
               carente_ser_bas = TRUE, carente_entorno = TRUE, decil = FALSE)
casen_2024 <- do.call(rbind, lapply(names(casen_ind), function(v) {
  r <- estimar_comunas(dsg, v, "comuna", proporcion = casen_ind[[v]])
  r$indicador <- v
  r
}))
casen_2024$anio <- 2024L
casen_2024$fuente <- "Casen"
casen_2024$metodo <- "directa"
casen_2024$cobertura <- "total"
utils::write.csv(casen_2024, file.path(dir_out, "casen_2024_directa.csv"), row.names = FALSE)

# Validación nacional (factor regional expr, como publica el MDSF).
dsg_n <- survey::svydesign(ids = ~varunit, strata = ~varstrat, weights = ~expr,
                           nest = TRUE, data = hog)
nac <- do.call(rbind, lapply(names(casen_ind), function(v) {
  m <- survey::svymean(stats::as.formula(paste0("~", v)), dsg_n, na.rm = TRUE)
  data.frame(indicador = v, valor = unname(stats::coef(m)), error_estandar = unname(survey::SE(m)))
}))
utils::write.csv(nac, file.path(dir_out, "casen_2024_nacional.csv"), row.names = FALSE)
rm(casen, geo, hog, dsg, dsg_n)

## ENUSC 2023 y 2025 ----
enusc_estimar <- function(datos, var_comuna, anio) {
  datos <- as.data.frame(haven::zap_labels(datos))
  datos <- datos[!is.na(datos$Fact_Hog_Com) & datos$Fact_Hog_Com > 0, ]
  datos$comuna18 <- as.integer(datos[[var_comuna]])
  stopifnot(!anyNA(datos$comuna18))
  dsg <- survey::svydesign(ids = ~Conglomerado, strata = ~VarStrat, weights = ~Fact_Hog_Com,
                           nest = TRUE, data = datos)
  ind <- c(victimizacion_hogar_dv = "VH_DV", victimizacion_hogar_dc = "VH_DC")
  out <- do.call(rbind, lapply(names(ind), function(nm) {
    r <- estimar_comunas(dsg, ind[[nm]], "comuna18")
    r$indicador <- nm
    r
  }))
  out$anio <- as.integer(anio)
  out$fuente <- "ENUSC"
  out$metodo <- "directa"
  out$cobertura <- "urbana"
  out
}
message("ENUSC 2023...")
enusc_2023 <- enusc_estimar(
  haven::read_sav(ruta("ENUSC", "ENUSC 2023", "base-usuario-20-enusc-2023.sav"),
                  col_select = c(enc_rpc, Fact_Hog_Com, VarStrat, Conglomerado, VH_DV, VH_DC)),
  "enc_rpc", 2023
)
message("ENUSC 2025...")
enusc_2025 <- enusc_estimar(
  readRDS(ruta("ENUSC", "ENUSC 2025", "base-de-datos---enusc-2025.rds"))[
    , c("enc_rpc", "Fact_Hog_Com", "VarStrat", "Conglomerado", "VH_DV", "VH_DC")],
  "enc_rpc", 2025
)
utils::write.csv(rbind(enusc_2023, enusc_2025), file.path(dir_out, "enusc_directa.csv"), row.names = FALSE)

## Censo 2017: inmigrantes internacionales ----
message("Censo 2017...")
p <- readRDS(ruta("Censo", "Censo 2017", "Censo2017_Microdatos_CSV", "Microdato_Censo2017-Personas.rds"))
# Residentes habituales (P10 1-3: esta vivienda, otra vivienda, otra comuna),
# igual que la cifra oficial de 746.465 inmigrantes. P12 3 a 8: nació en otro
# país (Perú, Argentina, Bolivia, Ecuador, Colombia, otro).
p <- data.frame(comuna18 = as.integer(p[["comuna18"]]), p10 = as.integer(p[["P10"]]), p12 = as.integer(p[["P12"]]))
p <- p[p$p10 %in% 1:3, ]
censo_2017 <- data.frame(
  comuna18 = sort(unique(p$comuna18))
)
censo_2017$n <- as.integer(tabulate(match(p$comuna18, censo_2017$comuna18), nrow(censo_2017)))
inm <- tapply(p$p12 %in% 3:8, p$comuna18, sum)
censo_2017$inmigrantes <- as.integer(inm[as.character(censo_2017$comuna18)])
utils::write.csv(censo_2017, file.path(dir_out, "censo_2017_inmigrantes.csv"), row.names = FALSE)

message("Listo: ", dir_out)
