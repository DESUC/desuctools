## Construye el dataset `comunas_indicadores` ----
##
## Indicadores comunales en formato largo (una fila por comuna x año x
## fuente x indicador), desde:
## - data-raw/comunas_indicadores/tabulados/: tabulados oficiales (SAE del
##   MDSF y Censo 2024 del INE), versionados.
## - data-raw/comunas_indicadores/derivados/: estimaciones desde microdatos,
##   generadas por data-raw/comunas_indicadores/derivar_microdatos.R.
##
## No requiere red ni microdatos. Uso, desde la raíz del paquete:
##   Rscript data-raw/comunas_indicadores.R
##
## Para agregar un año: agregar el archivo a tabulados/ (o regenerar
## derivados/) y una fila en `fuentes_sae` o el bloque correspondiente.
## Las fuentes y fechas están en data-raw/comunas_indicadores/FUENTES.md.

dir_tab <- file.path("data-raw", "comunas_indicadores", "tabulados")
dir_der <- file.path("data-raw", "comunas_indicadores", "derivados")

columnas <- c("comuna18", "anio", "fuente", "indicador", "valor", "metodo",
              "cobertura", "n", "error_estandar", "li", "ls")

completar <- function(d) {
  for (v in setdiff(columnas, names(d))) d[[v]] <- NA
  d[, columnas]
}

## SAE del MDSF (Casen) ----
# Planillas con encabezado en la fila 3: Código, Región, Nombre comuna,
# población, personas en pobreza, porcentaje, límite inferior, límite
# superior, presencia en la muestra Casen, tipo de estimación SAE.
fuentes_sae <- data.frame(
  archivo = c("Estimaciones_Tasa_Pobreza_Ingresos_Comunas_2022.xlsx",
              "Estimaciones_Indice_Pobreza_Multidimensional_Comunas_2022.xlsx",
              "sae_ingresos_2024.xlsx",
              "sae_multidimensional_2024.xlsx"),
  anio = c(2022L, 2022L, 2024L, 2024L),
  # En 2024 el MDSF actualizó ambas metodologías; no son comparables con 2022.
  indicador = c("pobreza_ingresos", "pobreza_multidimensional",
                "pobreza_ingresos_met2024", "pobreza_multidimensional_met2024"),
  stringsAsFactors = FALSE
)

leer_sae <- function(archivo, anio, indicador) {
  d <- suppressMessages(readxl::read_excel(file.path(dir_tab, archivo), col_names = FALSE))
  d <- as.data.frame(d)
  d <- d[which(grepl("^[0-9]+$", d[[1]])), ]
  tipo <- tolower(as.character(d[[10]]))
  data.frame(
    comuna18 = as.integer(d[[1]]),
    anio = anio,
    fuente = "Casen",
    indicador = indicador,
    valor = as.numeric(d[[6]]),
    # Comunas sin muestra Casen o que no cumplen los criterios de inclusión
    # reciben la estimación sintética del modelo.
    # Tipo "Sintética": solo el modelo; "Directa y Sintética (Fay-Herriot)": combina ambas.
    metodo = ifelse(trimws(tipo) == "sintética", "sae_sintetica", "sae"),
    cobertura = "total",
    li = as.numeric(d[[7]]),
    ls = as.numeric(d[[8]]),
    stringsAsFactors = FALSE
  )
}
sae <- do.call(rbind, Map(leer_sae, fuentes_sae$archivo, fuentes_sae$anio, fuentes_sae$indicador))

## Casen 2024: estimación directa ----
casen_directa <- utils::read.csv(file.path(dir_der, "casen_2024_directa.csv"), stringsAsFactors = FALSE)

## ENUSC 2023 y 2025: estimación directa ----
enusc <- utils::read.csv(file.path(dir_der, "enusc_directa.csv"), stringsAsFactors = FALSE)

## Censo: inmigrantes internacionales (% de residentes habituales) ----
c17 <- utils::read.csv(file.path(dir_der, "censo_2017_inmigrantes.csv"))
censo_2017 <- data.frame(
  comuna18 = c17$comuna18, anio = 2017L, fuente = "Censo", indicador = "inmigrantes",
  valor = c17$inmigrantes / c17$n, metodo = "censo", cobertura = "total", n = c17$n
)

d4 <- as.data.frame(suppressMessages(readxl::read_excel(
  file.path(dir_tab, "D4_Inmigracion-Internacional.xlsx"), sheet = "4", col_names = FALSE)))
d4 <- d4[which(grepl("^[0-9]+$", d4[[5]]) & d4[[5]] != "0" & d4[[7]] %in% "Total nacidos fuera del país"), ]
# El INE publica "*" en 34 comunas con pocos casos (secreto estadístico): quedan sin fila.
d4 <- d4[grepl("^[0-9]+$", d4[[8]]), ]
d1 <- as.data.frame(suppressMessages(readxl::read_excel(
  file.path(dir_tab, "D1_Poblacion-censada-por-sexo-y-edad-en-grupos-quinquenales.xlsx"),
  sheet = "2", col_names = FALSE)))
d1 <- d1[which(grepl("^[0-9]+$", d1[[5]]) & d1[[5]] != "0"), ]
pob <- stats::setNames(as.numeric(d1[[7]]), d1[[5]])
censo_2024 <- data.frame(
  comuna18 = as.integer(d4[[5]]), anio = 2024L, fuente = "Censo", indicador = "inmigrantes",
  valor = as.numeric(d4[[8]]) / pob[d4[[5]]], metodo = "censo", cobertura = "total",
  n = as.integer(pob[d4[[5]]])
)
stopifnot(!anyNA(censo_2024$valor))

## Unir ----
comunas_indicadores <- rbind(
  completar(sae), completar(casen_directa), completar(enusc),
  completar(censo_2017), completar(censo_2024)
)
comunas_indicadores$n <- as.integer(comunas_indicadores$n)
comunas_indicadores <- comunas_indicadores[order(
  comunas_indicadores$fuente, comunas_indicadores$indicador,
  comunas_indicadores$anio, comunas_indicadores$comuna18), ]
rownames(comunas_indicadores) <- NULL
comunas_indicadores <- tibble::as_tibble(comunas_indicadores)

## Controles ----
regiones <- utils::read.csv2(file.path("data-raw", "regiones_y_comunas.csv"), encoding = "UTF-8")
claves <- paste(comunas_indicadores$comuna18, comunas_indicadores$anio,
                comunas_indicadores$fuente, comunas_indicadores$indicador)
stopifnot(
  !anyDuplicated(claves),
  all(comunas_indicadores$comuna18 %in% regiones$comuna18),
  !anyNA(comunas_indicadores$valor)
)

utils::write.csv(comunas_indicadores, file.path("data-raw", "comunas_indicadores.csv"),
                 row.names = FALSE, na = "")
usethis::use_data(comunas_indicadores, overwrite = TRUE, compress = "xz")
