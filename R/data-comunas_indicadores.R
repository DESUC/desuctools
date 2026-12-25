#' @title Indicadores comunales en el tiempo (Casen, ENUSC y Censo)
#'
#' @description
#'
#' Indicadores por comuna y año en formato largo: una fila por comuna, año,
#' fuente e indicador. Sirven para caracterizar comunas en diseños muestrales y
#' análisis. Se complementa con [regiones_y_comunas] (información
#' administrativa) a través de `comuna18`.
#'
#' @format Un tibble con 11 variables:
#'
#' - `comuna18`: código único territorial de la comuna (CUT 2018, después de la
#'   creación de la región de Ñuble). Une con `regiones_y_comunas$comuna18`.
#' - `anio`: año de la medición.
#' - `fuente`: `"Casen"`, `"ENUSC"` o `"Censo"`.
#' - `indicador`: nombre del indicador (ver abajo).
#' - `valor`: proporción (entre 0 y 1) o, en `decil`, promedio.
#' - `metodo`: `"directa"` (estimación directa con diseño muestral complejo),
#'   `"sae"` (estimación para áreas pequeñas que combina la estimación directa y
#'   el modelo, Fay-Herriot), `"sae_sintetica"` (solo el modelo: la comuna no
#'   está en la muestra o no cumple los criterios de inclusión) o `"censo"`
#'   (conteo). No conviene comparar valores de métodos distintos.
#' - `cobertura`: `"total"` o `"urbana"` (ENUSC solo encuesta zonas urbanas).
#' - `n`: unidades sin ponderar (hogares) en estimaciones directas; población
#'   residente habitual en el Censo; `NA` en SAE.
#' - `error_estandar`: error estándar de diseño en estimaciones directas.
#' - `li`, `ls`: límites del intervalo de confianza al 95 \% (publicados por el
#'   MDSF en SAE; intervalo t con los grados de libertad del diseño en
#'   estimaciones directas, truncado a \[0, 1\] en proporciones).
#'
#' @details
#'
#' **Estimaciones directas (Casen y ENUSC).** Se publican solo si la comuna
#' tiene al menos 30 hogares en la muestra y el coeficiente de variación es de
#' 30 \% o menos. Una comuna sin dato para un indicador y año no tiene fila.
#'
#' **Casen 2024, estimación directa por hogares** (jefatura de hogar, factor
#' comunal `expc`, diseño `varunit` y `varstrat`):
#'
#' - `educ_sup_com`: proporción de hogares con al menos un integrante (sin
#'   contar servicio doméstico puertas adentro) con educación superior
#'   completa (`educc = 6`).
#' - `hacinamiento`: proporción de hogares con 2,5 o más personas por
#'   dormitorio (`ind_hacina` 2 a 4).
#' - `allegamiento_int`: proporción de hogares con allegamiento interno
#'   (`allega_int`).
#' - `carente_ser_bas`: proporción de hogares carentes en servicios básicos,
#'   pobreza multidimensional metodología 2015 (`hh_d_servbas_2015`).
#' - `carente_entorno`: proporción de hogares carentes en entorno, metodología
#'   2015 (`hh_d_entorno_2015`).
#' - `decil`: promedio del decil autónomo nacional de los hogares (`dau`).
#'
#' **Casen, estimaciones SAE del Ministerio de Desarrollo Social y Familia**
#' (porcentaje de personas):
#'
#' - `pobreza_ingresos`, `pobreza_multidimensional`: 2022.
#' - `pobreza_ingresos_met2024`, `pobreza_multidimensional_met2024`: 2024, con
#'   las metodologías actualizadas en 2024; no son comparables con 2022.
#'
#' **ENUSC, estimación directa por hogares** (factor `Fact_Hog_Com`, diseño
#' `Conglomerado` y `VarStrat`), 2023 y 2025, solo comunas de la muestra:
#'
#' - `victimizacion_hogar_dv`: proporción de hogares victimizados por delitos
#'   violentos (`VH_DV`).
#' - `victimizacion_hogar_dc`: proporción de hogares victimizados por delitos
#'   consultados (`VH_DC`).
#'
#' **Censo:**
#'
#' - `inmigrantes`: proporción de residentes habituales nacidos fuera de Chile.
#'   2017: microdatos (P10 = 1 a 3, P12 = 3 a 8; total nacional 746.465).
#'   2024: tabulados D4 y D1 del INE; el INE no publica la cifra (`*`) de 34
#'   comunas pequeñas, que quedan sin fila.
#'
#' Pendiente: estimaciones directas Casen 2017 y 2022 y SAE 2017.
#'
#' Los scripts que construyen la tabla están en `data-raw/comunas_indicadores.R`
#' y `data-raw/comunas_indicadores/` del repositorio, con las fuentes en
#' `FUENTES.md`.
#'
#' @source
#' - Ministerio de Desarrollo Social y Familia, Observatorio Social: Encuesta
#'   Casen 2024 y estimaciones comunales SAE 2022 y 2024
#'   <https://observatorio.ministeriodesarrollosocial.gob.cl/>.
#' - INE: Encuesta Nacional Urbana de Seguridad Ciudadana 2023 y 2025; Censo de
#'   Población y Vivienda 2017 y 2024 <https://www.ine.gob.cl/>.
#'
#' @examples
#' # Pobreza multidimensional 2024 de las comunas de la Región de Valparaíso
#' subset(
#'   comunas_indicadores,
#'   indicador == "pobreza_multidimensional_met2024" &
#'     comuna18 %/% 1000 == 5
#' )

"comunas_indicadores"
