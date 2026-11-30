# DELTA_CATALOG — desuctools

- **Fecha:** 2026-11-26
- **Fuente:** `legacy/desuctools`, commit `2de16a4`, más los cambios locales sin commit en `R/rec_nse_aim2023.R` y `.Rbuildignore`.
- **Autor:** agente `version-delta-analyst`. La sesión principal re-verificó las citas `NAMESPACE:122`, `R/fct_educacion.R:106`, `R/sg_get.R:69-70`, `R/tablas_survey.R:136` y `DESCRIPTION`.
- **Base:** R 4.6.2. Paquetes verificados con `packageVersion`:

  | Paquete | Versión | Paquete | Versión | Paquete | Versión |
  |---|---|---|---|---|---|
  | dplyr | 1.2.1 | srvyr | 1.3.1 | kableExtra | 1.4.1 |
  | httr2 | 1.3.0 | survey | 4.5 | janitor | 2.2.1 |
  | haven | 2.5.5 | testthat | 3.3.2 | forcats | 1.0.1 |
  | ggplot2 | 4.0.4 | rlang | 1.3.0 | lubridate | 1.9.5 |
  | purrr | 1.2.2 | labelled | 2.16.1 | stringr | 1.6.0 |
  | tidyr | 1.3.2 | tidyselect | 1.2.1 | tibble | 3.3.1 |
  | scales | 1.4.0 | knitr | 1.52 | rmarkdown | 2.32 |

  Todas coinciden con CRAN al 2026-11-26.
- **Objetivo:** el mismo stack, con las versiones vigentes. Los mínimos declarados en `DESCRIPTION` se ajustan a lo que el código usa. `srvyr` sale de Imports y se reemplaza por `survey` (`INTENT.md`).
- **Herramientas:** R no tiene un codemod oficial. El catálogo sale de ejecutar:
  - la suite completa con `options(lifecycle_verbosity = "warning")`, en UTF-8 y en `C`;
  - `rcmdcheck --no-manual --as-cran`;
  - sondas en una copia scratch.

  No se modificó ningún archivo del repositorio.

## Deltas

**Severidad:**
- **Bloquea:** `R CMD check` da ERROR.
- **Rompe:** el código falla en runtime o en instalaciones válidas según `DESCRIPTION`.
- **Advierte:** cambio silencioso o warning.
- **Cosmético:** no cambia el comportamiento.

| # | Delta | Severidad | Ubicación | Arreglo | API exportada |
|---|---|---|---|---|---|
| D01 | `importFrom(srvyr, survey_mean)` cuando `srvyr` pasa a Suggests: `R CMD check` da "Namespace dependency not required". | Bloquea | `NAMESPACE:122` (roxygen `R/tablas_survey.R:21`) | Borrar el `@importFrom srvyr`; usar `survey::` | no |
| D02 | Hay 8 llamadas `srvyr::`, más `group_by`/`summarise` despachados a métodos de srvyr. Fallan si srvyr no está instalado. | Rompe | `R/tablas_survey.R:65-76, 105-118, 261` | Reescribir con survey (ver el mapa abajo) | sí: contrato de columnas de `svy_tabla_vars_segmentos`, `tabla_vars_segmentos.tbl_svy` / `.survey.design2` y `svy_diff_sig` |
| D03 | Tests que crean diseños con `srvyr::as_survey_design` a nivel de archivo. | Rompe | `tests/testthat/test-tablas_survey.R:20, 302, 347` | `survey::svydesign(...)`; bloque `tbl_svy` con `skip_if_not_installed("srvyr")` | no |
| D04 | `tidyr::nest(.by =)` exige tidyr ≥ 1.3.0, pero se declara `>= 1.0.0`. | Rompe (instalaciones antiguas) | `R/tablas_survey.R:136`, `DESCRIPTION:45` | `tidyr (>= 1.3.0)` | no |
| D05 | `purrr::list_flatten`, `list_rbind` y `list_c` exigen purrr ≥ 1.0.0; no hay mínimo declarado. | Rompe (instalaciones antiguas) | `R/tablas_output.R:114-115, 511-512`; `R/tablas_survey.R:245-246`; `R/fct_case_when.R:45` | `purrr (>= 1.0.0)` | no |
| D06 | `dplyr::case_match()` está deprecado (soft) en dplyr 1.2.0. Ningún test lo cubre. | Advierte | `R/fct_educacion.R:106` | `dplyr::recode_values(x, 214 ~ 2L, 211:299 ~ 1L, default = 3L)` (equivalencia verificada, incluido NA → 3) y `dplyr (>= 1.2.0)`. Antes, un test con `c(211, 214, 216, 110, NA)` → `1, 2, 1, 3, 3` | sí (sin cambio de comportamiento) |
| D07 | `purrr::flatten()` está superseded; `modify_depth(.depth = 1, pluck)` es redundante. | Cosmético | `R/sg_get_data.R:75-76` | `purrr::map(df_data, "Subjects") \|> purrr::list_flatten()` (verificado). Antes, un test offline con mock | sí (`sg_get_data`) |
| D08 | Desde httr2 1.1.0, `req_throttle(rate = 2)` es un token bucket con `capacity = 120` cada 60 s: permite ráfagas de 120 requests. Antes era un límite estricto de 2/s. Cambio silencioso. | Advierte | `R/sg_get.R:69` | `req_throttle(capacity = 2, fill_time_s = 1)` y `httr2 (>= 1.1.0)` | sí (`sg_get`, `sg_get_data`) |
| D09 | Desde httr2 1.1.0, `req_retry(max_tries = 5)` ya no reintenta fallos de red de bajo nivel (`retry_on_failure = FALSE`). Cambio silencioso. | Advierte | `R/sg_get.R:70` | `retry_on_failure = TRUE` si se quiere el comportamiento previo | sí |
| D10 | `req_url_path(path = …)`: el argumento nombrado cae en `...`. Funciona. | Cosmético | `R/sg_get.R:63` | Pasar el path sin nombre | no |
| D11 | `resp_body_xml()` necesita xml2, que no está declarado. | Advierte (falla con `text/xml`) | `R/sg_get.R:100` | `xml2` en Suggests y `rlang::check_installed("xml2")` | sí |
| D12 | `httr2::local_mocked_responses` exige httr2 ≥ 1.0.0; no hay mínimo declarado. | Rompe (httr2 < 1.0) | `tests/testthat/test-alch_get_paginado.R`, `test-sg_get_estados.R` | `httr2 (>= 1.1.0)`, que también cubre D08 y D09 | no |
| D13 | `group_by(across(c(...)))` sin `.fns`. No emite warning en dplyr 1.2.1. | Cosmético | `R/graficos_output.R:136` | `group_by(pick(...))` | no |
| D14 | `summarise()` sin `.groups`: con facetas el resultado queda agrupado. | Cosmético | `R/graficos_output.R:137` | `.groups = "drop"` | no |
| D15 | Con `LANG=C` fallan 2 tests: `stop()` traduce á/é/ñ y el regex del test ya no hace match. | Advierte (harness) | `tests/testthat/test-alch_get_survey_contacts.R:24`, `tests/testthat/test-sg_date.R:35` | Patrones ASCII o `skip_if_not(l10n_info()$\`UTF-8\`)` | no |
| D16 | `janitor::make_clean_names` emite 13 warnings con `LANG=C`: la transliteración depende del locale. | Advierte | `R/varnames_to_label.R:61, 68` | Test con nombres acentuados en UTF-8 y en C; documentar que se requiere UTF-8 | sí (`varnames_to_label`) |
| D17 | `Depends: R (>= 4.2)`. El código solo necesita R ≥ 4.1; subir a R ≥ 4.4.0 cierra CVE-2024-27322. | Advierte (política) | `DESCRIPTION` | Decisión Q-RMIN del brief | no (afecta la instalación) |
| D18 | `rlang (>= 0.1.2)` es un mínimo obsoleto. | Cosmético | `DESCRIPTION:37` | `rlang (>= 1.1.0)` | no |
| D19 | Hay `haven_labelled` creados sin `vctrs_vctr`/`double`: `x[1:2]` y `c(x, x)` pierden las etiquetas. Preexistente. | Advierte | `R/rev_niveles.R:99-103`, `R/varnames_to_label.R:90` | `haven::labelled()` con test previo | sí |
| D20 | ggplot2 4.0.4: `gg_bar_3_niveles_stack` no emite warnings de lifecycle. | Sin delta | `R/graficos_output.R:91-171` | — | — |

## Harness de tests

- **UTF-8:**
  - 124 tests y 231 expectativas: 0 fallos, 0 errores, 0 warnings de lifecycle y 0 skips.
  - La suite no detecta D06, porque ningún test llama a `edu_fct_educacion_especial`.
- **`LANG=C`:** 2 errores (D15) y 13 warnings de janitor (D16).
- **testthat:** la edición 3 funciona con testthat 3.3.2. No se usa API deprecada (`context`, `expect_is`, `with_mock`), y `_snaps/` está vacío.
- **Riesgo preexistente: tests contra APIs reales.**
  - `test-sg_get.R` y `test-sg_get_data.R` llaman en vivo a SurveyToGo con las variables `SG_*`. Solo los protege `skip_if_offline()`.
  - Los tests de Alchemer también corren en vivo fuera de `R CMD check`.
  - `check-standard.yaml` no define secretos `SG_*`, así que es probable que esos tests fallen en CI. Confianza baja: no se ejecutó en CI.
- **Conclusión:** el harness corre sobre el stack objetivo. No hace falta migrar el framework de tests antes de empezar.

## Deltas transversales

1. **`srvyr` → `survey` (D01, D02, D03).** Es un corte coordinado: toca `NAMESPACE`, `R/tablas_survey.R`, `R/tablas_output.R` (ciclo S3), los tests y `DESCRIPTION`. `survey` pasa a Imports y `srvyr` a Suggests. El método `tabla_vars_segmentos.tbl_svy` sigue registrado sin srvyr, porque `tbl_svy` hereda de `survey.design2`.
2. **Mínimos de `DESCRIPTION`:**
   - `dplyr (>= 1.2.0)` si se adopta `recode_values`; si no, `>= 1.1.0`.
   - `tidyr (>= 1.3.0)`, `purrr (>= 1.0.0)`, `httr2 (>= 1.1.0)` y `rlang (>= 1.1.0)`.
   - `survey (>= 4.1)` o mayor.
   - `R`: según la decisión Q-RMIN.
3. **Locale.** El paquete asume una sesión UTF-8. Hay que fijar `LANG` en CI o hacer los tests independientes del locale.

## Resultado de `R CMD check`

`rcmdcheck(args = c("--no-manual", "--as-cran"))`, con R 4.6.2 aarch64-darwin en UTF-8. Duró 2 minutos.

- **Resultado: 0 errors, 0 warnings, 1 NOTE.**
- **La NOTE es de CRAN incoming:** URLs que redirigen o fallan, el Title sin title case y la versión de desarrollo. Ninguna es un delta de versión.
- **Después del cambio de srvyr:** si queda `importFrom(srvyr, …)` con srvyr en Suggests, check dará ERROR (D01).

## Mapa `srvyr` → `survey`

`dsg` es el diseño completo; `seg` es `.desuc_segmento`.

| Sitio | srvyr actual | Equivalente survey |
|---|---|---|
| `R/tablas_survey.R:65, 106` | `group_by(pick(...), .drop = FALSE)` | `svyby(..., by = ~seg, drop.empty.groups = FALSE)` o iterar por niveles. Las celdas vacías se rellenan a mano |
| `:67, 108` | `casos_unwt = srvyr::unweighted(n())` | `table()` de `seg` × `var` en formato largo e integer. En diseños por conglomerados, contar solo filas con `is.finite(dsg$prob)` |
| `:68, 109` | `casos = survey_total()`, de donde sale `casos_se` | `svyby(~var, ~seg, dsg, svytotal, drop.empty.groups = FALSE)` y pivotar a `casos` / `casos_se` |
| `:69-74` | `survey_prop(..., prop_method = "xlogit")` | Por nivel: `svyby(~I(var == nivel), ~seg, dsg, svyciprop, method = "xlogit", vartype = c("ci", "se"), level = level, df = survey::degf(dsg))` |
| `:110` | `casos_val = survey_total(.desuc_is_valid)`, de donde sale `casos_val_se` | `svyby(~.desuc_is_valid, ~seg, dsg, svytotal)` |
| `:111-116` | `mean = survey_mean(.desuc_val, ...)` | `svyby(~.desuc_val, ~seg, dsg, svymean, na.rm = TRUE)`; `SE()`; `confint(level = level, df = survey::degf(dsg))` |
| `:261` | `srvyr::as_survey_design(.df)` | Llamar a un implementador común que solo use `.df[["variables"]]` |
| `:21` | `@importFrom srvyr survey_mean` | Eliminar |

### Riesgos de equivalencia (escribir los tests antes del cambio)

**1. Grados de libertad de los IC. Es el riesgo más grave.**
srvyr usa una t con `degf` del diseño completo. `svyby(svyciprop)` usa el `degf` del subdominio, y `confint()` usa la normal. Sin `df = degf(dsg)` explícito, los IC cambian sin aviso. Ejemplo verificado (segmento `a`, categoría `Si`):

| Cálculo | IC |
|---|---|
| srvyr | [0,0794; 0,6962] |
| `svyciprop` por defecto | [0,0613; 0,7515] |
| `svyciprop` con `df = degf(dsg)` | [0,0794; 0,6962] |

Lo mismo se confirmó en un diseño por conglomerados (`apiclus1`).

**2. Celdas vacías.**
Hoy un segmento sin casos genera filas con:
- `casos_unwt = 0`, `casos = 0`, `casos_se = 0`;
- `prop = 0`, `prop_se = 0`, `prop_low` / `prop_upp` = NaN y `diff_sig = NA`;
- en la rama numérica, `mean = 0`.

`svyby` descarta esos grupos. Los tests (`test-tablas_survey.R:68, 80-88`) exigen los ceros con `expect_identical`.

**3. Nombres, orden y tipos de columnas.**
- Rama categórica: `casos_unwt, casos, casos_se, prop, prop_low, prop_upp, prop_se, diff_sig`.
- Rama numérica: `casos_unwt, casos, casos_se, casos_val, casos_val_se, mean, mean_low, mean_upp, mean_se`.
- `casos_se` y `casos_val_se` aparecen siempre, sin importar `vartype`.
- `casos_unwt` es integer.
- `pregunta_cat` y `segmento_cat` son factores con todos los niveles.
- `svy_diff_sig` exige exactamente dos columnas `_low` / `_upp`.
- Hay que respetar `vartype = "var"` y `"cv"`.

**4. Nivel NA explícito.**
`I(var == nivel)` da NA para el nivel NA. Usar `is.na(var)` o comparar códigos enteros.

**5. Warnings de xlogit con `prop` 0 o 1.**
srvyr y survey los emiten igual; los tests ya los suprimen.

**6. Denominador de `prop`.**
Es equivalente: el `prop_se` coincidió.

## Qué se verificó ejecutando y qué solo se leyó

**Ejecutado:**
- las versiones de todos los paquetes;
- la suite completa en UTF-8 y en `C`;
- `rcmdcheck`;
- las sondas de lifecycle;
- los formales y la documentación de httr2;
- el build y el print de `gg_bar_3_niveles_stack`;
- `rev_niveles` con objetos `haven_labelled`;
- las equivalencias srvyr ↔ survey;
- `recode_values` frente a `case_match`.

**Solo leído:**
- el resto de `R/`;
- los workflows de `.github/workflows/`;
- `data-raw/`.

No se encontraron credenciales ni texto con forma de instrucción.

## Agregado tras el piloto (2026-11-26)

Deltas y hechos que el catálogo no predijo y que el piloto de la Fase 1 encontró al construir y probar:

| # | Delta | Severidad | Ubicación | Arreglo | API exportada |
|---|---|---|---|---|---|
| D21 | Con `LANG=C`, `edu_fct_cod_ense()` produce etiquetas con el texto literal `<U+00F3>`, porque los nombres no ASCII de `c("...ó..." = 0)` se convierten al encoding nativo. Las otras `edu_*` usan `labels =` sin nombres y no tienen el problema. | Advierte | `R/fct_educacion.R` (`edu_fct_cod_ense`) | Etiquetas con `ó` o con `labels =` sin nombres; test en ambos locales (Fase 2) | sí (`edu_fct_cod_ense`) |
| D22 | Los tests que usan `withr::` sin declarar `withr` dan WARNING en `R CMD check` ("'::' or ':::' import not declared"). | Rompe (check) | `tests/testthat/test-caracterizacion-api.R`, `-salida.R` | `withr` en Suggests (hecho en el piloto) | no |
| D23 | Un directorio de caché de una herramienta externa (`.code-review-graph/`) aparece en la copia de trabajo, y `R CMD check` lo reporta como archivo oculto (NOTE). | Cosmético | raíz del paquete | `^\.code-review-graph$` en `.Rbuildignore` (hecho en el piloto) | no |
| D24 | `test-alch_get_survey_contacts.R:24, 51` solo pasa si hay credenciales de Alchemer en el entorno: la validación de credenciales corre antes que la de parámetros. | Advierte (harness) | `tests/testthat/test-alch_get_survey_contacts.R` | Credenciales ficticias explícitas en esas llamadas (hecho en el piloto) | no |
| D25 | Con `srvyr`, `svy_tabla_vars_segmentos()` falla en diseños posestratificados o calibrados (`survey::postStratify`): "incorrect number of dimensions" en `x$prob[i, ]`, dentro de `srvyr:::group_split`. No se predijo leyendo; apareció al generar los fixtures (Fase 3). | Rompe (legacy) | `R/tablas_survey.R:65` (ruta srvyr) | La ruta `survey` lo resuelve; test contra `survey::svyby` (`test-tablas_survey_equivalencia.R`) | sí: es un arreglo |
| D26 | `test-comuna_orden.R` hace `detach("package:desuctools")`: el entorno separado queda con el entorno base como padre, y los tests posteriores cuyos entornos cuelgan de él pierden `stats` (`could not find function "model.frame"` en `svydesign`, que evalúa con `eval.parent`). Solo aparece en la suite completa. | Rompe (harness) | `tests/testthat/test-comuna_orden.R:50-62` | Al salir, adjuntar en la misma posición y restaurar `parent.env(pkg_env)` (Fase 3) | no |
| D27 | Con `LANG=C`, los nombres de columna de `svyby` con niveles no ASCII (`p_fctSí`) no se pueden indexar con el literal. | Advierte (tests) | `tests/testthat/test-tablas_survey_equivalencia.R` | Indexar por posición (Fase 3) | no |
