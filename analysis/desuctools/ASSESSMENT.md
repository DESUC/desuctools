# ASSESSMENT — desuctools

- **Fecha:** 2026-11-25
- **Fuente:** `legacy/desuctools`, un symlink a la raíz del repositorio (`/Users/caayala/DESUC Dropbox/Cristian Ayala/Apps/GitHub/desuctools`), commit `2de16a4`.
- **Herramientas:** `scc` 4.1.0 (excluyendo `legacy/`, `analysis/`, `docs/`, `.Rproj.user/`, `.git/`, `.codex/`, `.posit/` y `tasks/`), `covr`, `pkgload::load_all` para las verificaciones en runtime, y tres subagentes (estructura, deuda técnica, seguridad).
- **Objetivo (INTENT.md):** entender primero. Prioridades: mejorar la performance y corregir bugs.
- **Restricción (PREFLIGHT.md):** la API exportada no cambia.

## Executive Summary

`desuctools` es un paquete R interno de DESUC que agrupa recodificación, tabulación de encuestas (incluido el diseño complejo vía `srvyr`), formato y gráficos, códigos MINEDUC, geografía de Chile, utilidades de RUT y clientes para las APIs de Alchemer y SurveyToGo. Es pequeño: 3,3 KSLOC de R, 48 exports, 231 tests que pasan y 70,9 % de cobertura. Está en un stack vigente (R 4.6.2, dplyr 1.2, httr2), así que no necesita migrar de tecnología. El riesgo real es de **correctitud**: se confirmaron bugs silenciosos que entregan datos equivocados sin avisar, por ejemplo `rec_nse_aim2023` desalinea el GSE entre encuestados cuando hay NA. También hay cuellos de botella de performance en `alch_create_df` y en las tablas por segmento. La recomendación es **Refactor in situ** sobre el mismo stack: corregir y optimizar detrás de la API congelada, con tests de caracterización primero.

## System Inventory

| Métrica | Valor |
|---|---|
| Lenguaje | R (más YAML de CI, Markdown, 2 CSV en `data-raw/`) |
| Archivos R | 57 (29 en `R/`, 24 tests, más `data-raw/` y helpers) |
| Líneas R | 5.695 totales; 3.261 de código, 1.756 de comentario (roxygen) y 678 en blanco |
| Complejidad (scc) | 209 en total; 64 por KSLOC |
| Archivos más complejos | `R/tablas_output.R` (29), `R/tablas_survey.R` (22), `R/alchemer_functions.R` (20), `R/helpers_moe.R` (17, código muerto), `R/rec_variables.R` (13) |
| API exportada | 48 funciones, más métodos S3 de `rev_niveles` (4) y `tabla_vars_segmentos` (3) |
| Datasets | `regiones_y_comunas`, `corpus_rae` y `codigos_ensenanza` (`data/*.rda`, con scripts en `data-raw/`) |
| Tests | testthat 3e. 231 pasan con locale UTF-8, en 16 s. En locale `C` fallan 2 por encoding. |
| Cobertura (`covr`) | **70,9 %**. Archivos con 0 %: `fct_educacion.R`, `helpers_moe.R`, `rec_codigos_aapor.R` y `rut_informacion.R`. Bajo 60 %: `output_print.R` (37 %), `include_graphics2.R` (54 %) y `alchemer_functions.R` (57 %). |
| Exports sin test directo | 16 de 48: los 8 `edu_*`, `alch_read_spss`, `chunk_size`, `kable_desuc`, `tabla_columnas`, `include_graphics2`, `rec_cdf`, `rut_informacion`, `str_entre_parentesis`, y `svy_diff_sig` (solo indirecto) |
| Historia | 247 commits en `master` (307 en todas las ramas), de 2019-03-13 a 2026-11-09 |

### Huella tecnológica

- **Runtime:** `Depends: R (>= 4.2)`; local R 4.6.2. CI en `.github/workflows/check-standard.yaml` (R `release`, en macOS, Windows y Ubuntu), más `test-coverage.yaml` (codecov), `pkgdown.yaml` y `pr-commands.yaml`.
- **Manifiesto:** `DESCRIPTION`, con `Imports` dplyr (>= 1.1.0), forcats, ggplot2, haven, httr2, janitor, kableExtra, knitr, purrr, rlang, labelled, lubridate, rmarkdown, srvyr, stringr, scales, tibble, tidyr y tidyselect (>= 1.2.0). `Suggests`: survey y testthat. `NAMESPACE` lo genera roxygen2.
- **Datos:** no hay base de datos. Hay 3 `.rda` regenerados con `usethis::use_data` desde `data-raw/`. El contrato de datos interno pasa por el atributo `label`, los vectores `haven_labelled` y la tabla larga `pregunta_var` / `pregunta_lab` / `pregunta_cat` / `prop`.
- **Integraciones:**
  - Alchemer v5: `https://api.alchemer.com/v5`, con credenciales en env (`ALCHEMER_API_KEY` y `ALCHEMER_API_SECRET`).
  - SurveyToGo (Dooblo): `https://api.dooblo.net/newapi/`, con basic auth (`SG_REST_API`, `SG_USER`, `SG_PASS`).
  - Registro Civil vía `servicios-prd.mercadopublico.cl`, en `rut_informacion`.
  - Descargas de figuras remotas (`include_graphics2`) y zip SPSS (`alch_read_spss`).

## Architecture at a Glance

Diagrama: `analysis/desuctools/ARCHITECTURE.mmd`. Los dominios se llaman entre sí en solo 5 puntos. El acoplamiento real es el **contrato de datos compartido**: el atributo `label`, los vectores `haven_labelled` y la tabla larga.

| # | Dominio | Archivos | Exports principales | Dependencias | Externo |
|---|---|---|---|---|---|
| D1 | Tabulación | `R/tablas_output.R`, `R/tablas_survey.R` | `tabla_vars_segmentos` (S3), `tabla_categorias`, `svy_tabla_vars_segmentos`, `svy_diff_sig` | `tablas_survey.R` reutiliza `desuc_eval_select_names`, `desuc_is_categorical_var` y `desuc_is_missing_category` | — |
| D1b | Margen de error (**muerto**) | `R/helpers_moe.R` | ninguno | ninguno: `moe*` solo se llama dentro del archivo | — |
| D2 | Recodificación | `R/rec_*.R`, `R/fct_case_when.R`, `R/rev_niveles.R`, `R/varnames_to_label.R` | `rec_cat_5a3`, `rec_cat_7a3`, `rec_labelled`, `rec_cdf`, `rec_nse_aim2023`, `rec_ortografia`, `fct_case_when`, `rev_niveles`, `varnames_to_label` | `corpus_rae` (`R/rec_ortografia.R:23`) | — |
| D3 | Helpers de variables y strings | `R/helpers_variables.R` | `shift_missing`, `str_*`, `digitos_entero`, `is_email`, `fct_reorder_cat` | — | — |
| D4 | Educación MINEDUC | `R/fct_educacion.R` | 8 `edu_*` | mapeo hardcodeado; **no lee** `codigos_ensenanza` | — |
| D5 | Geografía Chile | `R/region_orden.R`, `R/comuna_orden.R` | `region_orden`, `comuna_orden` | `comuna_orden` usa `regiones_y_comunas`; `region_orden` hardcodea las 16 regiones | — |
| D6 | RUT | `R/edad_rut.R`, `R/rut_informacion.R` | `edad_rut`, `rut_informacion` | — | mercadopublico / Registro Civil |
| D7 | Clientes API de encuestas | `R/alchemer_functions.R`, `R/sg_get.R`, `R/sg_get_data.R`, `R/sg_date.R` | `alch_*` (4), `sg_get`, `sg_get_data`, `sg_date` | dos clientes HTTP distintos (retry y throttle solo en `sg_get`) | Alchemer, SurveyToGo |
| D8 | Salida, formato y gráficos | `R/output_print.R`, `R/format_print.R`, `R/graficos_output.R`, `R/include_graphics2.R` | `kable_desuc`, `tabla_columnas`, `frq_trunc`, `format_*`, `gg_bar_3_niveles_stack`, `include_graphics2` | `str_entre` (D3); consume la tabla larga de D1 | descarga de figuras |
| D9 | Infraestructura | `R/globals.R`, `DESCRIPTION`, `NAMESPACE`, `data-raw/` | — | genera `data/*.rda` | `corpus.rae.es` (solo al construir) |

Referencias colgantes o inconsistentes:
- `helpers_moe.R` es código muerto.
- `codigos_ensenanza` es un dataset huérfano: `edu_*` duplica el mapeo, y las dos copias pueden divergir.
- `region_orden` y `comuna_orden` usan fuentes de verdad distintas.
- La doc de `rec_nse_aim2023` lista un argumento `residentes` que no existe, y da rangos distintos de los que valida el código.
- `desuctools::str_entre` (`R/graficos_output.R:105`) y `desuctools::sg_get` (`R/sg_get_data.R:61`) se auto-referencian con `::`, lo que dificulta mockear.

## Production Runtime Profile

**No hay telemetría disponible.** Es una librería: corre en las sesiones de los analistas y no tiene APM ni logs de producción. Para el objetivo de performance hay que construir **benchmarks con cargas representativas**, con tamaños reales de bases DESUC (número de casos, de variables y de segmentos, y respuestas de Alchemer). El único benchmark medido hasta ahora es `alch_create_df`: unos 4,8 ms por respuesta, crecimiento lineal (1.000 × 40 en 4,8 s). Una versión con un solo `pivot_wider` tomó 0,095 s.

## Technical Debt

Top 10 por valor de remediación, con peso en bugs y performance. **[verificado]** significa reproducido en runtime. Los ítems 1 y 4 y el crash de 8 los re-verificó también la sesión principal. Todos se corrigen **sin cambiar `NAMESPACE` ni firmas exportadas**; algunos cambian valores de salida, pero solo donde la salida actual es incorrecta.

| # | Ítem | Ubicación | Tipo | Remediación |
|---|---|---|---|---|
| 1 | **`rec_nse_aim2023` devuelve las filas en orden equivocado** [verificado]. `merge(sort = FALSE)` manda las filas sin match al final: la entrada `(NA,5,1), (1,9,1), (3,7,1)` produce `2, 1, NA` en vez de `NA, 2, 1`. Con cualquier NA o código 99, el GSE queda asignado a la persona equivocada, sin aviso. | `R/rec_nse_aim2023.R:197-219` | Bug silencioso (crítico) | Lookup vectorizado con `match()` sobre una clave compuesta; tabla construida una sola vez; test de regresión con NA en la posición 1. |
| 2 | **`alch_create_df` hace un `pivot_wider` por respuesta** [verificado], unos 50 veces más lento que un pivot único. Se cae si una respuesta trae `survey_data` vacío, y puede duplicar nombres de etiquetas. La doc promete unir respuestas múltiples con `"; "`, pero el código no lo hace. | `R/alchemer_functions.R:371-380, 393-411, 431-441, 461-463` | Performance + bug | Una tabla larga y un solo `pivot_wider`; join por índice de respuesta; `gsub` vectorizado. |
| 3 | **Cliente HTTP de Alchemer frágil:** sin `req_retry`, timeout ni throttle; `result_ok` sin chequear en la página numérica ni en las páginas 2..n (pierde páginas en silencio); `if (logical(0))` si falta `total_count`; URL base hardcodeada; duplica el cliente de `sg_get`. `alch_read_spss` usa el `tempdir()` compartido, así que puede leer un `spss.sav` viejo. | `R/alchemer_functions.R:27-37, 254-320`; `R/sg_get.R:55-89` | Manejo de errores, config, duplicación | Builder interno común (retry, throttle, timeout, user agent), chequeo de `result_ok` en cada página y URL base configurable por `getOption()`. |
| 4 | **`rev_niveles.haven_labelled` invierte mal** [verificado]: `2:5` da `4 3 2 1` (debería ser `5 4 3 2`), con etiquetas remapeadas a valores que no existían. Un NA vuelve NA el vector completo. La clase `"haven_labelled"` queda mal formada (también en `R/varnames_to_label.R:88-90`). | `R/rev_niveles.R:66-81, 109-113` | Bug silencioso | `lo + hi - val`, `range(na.rm = TRUE)` y construir con `haven::labelled()`. |
| 5 | **`sg_date` toma el offset UTC de `Sys.time()`**, no de la fecha pedida: queda 1 h corrido durante medio año en America/Santiago. Además, `%OS70` es un hack de fracciones de segundo, la línea 44 es código muerto, y los errores dependen del locale (falla `test-sg_date.R:35` en `C`). | `R/sg_date.R:29, 34, 44, 48, 50` | Bug + locale | Offset por elemento según la fecha; `sprintf` para fracciones; `rlang::abort()` con clase y tests por clase. |
| 6 | **Las tablas por segmento repiten trabajo V×S veces:** conversión de factores, copia del diseño, y SE de `casos` no pedido (`survey_total()`). Hay `nest`/`map`/`unnest` donde basta un `mutate` agrupado, y `aggregate` con fórmula en la versión `data.frame`. | `R/tablas_survey.R:43-76, 134-139, 225-242`; `R/tablas_output.R:324-338, 491-508` | Performance (estimado 20–40 %, sin benchmark) | Preparar factores una vez antes del loop; `rowsum`/`tapply`. Eliminar `casos_se` cambia el esquema de salida: confirmar con los usuarios. |
| 7 | **`edad_rut` usa `mapply` fila a fila** [verificado] y se cae si cualquier `fecha_referencia` es NA. | `R/edad_rut.R:60-74` | Performance + bug | Cálculo vectorizado que deja pasar los NA. |
| 8 | **`rec_labelled` usa `map_chr` con un loop interno** (O(n·k)) [verificado] y se cae con un valor no mapeado: "Result must be length 1, not 0". | `R/rec_labelled.R:50-58` | Performance + bug | Lookup vectorizado con `match()` (NA si no hay match). |
| 9 | **`tabla_columnas` se cae** cuando `nrow + 1` no es divisible por `ncols` [verificado]. | `R/output_print.R:134-144` | Bug | Rellenar con NA, `split` y un solo `cbind`. |
| 10 | **`fct_educacion`:** las etiquetas duplicadas fusionan los códigos 460/461, 560/561, 660/661 y 760/761 (40 niveles en vez de los 44 documentados). `edu_es_educacion_adulto` rechaza character pese a la doc, y convierte NA en FALSE. `case_match` está superseded en dplyr 1.2. | `R/fct_educacion.R:12, 41-54, 106, 303-316` | Bug + API superseded | Decisión de SME sobre la fusión; versión vectorizada con `%/%`. |

Ítems secundarios:
- **Código muerto:** `R/helpers_moe.R` completo, `R/sg_date.R:44`, `R/sg_get.R:72`, `R/varnames_to_label.R:54` y `R/rec_nse_aim2023.R:111, 118, 128-132`.
- **`sg_get` y `sg_get_data`:** la validación acepta vectores de largo 2, y `R/sg_get_data.R:73` falla con `if` de largo 2 (error en R ≥ 4.2). `R/sg_get.R:81` pierde la condición padre. Arreglo: `match.arg()`.
- **`gg_bar_3_niveles_stack`:** `group_by(across())` sin `.fns`, en vez de `pick()`; `summarise` sin `.groups`; `sapply`; la fuente por defecto es `'Roboto'` y la doc dice `'Calibre'` (`R/graficos_output.R:70-161`).
- **`sg_get_data`:** usa `purrr::flatten()` y `modify_depth()`, ambos superseded (`R/sg_get_data.R:75-76`).
- **Performance menor:** `frq_trunc` es O(n·k) (`R/output_print.R:34`); `rec_ortografia` corre un `adist` por palabra (`R/rec_ortografia.R:27,41`); `fct_case_when` evalúa el RHS dos veces y usa `1:arg_len` (`R/fct_case_when.R:42-52`).
- **Locale:** los mensajes con caracteres no ASCII rompen tests en locale `C` (`R/sg_date.R`). Además, las 43 advertencias de traducción en `R/fct_educacion.R` aparecen al hacer `parse()` en locale `C`.

## Security Findings

No se encontraron credenciales reales en el código ni en el historial de git (307 commits revisados); solo placeholders y dummies de test. Por eso no se generó `SECRETS.local.md`. La severidad está calibrada para una librería interna de analistas: nada es Critical ni High.

| ID | CWE | Severidad | Ubicación | PII | Hallazgo | Arreglo |
|---|---|---|---|---|---|---|
| SEC-001 | CWE-359, CWE-306 | Medium | `R/rut_informacion.R:24-43` | Sí | Consulta datos del Registro Civil por RUT en un endpoint sin autenticación de ChileCompra, sin base legal, límite de tasa ni auditoría. Hoy responde 401. | Revisión legal (Ley 19.628 / 21.719) antes de mantener la función; validar el RUT y su dígito; chequear `resp_status()`. Si no hay base legal, retirarla. |
| SEC-002 | CWE-359, CWE-200 | Medium | `R/rut_informacion.R:13-22` (ejemplo sin `\dontrun{}`) | Sí | El ejemplo envía 3 RUT con dígito verificador válido (`87**`, `46**`, `20**`) en cada `R CMD check` y build de pkgdown, y la salida se publica en gh-pages. Hasta ahora solo devuelve 401. | `\dontrun{}` y RUT ficticios. Evaluar limpiar el historial y gh-pages. |
| SEC-003 | CWE-532 | Low | `R/rut_informacion.R:36` | Sí | `cat()` imprime el RUT en consola, informes y logs de CI. | Quitarlo, o usar `message()` con `verbose = FALSE` y el RUT enmascarado. |
| SEC-004 | CWE-598, CWE-532 | Medium | `R/alchemer_functions.R:264-272` | No (credencial) | `api_token_secret` va en el query string. httr2 no lo oculta: aparece en `print(req)` y en `e$request$url` (verificado con valores dummy). | Usar autenticación por header si Alchemer v5 la acepta (sin verificar). Si no, relanzar errores sin el request. |
| SEC-005 | CWE-494, CWE-20 | Low | `R/alchemer_functions.R:27-37` | Sí | `alch_read_spss` acepta cualquier URL, incluido `http://`, y extrae en el `tempdir()` compartido sin limpiar. El zip-slip lo bloquea `unzip` (verificado). | Exigir `https://` y una allowlist de hosts; directorio temporal propio con `on.exit(unlink())`. |
| SEC-006 | CWE-20 | Low | `R/alchemer_functions.R:206-226, 295-304` | No | Los IDs aceptan `NaN`, `Inf` y negativos. `total_pages` no tiene tope, así que una respuesta mala genera peticiones sin límite. | Validar enteros finitos positivos y acotar `total_pages`. |
| SEC-007 | CWE-359, CWE-532 | Low | `tests/testthat/test-sg_get.R:17-29`, `test-sg_get_data.R:14-30`; `.github/workflows/test-coverage.yaml:70-85` | Sí | Los tests bajan datos reales de producción (entrevista y lista de usuarios del staff). En un fallo, quedan en logs públicos y en el artifact subido. | Fixtures grabados y limpiados (httptest2), o un proyecto sintético. Quitar el upload del artifact. |
| SEC-008 | CWE-829, CWE-250 | Medium (gated) | `.github/workflows/pr-commands.yaml:3-82` | No | `/document` y `/style` ejecutan código de PRs de forks con el `GITHUB_TOKEN`, sin un bloque `permissions:`. | Agregar `permissions: contents: read`, limitar a PRs del mismo repo, o eliminar el workflow. |
| SEC-009 | CWE-1357, CWE-829 | Low | `.github/workflows/*.yaml` | No | Las actions van fijadas por tag (`@v2`, `@v4`, `@v6`, `@v7`) en jobs que tienen secretos o escritura en gh-pages. | Fijarlas por SHA y usar Dependabot. |
| SEC-010 | CWE-319, CWE-22 | Low | `R/include_graphics2.R:83-97` | No | Descarga por `http://`. El nombre de destino sale del label del chunk, con posible `../`. Falta `mode = "wb"` (corrompe binarios en Windows). | `https://`, sanitizar el label y usar `mode = "wb"`. |
| SEC-011 | CWE-502 | Low | `README.Rmd:63-66` | No | `readRDS()` de un archivo remoto. CVE-2024-27322 afecta a R < 4.4.0, que `Depends: R (>= 4.2)` permite. | Usar CSV en el ejemplo, o subir `Depends` a R (>= 4.4.0). |
| SEC-012 | CWE-20 | Info | `R/sg_get.R:63-64`, `R/sg_get_data.R:46` | No | `api_operation` se pega en el path sin codificar, pero el host es fijo. | Opcional: validar con una regex. |

**Dependencias:** las versiones instaladas son R 4.6.2, dplyr 1.2.1, httr2 1.3.0, haven 2.5.5, ggplot2 4.0.4 y el resto en `PREFLIGHT.md`. No se consultó una base de CVE: no hay CVE conocidos, pero queda **sin verificar**. El parser ReadStat que trae haven y el libcurl del sistema (8.14.x) son puntos a revisar en `harden`.

**Credenciales:** no se encontraron. El inventario de credenciales iría en `SECRETS.local.md` (gitignored, no para compartir), y no fue necesario crearlo.

## Documentation Gaps

Lo que un ingeniero nuevo necesitaría que le expliquen:

1. **El contrato de datos compartido.** No existe documento que explique el atributo `label`, los vectores `haven_labelled` y el esquema de la tabla larga (`segmento_*`, `pregunta_var`, `pregunta_lab`, `pregunta_cat`, `casos`, `prop`, `prop_val`, IC). Es lo que conecta recodificación, tabulación y gráficos. Solo aparece resumido en `.github/copilot-instructions.md`.
2. **La semántica de `miss` y `prop_val`** en `tabla_vars_segmentos`: cómo se reconocen los códigos de no respuesta en `labelled` y factores, y en qué se diferencia el denominador de `prop` y `prop_val` entre `data.frame` y diseño complejo. Hoy hay que reconstruirla desde `NEWS.md` 0.2.0.9003.
3. **Los clientes API:**
   - qué credenciales exige cada uno y dónde se configuran (env vars);
   - límites de tasa y paginación;
   - que `sg_*` es SurveyToGo (Dooblo) y no SurveyGizmo;
   - qué tests requieren red y credenciales reales, y cuáles corren offline.

   El README no cubre los clientes API.
4. **Clasificación NSE AIM 2023** (`rec_nse_aim2023`): la doc no coincide con el código (argumento `residentes` inexistente, rangos 1-5 y 1-6 contra 1-10 y 1-9). No explica de dónde salen las tablas de corte ni cómo se tratan el 99 y los NA.
5. **Códigos MINEDUC y los datos empaquetados:** por qué `edu_*` hardcodea los mapeos en vez de leer `codigos_ensenanza`, si es intencional la fusión 460/461, y cómo y cuándo se regenera `data/` desde `data-raw/`. Tampoco está documentado `rut_informacion`: qué servicio consulta y con qué base legal.

No hay vignettes. El README cubre regiones, recodificación, tablas y etiquetas, pero no cubre APIs, educación, RUT ni gráficos.

## Relative Scale

- **KSLOC (R):** 3,26. KSLOC totales del repo con YAML, CSV y Markdown: 4,46.
- **Índice COCOMO** (`2.94 × KSLOC^1.10`, solo R): **≈ 10,8**.
- Complejidad por KSLOC: 64. Archivo más complejo: `R/tablas_output.R` (29).

El índice es una **medida relativa de tamaño** para ordenar este sistema frente a otros. **No es un cronograma ni un costo**: supone productividad de un equipo humano y no aplica a modernización agéntica.

## Recommended Modernization Pattern

**Refactor**, in situ y en el mismo stack.

El paquete ya corre sobre un R y un tidyverse vigentes, tiene CI multiplataforma, 70 % de cobertura y una API de 48 funciones usada por scripts DESUC. Un Rearchitect o Rebuild no se justifica a este tamaño (3,3 KSLOC) y contradice la restricción de API congelada. Lo que sí rinde es corregir los bugs silenciosos (ítems 1, 4, 5, 7, 8, 9 y 10) y los cuellos de botella (ítems 2 y 6) **detrás de la API**, en este orden:

1. **Tests de caracterización y regresión primero.** Hoy hay 16 exports sin test directo y 4 archivos con 0 % de cobertura.
2. **Benchmarks** con cargas reales de DESUC, para medir la mejora de performance en vez de estimarla.
3. **Reemplazo de APIs superseded:** `case_match`, `across()` sin `.fns` en `group_by`, y `purrr::flatten` y `modify_depth`.

Algunas decisiones son de una persona y deben quedar en `review`/`brief`, porque cambian la salida: la fusión 460/461, la columna `casos_se`, el destino de `helpers_moe.R` y de `rut_informacion`.

El comando que corresponde a un cambio en la misma tecnología es **`uplift`**: conserva el código, corrige y prueba que nada cambió salvo lo aprobado. El target es el mismo stack, R y tidyverse actuales. `brief` debe fijar y verificar las versiones exactas; aquí no se nombra ninguna.

Dado que el objetivo declarado es "entender primero", la ruta sigue con `map`, `extract-rules`, `review` y `brief`. El `brief` decide si se ejecuta el uplift. Si se prioriza seguridad, `harden` puede ir antes: SEC-002 y SEC-008 son baratos de cerrar.
