# BUSINESS_RULES — desuctools

- **Fecha:** 2026-11-25
- **Fuente:** `legacy/desuctools` (symlink a la raíz del repo), commit `2de16a4`.
- **Método:** B (subagentes directos; la herramienta Workflow no estaba disponible). Tres extractores (cálculos, validaciones, estados) produjeron 105 candidatas: C01–C50, V01–V41 y S01–S14. Se fusionaron en **62 reglas**. Se descartaron solo duplicados; ninguna regla quedó apoyada únicamente en comentarios. Las afirmaciones que solo están en la documentación se listan al final.
- **Verificación:** las 62 citas `Source` se revisaron por script: el archivo existe, el rango está dentro del archivo y contiene el identificador clave en líneas de código, no de comentario. Los defectos marcados **(verificado)** se reprodujeron ejecutando el código: R/ con `pkgload::load_all` o `source()`. La sesión principal re-verificó RULE-001, 004, 022, 024 y 028.
- **Contenido sensible:** no se encontró texto con forma de instrucción dirigido a herramientas automáticas. Los ejemplos roxygen de `R/rut_informacion.R:14-18` y `R/edad_rut.R:22` contienen RUT de apariencia real (`87****`, `46****`, `20****`); no se reproducen aquí. Ver SEC-002 en ASSESSMENT.md.
- Rutas relativas a `legacy/desuctools`.

## Resumen

| ID | Regla | Categoría | Prioridad | Fuente | Confianza |
|---|---|---|---|---|---|
| RULE-001 | Conteo ponderado por segmento × categoría | Calculation | P0 | `R/tablas_output.R:306-349` | High |
| RULE-002 | Proporción dentro del segmento (`prop`) | Calculation | P0 | `R/tablas_output.R:134-146` | High |
| RULE-003 | Proporción válida (`prop_val`) en data.frame | Calculation | P0 | `R/tablas_output.R:167-186` | High |
| RULE-004 | `miss` en `tabla_categorias` sin traducir etiquetas | Validation | P0 | `R/tablas_output.R:57-60` | High |
| RULE-005 | Fila "Total" en tablas por segmento | Calculation | P0 | `R/tablas_output.R:255-277` | High |
| RULE-006 | Media ponderada de variable numérica (data.frame) | Calculation | P0 | `R/tablas_output.R:368-408` | High |
| RULE-007 | Cuándo se calcula proporción y cuándo media | Validation | P0 | `R/tablas_output.R:213-224` | Medium |
| RULE-008 | NA como categoría explícita y celdas vacías con 0 | Policy | P1 | `R/tablas_output.R:329-349` | High |
| RULE-009 | Variables obligatorias, segmentos opcionales | Validation | P1 | `R/tablas_output.R:202-211` | High |
| RULE-010 | Diseño muestral complejo obligatorio | Validation | P0 | `R/tablas_survey.R:186-188` | High |
| RULE-011 | Variable y segmento deben existir en el diseño | Validation | P0 | `R/tablas_survey.R:32-37` | High |
| RULE-012 | Total y proporción con diseño complejo (IC xlogit) | Calculation | P0 | `R/tablas_survey.R:55-76` | High |
| RULE-013 | `prop_val` con diseño complejo | Calculation | P0 | `R/tablas_survey.R:78-98` | High |
| RULE-014 | Media con diseño complejo | Calculation | P0 | `R/tablas_survey.R:99-121` | High |
| RULE-015 | Diferencia significativa por no traslape de IC | Calculation | P0 | `R/tablas_survey.R:289-315` | Medium |
| RULE-016 | Corrección por población finita (MOE, código muerto) | Calculation | P2 | `R/helpers_moe.R:2-43` | High |
| RULE-017 | Margen de error de una media (código muerto) | Calculation | P2 | `R/helpers_moe.R:54-83` | High |
| RULE-018 | Margen de error de una proporción, Wald (código muerto) | Calculation | P2 | `R/helpers_moe.R:89-113` | High |
| RULE-019 | NSE: insumos de igual longitud | Validation | P0 | `R/rec_nse_aim2023.R:78-86` | High |
| RULE-020 | NSE: rangos válidos y recodificación de educación y ocupación | Calculation | P0 | `R/rec_nse_aim2023.R:88-121` | Medium |
| RULE-021 | NSE: matriz GSE AIM 2023 | Calculation | P0 | `R/rec_nse_aim2023.R:138-192` | Medium |
| RULE-022 | NSE: asignación del GSE a cada fila | Calculation | P0 | `R/rec_nse_aim2023.R:197-219` | High |
| RULE-023 | Motor de recodificación por reglas (`rec_num`) | Calculation | P1 | `R/rec_variables.R:5-44` | High |
| RULE-024 | Likert 5 a 3 | Calculation | P1 | `R/rec_variables.R:78-84` | High |
| RULE-025 | Notas 7 a 3 | Calculation | P1 | `R/rec_variables.R:109-115` | High |
| RULE-026 | Recodificación de labelled por lista | Calculation | P1 | `R/rec_labelled.R:48-81` | High |
| RULE-027 | Invertir niveles de factor | Calculation | P1 | `R/rev_niveles.R:30-49` | High |
| RULE-028 | Invertir valores labelled/numéricos | Calculation | P1 | `R/rev_niveles.R:54-104` | High |
| RULE-029 | `rev_niveles` por defecto invierte elementos | Calculation | P2 | `R/rev_niveles.R:23-25` | Medium |
| RULE-030 | Disposición final de casos AAPOR | Lifecycle | P0 | `R/rec_codigos_aapor.R:41-66` | Medium |
| RULE-031 | Factor con niveles en orden de `case_when` | Calculation | P2 | `R/fct_case_when.R:36-60` | High |
| RULE-032 | `varnames_to_label` exige al menos una variable | Validation | P2 | `R/varnames_to_label.R:56-57` | High |
| RULE-033 | Edad estimada desde el RUT | Calculation | P1 | `R/edad_rut.R:29-78` | Medium |
| RULE-034 | Consulta de RUT sin validación ni control de error | Validation | P1 | `R/rut_informacion.R:24-43` | High |
| RULE-035 | Fecha para filtros de SurveyToGo | Calculation | P1 | `R/sg_date.R:26-66` | Medium |
| RULE-036 | SurveyToGo: tipos de contenido permitidos | Validation | P1 | `R/sg_get.R:37-49` | High |
| RULE-037 | SurveyToGo: estados de respuesta | Lifecycle | P1 | `R/sg_get.R:78-117` | High |
| RULE-038 | SurveyToGo: límite de tasa y reintentos | Policy | P1 | `R/sg_get.R:57-70` | High |
| RULE-039 | SurveyToGo: descarga en lotes de 99 entrevistas | Policy | P1 | `R/sg_get_data.R:29-79` | High |
| RULE-040 | Alchemer: validación previa de credenciales, IDs y paginación | Validation | P1 | `R/alchemer_functions.R:206-250` | High |
| RULE-041 | Alchemer: paginación completa (`page = "all"`) | Lifecycle | P1 | `R/alchemer_functions.R:254-320` | High |
| RULE-042 | Alchemer: error de API solo detectado en modo "all" | Lifecycle | P1 | `R/alchemer_functions.R:275-292` | High |
| RULE-043 | Orden de regiones de norte a sur | Calculation | P1 | `R/region_orden.R:18-47` | High |
| RULE-044 | Comuna desde CUT, en orden geográfico | Calculation | P1 | `R/comuna_orden.R:25-54` | High |
| RULE-045 | Factor de códigos de enseñanza MINEDUC | Calculation | P1 | `R/fct_educacion.R:15-71` | Medium |
| RULE-046 | Clasificación de educación especial | Calculation | P1 | `R/fct_educacion.R:105-123` | Medium |
| RULE-047 | Detección de educación de adultos | Calculation | P1 | `R/fct_educacion.R:309-317` | Medium |
| RULE-048 | Otros factores MINEDUC | Calculation | P2 | `R/fct_educacion.R:140-292` | High |
| RULE-049 | Desplazamiento de no respuesta (`shift_missing`) | Policy | P1 | `R/helpers_variables.R:22-55` | Medium |
| RULE-050 | Reescalar a N dígitos enteros | Calculation | P2 | `R/helpers_variables.R:165-169` | High |
| RULE-051 | Orden de preguntas según una categoría | Calculation | P2 | `R/helpers_variables.R:209-239` | High |
| RULE-052 | Validación de correo electrónico | Validation | P2 | `R/helpers_variables.R:191-195` | High |
| RULE-053 | Texto entre paréntesis | Calculation | P2 | `R/helpers_variables.R:135-142` | High |
| RULE-054 | Formato de dinero y números | Calculation | P2 | `R/format_print.R:9-22` | High |
| RULE-055 | Frecuencias con etiquetas truncadas | Calculation | P2 | `R/output_print.R:19-52` | High |
| RULE-056 | Reparto de tabla en columnas | Calculation | P2 | `R/output_print.R:134-145` | High |
| RULE-057 | Formato numérico de tablas DESUC | Policy | P2 | `R/output_print.R:79-114` | High |
| RULE-058 | Gráfico de 3 niveles: requisitos y etiquetas | Validation | P2 | `R/graficos_output.R:72-166` | High |
| RULE-059 | Corrector ortográfico (distancia ≤ 2) | Calculation | P2 | `R/rec_ortografia.R:21-42` | High |
| RULE-060 | Figuras inválidas en LaTeX | Lifecycle | P2 | `R/include_graphics2.R:45-122` | High |
| RULE-061 | Descarga de figura remota para LaTeX | Lifecycle | P2 | `R/include_graphics2.R:82-101` | High |
| RULE-062 | Regeneración de datasets del paquete | Lifecycle | P2 | `data-raw/corpus_rae.R:17-47` | High |

---

## Tabulación (data.frame)

### RULE-001: Conteo ponderado por segmento × categoría
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_output.R:306-349`
**Plain English:** Cada caso aporta su peso `.wt` (1 si no hay peso), y `casos` es la suma de pesos de cada combinación segmento × categoría.
**Specification:**
  Given las filas (p = a, w = 1), (p = a, w = NA), (p = b, w = 1) en un segmento
  When se ejecuta `tabla_vars_segmentos(df, p, s, .wt = w)`
  Then hoy la categoría a queda con `casos = 0` y `prop = 0`, y b con `casos = 1` y `prop = 1` (verificado)
**Parameters:** peso por defecto `1L` (l.307-308); `aggregate(... sum, na.rm = FALSE)` (l.343); NA reemplazado por 0 (l.349); `drop = FALSE`.
**Edge cases handled:** combinaciones sin casos aparecen con 0; sin `.segmento`, todo queda en "Total".
**Suspected defect:** un solo peso NA hace NA la suma de la celda, y la l.349 la convierte en 0: se pierde la celda completa sin aviso. Las filas con segmento NA desaparecen, porque `aggregate` omite los NA del agrupador. El mismo patrón está en `tabla_categoria` (l.39-48).
**Confidence:** High — reproducido. Pregunta SME: un peso NA, ¿debe excluir solo ese caso, abortar o propagar NA?

### RULE-002: Proporción dentro del segmento (`prop`)
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_output.R:134-146`
**Plain English:** `prop` es igual a los casos de la categoría divididos por el total de casos de su segmento; un 0/0 vale 0.
**Specification:**
  Given un segmento con a = 1 y b = 2
  When se calcula `prop`
  Then a = 0,3333 y b = 0,6667
  Given un segmento con total 0
  Then `prop = 0` en todas sus filas (no NaN)
**Parameters:** el denominador incluye las categorías missing y el NA explícito; NaN se reemplaza por 0 (l.143).
**Edge cases handled:** segmento vacío; NA en `casos` excluidos del denominador.
**Confidence:** High

### RULE-003: Proporción válida (`prop_val`) en data.frame
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_output.R:167-186`
**Plain English:** `prop_val` es igual a los casos de una categoría válida divididos por los casos válidos del segmento; las categorías missing quedan NA.
**Specification:**
  Given una variable labelled Sí = 1 (60), No = 2 (30), NS = 9 (10) y `miss = 9`
  When `tabla_vars_segmentos(df, v, miss = 9)`
  Then `prop` = 0,60 / 0,30 / 0,10 y `prop_val` = 0,667 / 0,333 / NA
**Parameters:** una categoría es missing si es NA, si es `"(Missing)"` o si está en `miss` (`desuc_is_missing_category`, l.226-231). En labelled, los códigos `miss` se traducen a sus etiquetas (l.359-367).
**Edge cases handled:** `by = NULL` usa la tabla completa como denominador; sin `miss` no se calcula `prop_val`.
**Suspected defect:** un segmento cuyos casos válidos suman 0 da NaN, no NA; la versión con diseño complejo (RULE-013) da NA.
**Confidence:** High

### RULE-004: `miss` en `tabla_categorias` sin traducir etiquetas
**Category:** Validation
**Priority:** P0
**Source:** `R/tablas_output.R:57-60`
**Plain English:** `tabla_categorias` excluye `miss` de `prop_val`, pero compara los códigos contra la etiqueta del factor sin traducirlos, así que en labelled el código no se excluye.
**Specification:**
  Given `v = labelled(c(1, 1, 9), c(Si = 1, NS = 9))` y `miss = 9`
  When `tabla_categorias(df, v, miss = 9)`
  Then hoy `prop_val` de NS = 0,333 y de Sí = 0,667, igual que `prop` (verificado)
  Y lo esperado, por coherencia con RULE-003 y RULE-013, es NS = NA y Sí = 1
**Parameters:** `miss`.
**Edge cases handled:** NA sí se excluye; `miss = "NS"` (la etiqueta) sí funciona.
**Suspected defect:** falta la traducción código → etiqueta que tienen las funciones hermanas. El % válido sale igual al % total, sin aviso.
**Confidence:** High — reproducido. Pregunta SME: ¿`tabla_categorias(miss = 99)` debe excluir la categoría etiquetada con 99?

### RULE-005: Fila "Total" en tablas por segmento
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_output.R:255-277`
**Plain English:** Con `total = TRUE` se agrega un segmento "Total" que suma los casos de cada categoría sobre todos los segmentos, antes de calcular `prop` y `prop_val`.
**Specification:**
  Given h(a = 1, b = 2) y m(a = 1, b = 0, x = 1), con `miss = "x"`
  When `total = TRUE`
  Then Total: a = 2, b = 2, x = 1; `prop` = 0,4 / 0,4 / 0,2; `prop_val` = 0,5 / 0,5 / NA
**Parameters:** etiqueta "Total" (l.267).
**Edge cases handled:** hereda RULE-001: excluye el segmento NA y los pesos NA quedan en 0.
**Confidence:** High

### RULE-006: Media ponderada de variable numérica (data.frame)
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_output.R:368-408`
**Plain English:** Para una pregunta numérica se calculan, por segmento, `casos` (todos los pesos), `casos_val` (pesos de valores no NA y fuera de `miss`) y `mean` (`weighted.mean` de los válidos).
**Specification:**
  Given `nota` = 5, 7, 99, NA con pesos 1 y `miss = 99`
  When se tabula
  Then `casos = 4`, `casos_val = 2`, `mean = 6`
  Given un segmento sin válidos
  Then `mean = NA` (no NaN; `desuc_weighted_mean`, l.233-241)
**Parameters:** `pregunta_cat = "mean"`.
**Edge cases handled:** los pesos NA se ignoran (`na.rm`).
**Suspected defect:** el Total numérico (l.393-404) usa todas las filas, incluido el segmento NA, mientras el Total categórico (RULE-005) lo excluye. En la prueba del extractor, Total `casos` = 6 con h + m = 5.
**Confidence:** High

### RULE-007: Cuándo se calcula proporción y cuándo media
**Category:** Validation
**Priority:** P0
**Source:** `R/tablas_output.R:213-224`
**Plain English:** Una variable es categórica (se calculan proporciones) si es factor, character o `haven_labelled` con al menos una etiqueta; si no, se calcula la media.
**Specification:**
  Given `p1 = labelled(c(1, 2, 1), c(Si = 1, No = 2))`
  Then se calculan `casos` y `prop` por categoría
  Given `edad = c(30, 45, 60)`, o un labelled sin `labels`
  Then se calcula `mean` con `pregunta_cat = "mean"`
**Parameters:** clases factor, character, `haven_labelled` con `length(labels) > 0`.
**Edge cases handled:** labelled sin etiquetas se trata como numérico.
**Suspected defect:** una variable numérica continua con una sola etiqueta de NS/NR (p. ej. `edad` con `c(NS = 99)`) se tabula como categórica: una fila por cada edad, no una media.
**Confidence:** Medium — Pregunta SME: ¿una numérica con etiquetas solo para códigos perdidos debe promediarse?

### RULE-008: NA como categoría explícita y celdas vacías con 0
**Category:** Policy
**Priority:** P1
**Source:** `R/tablas_output.R:329-349`
**Plain English:** En tablas de frecuencia, los NA de una variable categórica pasan a ser un nivel del factor y se cuentan como una categoría más; las combinaciones sin casos aparecen con 0.
**Specification:**
  Given `sexo` = H, M, NA con pesos 1
  When se tabula
  Then hay 3 filas (H, M y NA), cada una con `casos = 1` y `prop = 0,333`
**Parameters:** `forcats::fct_na_value_to_level`; `drop = FALSE`.
**Edge cases handled:** la conversión ocurre solo si hay NA. Lo mismo hace la versión survey (`R/tablas_survey.R:55-62`).
**Confidence:** High

### RULE-009: Variables obligatorias, segmentos opcionales
**Category:** Validation
**Priority:** P1
**Source:** `R/tablas_output.R:202-211`
**Plain English:** `.vars` no puede ser NULL; `.segmentos` sí (equivale a "Total"); `vars(...)` se acepta como `c(...)`.
**Specification:**
  Given `.segmentos = NULL`
  When `tabla_vars_segmentos(df, p1)`
  Then hay un solo bloque, con segmento "Total"
  Given una columna inexistente en `.vars`
  Then tidyselect lanza su error estándar
**Parameters:** `allow_null`.
**Edge cases handled:** `vars()` heredado de dplyr.
**Confidence:** High

## Tabulación con diseño complejo

### RULE-010: Diseño muestral complejo obligatorio
**Category:** Validation
**Priority:** P0
**Source:** `R/tablas_survey.R:186-188`
**Plain English:** `svy_tabla_vars_segmentos` solo acepta `tbl_svy` o `survey.design2`; cualquier otro objeto detiene la función.
**Specification:**
  Given un data.frame plano
  When `svy_tabla_vars_segmentos(df, p1, sexo)`
  Then error "Se necesita un data.frame con diseno complejo (`tbl_svy` o `survey.design2`)."
  Given un `survey.design2`
  Then se convierte con `srvyr::as_survey_design` (`R/tablas_survey.R:252-271`)
**Parameters:** clases `tbl_svy`, `survey.design2`.
**Edge cases handled:** el genérico `tabla_vars_segmentos` despacha a `.data.frame` sin esta guarda.
**Confidence:** High

### RULE-011: Variable y segmento deben existir en el diseño
**Category:** Validation
**Priority:** P0
**Source:** `R/tablas_survey.R:32-37`
**Plain English:** Antes de tabular se verifica que la pregunta y el segmento existan en `.df$variables`.
**Specification:**
  Given un diseño con `p1` y `sexo`
  When `.var = "p2"`
  Then error "La variable 'p2' no existe en los datos."
  When `.segmento = "zona"`
  Then error "El segmento 'zona' no existe en los datos."
**Parameters:** —
**Edge cases handled:** `.var` y `.segmento` pueden ser la misma variable gracias a la columna interna `.desuc_segmento` (l.41).
**Confidence:** High

### RULE-012: Total y proporción con diseño complejo (IC xlogit)
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_survey.R:55-76`
**Plain English:** Para cada segmento × categoría se calculan `casos_unwt` (n sin ponderar), `casos` (`survey_total`, con SE) y `prop` (`survey_prop` con IC logit al nivel `level`).
**Specification:**
  Given un diseño ponderado, `vartype = c("ci", "se")` y `level = 0.95`
  When se tabula una categórica
  Then aparecen `prop`, `prop_low`, `prop_upp`, `prop_se`, `casos` y `casos_se`
**Parameters:** `level = 0.95`; `proportion = TRUE`; `prop_method = "xlogit"`; `.drop = FALSE`.
**Edge cases handled:** el NA de la pregunta es un nivel explícito y entra en el denominador; una celda vacía da `prop = 0` con low/upp NaN (verificado por el extractor).
**Confidence:** High

### RULE-013: `prop_val` con diseño complejo
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_survey.R:78-98`
**Plain English:** `prop_val` es igual al total ponderado de la categoría dividido por la suma de totales no missing del segmento. Se calcula a partir de los totales ya estimados y no tiene IC.
**Specification:**
  Given Sí = 60, No = 30, NS(9) = 10 y `miss = 9`
  Then `casos_val = 90`; `prop_val` Sí = 0,667, No = 0,333, NS = NA
  Given un segmento con `casos_val = 0`
  Then `prop_val = NA` en todas sus filas
**Parameters:** igual que RULE-003, con traducción código → etiqueta.
**Edge cases handled:** denominador 0 → NA.
**Confidence:** High

### RULE-014: Media con diseño complejo
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_survey.R:99-121`
**Plain English:** Para una numérica se calculan, por segmento, `casos` (total ponderado), `casos_val` (total de válidos) y `mean` (`survey_mean` de los válidos, con IC y SE).
**Specification:**
  Given x de 1 a 7 y 99, con `miss = 99`
  Then la media excluye el 99 y coincide con la media ponderada de los válidos (verificado por el extractor)
**Parameters:** `level = 0.95`; `na.rm = TRUE`.
**Edge cases handled:** los valores de `miss` pasan a NA antes de estimar.
**Confidence:** High

### RULE-015: Diferencia significativa por no traslape de IC
**Category:** Calculation
**Priority:** P0
**Source:** `R/tablas_survey.R:289-315`
**Plain English:** Dentro de cada segmento, una categoría tiene `diff_sig = TRUE` si su IC no se traslapa con el de alguna otra categoría del mismo segmento.
**Specification:**
  Given IC [0,30–0,50], [0,20–0,40] y [0,05–0,15]
  When `svy_diff_sig`
  Then `diff_sig` = TRUE, TRUE, TRUE
  Given una tabla sin columnas `_low`/`_upp`
  Then error "Se necesita el intervalo de confianza con variables '_upp' y '_low'"
**Parameters:** exactamente 2 columnas `_low`/`_upp`; las filas con `casos == 0` se excluyen (NA); se aplica por `segmento_cat` (l.134-139).
**Edge cases handled:** sin columna `casos`, se asume 1.
**Suspected defect:**
- Las categorías missing (NS, NA) también entran en la comparación.
- En variables numéricas hay una sola fila por segmento, así que `diff_sig` es siempre FALSE: nunca compara medias entre segmentos.
- Si `vartype` no incluye `"ci"`, la columna se omite sin aviso (l.134).
- El no traslape de IC es una prueba conservadora, no un test formal de diferencia.
**Confidence:** Medium — Pregunta SME: ¿`diff_sig` debe comparar categorías dentro de un segmento, o una misma categoría entre segmentos? ¿Hay que excluir las categorías missing?

## Margen de error (`R/helpers_moe.R`, código muerto: no exportado ni llamado)

### RULE-016: Corrección por población finita (MOE, código muerto)
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_moe.R:2-43`
**Plain English:** fpc = √((N − n)/(N − 1)); vale 1 si no hay N o N no es válido.
**Specification:**
  Given N = 1000 y n = 400
  Then fpc = 0,7749843
  Given N = c(NA, 1000, 300) y n = 400
  Then 1; 0,775; NA, con warning "Hay posiciones con N < n; se devuelve NA allí."
**Parameters:** reciclaje al largo mayor.
**Edge cases handled:** N NULL, NA, Inf o ≤ 1 → 1; N < n → NA con warning; `n` obligatorio.
**Confidence:** High

### RULE-017: Margen de error de una media (código muerto)
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_moe.R:54-83`
**Plain English:** MOE = crit × (sd/√n) × √deff × fpc; crit es t con n − 1 gl si `use_t` y n > 1, y z en otro caso (z = `qnorm(1 − (1 − conf)/2)`, l.47).
**Specification:**
  Given sd = 10 y n = 100
  Then MOE = 1,984217 (t) o 1,959964 (z)
  Given `moe_mean(sd = 2)` sin n
  Then error "Provide x OR sd and n."
**Parameters:** `conf = 0.95`; `deff = 1`; `use_t = TRUE`.
**Edge cases handled:** con `x`, n = cantidad de no NA y sd muestral; n < 2 con t → usa z, con warning.
**Confidence:** High

### RULE-018: Margen de error de una proporción, Wald (código muerto)
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_moe.R:89-113`
**Plain English:** MOE = z × √(p(1 − p)/n) × √deff × fpc, con p = 0,5 (peor caso) si p no se conoce.
**Specification:**
  Given n = 400 sin p
  Then MOE = 0,0490; con N = 1000, 0,0380
  Given p = 0,3, n = 1000 y deff = 1,5
  Then MOE = 0,0348
**Parameters:** `p = 0.5` por defecto; `conf = 0.95`; `deff = 1`.
**Edge cases handled:** con `x` y `n`, p = x/n; sin n → error. Siempre usa z.
**Suspected defect:** no valida que p ∈ [0, 1], que n > 0 ni que x ≤ n.
**Confidence:** High

## Nivel socioeconómico AIM 2023

### RULE-019: NSE: insumos de igual longitud
**Category:** Validation
**Priority:** P0
**Source:** `R/rec_nse_aim2023.R:78-86`
**Plain English:** Educación, ocupación y tramo de ingreso deben tener la misma longitud.
**Specification:**
  Given `.edu_jh` de largo 100 y `.tramo_ingreso` de largo 99
  Then error "Todas las variables deben tener la misma longitud."
**Parameters:** —
**Edge cases handled:** no hay reciclaje.
**Confidence:** High

### RULE-020: NSE: rangos válidos y recodificación de educación y ocupación
**Category:** Calculation
**Priority:** P0
**Source:** `R/rec_nse_aim2023.R:88-121`
**Plain English:** Educación (1–10) se lleva a 5 niveles y ocupación (1–9) a 6; el código 99 (NS/NR) de cualquier insumo produce un GSE NA.
**Specification:**
  Given edu = 11, o ocu = 10, o tramo = 8
  Then error "Hay códigos de '<var>' fuera del rango ... (AIM)."
  Given edu = 10, ocu = 9 y tramo = 7
  Then edu_psh = 5, ocu_psh = 6, ypce = 7 y GSE = AB
  Given 99 en cualquiera de los tres
  Then GSE = NA
**Parameters:** rango edu `c(1:10, 99)`, ocu `c(1:9, 99)`, ingreso `c(1:7, 99)`; `map_edu = c(1,1,2,3,3,4,4,4,5,5)` (l.108); `map_ocu = c(1,2,3,3,3,3,4,5,6,6)` (l.115).
**Edge cases handled:** NA pasa la validación y produce NA; largos distintos → RULE-019.
**Suspected defect:**
- La documentación dice que edu va de 1 a 5 y ocu de 1 a 6 (l.53-54), pero el código espera los códigos crudos y los vuelve a mapear. Si se entregan códigos ya en escala AIM, el resultado es incorrecto (edu = 5 pasaría a 3).
- `map_ocu` tiene un 10.º elemento inalcanzable.
- `residentes` aparece en la descripción pero no es parámetro.
- `tabla_ypce` (l.128-132) es código muerto: el YPCE se toma igual al tramo.
**Confidence:** Medium — Pregunta SME: ¿el tramo ya es el YPCE (ingreso per cápita equivalente), o hay que calcularlo con el número de residentes según el manual AIM? ¿La ocupación del cuestionario tiene 9 o 10 categorías?

### RULE-021: NSE: matriz GSE AIM 2023
**Category:** Calculation
**Priority:** P0
**Source:** `R/rec_nse_aim2023.R:138-192`
**Plain English:** El GSE sale de una tabla de búsqueda educación (1–5) × ocupación (1–6) × YPCE (1–7), con 7 grupos ordenados E < D < C3 < C2 < C1b < C1a < AB.
**Specification:** columnas Y1…Y7 por combinación educación/ocupación:
```
e1o1 E E D C3 C3 C2 C2    | e1o2 E D D C3 C3 C2 C2    | e1o3 E D D C3 C2 C2 C2    | e1o4 E D D C3 C2 C2 C2
e1o5 E D C3 C3 C2 C2 C1b  | e1o6 D D C3 C2 C2 C1b C1b | e2o1 E E D C3 C3 C2 C2    | e2o2 E D D C3 C2 C2 C2
e2o3 E D D C3 C2 C2 C2    | e2o4 E D C3 C3 C2 C2 C1b  | e2o5 E D C3 C3 C2 C1b C1b | e2o6 D D C3 C2 C1b C1b C1b
e3o1 E D D C3 C2 C2 C2    | e3o2 E D D C3 C2 C2 C2    | e3o3 E D C3 C3 C2 C2 C1b  | e3o4 E D C3 C3 C2 C2 C1b
e3o5 D D C3 C2 C2 C1b C1b | e3o6 D C3 C3 C2 C1b C1b C1a | e4o1 E D C3 C3 C2 C2 C1b | e4o2 D D C3 C3 C2 C1b C1b
e4o3 D D C3 C2 C2 C1b C1b | e4o4 D D C3 C2 C2 C1b C1a | e4o5 D C3 C3 C2 C1b C1b C1a | e4o6 D C3 C2 C2 C1b C1a C1a
e5o1 D D C3 C2 C2 C1b C1b | e5o2 D D C3 C2 C1b C1b C1b | e5o3 D C3 C3 C2 C1b C1b C1b | e5o4 D C3 C2 C2 C1b C1b C1a
e5o5 D C3 C2 C2 C1b C1a C1a | e5o6 C3 C3 C2 C1b C1a C1a AB
```
  Given edu crudo 3 (→ 2), ocu 1 (→ 1) y tramo 4
  Then GSE = C3 (código labelled 3)
**Parameters:** salida labelled 1–7, o factor ordenado con `factor = TRUE`.
**Edge cases handled:** una combinación ausente da NA.
**Confidence:** Medium — Pregunta SME: validar las 210 celdas contra la matriz GSE del manual AIM 2023.

### RULE-022: NSE: asignación del GSE a cada fila
**Category:** Calculation
**Priority:** P0
**Source:** `R/rec_nse_aim2023.R:197-219`
**Plain English:** Cada persona debe recibir el GSE de su propia combinación, en el mismo orden de entrada.
**Specification:**
  Given las entradas (1,1,1), (10,9,7), (1,1,1), (10,9,7)
  When `rec_nse_aim2023(...)`
  Then lo esperado es E, AB, E, AB
  Y hoy devuelve E, E, AB, AB (verificado)
**Parameters:** `merge(all.x = TRUE, sort = FALSE)`.
**Edge cases handled:** combinación ausente → NA.
**Suspected defect:** **crítico.** `merge()` agrupa las filas con la misma clave y manda al final las que no coinciden. La columna `id` (l.198) nunca se usa para reordenar. En 500 filas aleatorias, 415 quedaron desalineadas sin NA y 344 con NA. Cualquier GSE asignado a una base queda en las personas equivocadas, sin aviso. Arreglo: reordenar por `id` o usar `match()`.
**Confidence:** High — reproducido por la sesión principal y por dos extractores.

## Recodificación

### RULE-023: Motor de recodificación por reglas (`rec_num`)
**Category:** Calculation
**Priority:** P1
**Source:** `R/rec_variables.R:5-44`
**Plain English:** Las reglas tienen la forma `"a:b = v; c,d = v; else = v"`; los rangos son inclusivos, gana la primera regla que coincide, y `else` no toca los NA.
**Specification:**
  Given `c(1, 3, 5, NA, 7)` y `"1:2 = 1; 3 = 2; 4:5 = 3; else = 9"`
  Then 1, 2, 3, NA, 9
  Given la regla `"1:2 = "`
  Then error "Regla de recodificación inválida: '1:2 ='"
**Parameters:** separadores `;`, `=`, `:` y `,`.
**Edge cases handled:** sin `else`, un valor no cubierto queda NA; un decimal que cae entre rangos va a `else`.
**Suspected defect:** un lado derecho no numérico (`"1:2 = a"`) produce NA con solo un warning de coerción; el lado izquierdo no se valida.
**Confidence:** High

### RULE-024: Likert 5 a 3
**Category:** Calculation
**Priority:** P1
**Source:** `R/rec_variables.R:78-84`
**Plain English:** 1–2 pasan a 1, 3 a 2, 4–5 a 3 y cualquier otro valor a 9; se conserva el label de la variable.
**Specification:**
  Given 1, 2, 3, 4, 5, 6, 99, NA, 2.5 y 0
  Then 1, 1, 2, 3, 3, 9, 9, NA, 9, 9
**Parameters:** `"1:2 = 1; 3 = 2; 4:5 = 3; else = 9"`; `labels` opcional.
**Edge cases handled:** NA se mantiene.
**Confidence:** High

### RULE-025: Notas 7 a 3
**Category:** Calculation
**Priority:** P1
**Source:** `R/rec_variables.R:109-115`
**Plain English:** 1–4 pasan a 1, 5 a 2, 6–7 a 3 y cualquier otro valor a 9.
**Specification:**
  Given 1, 4, 4.5, 5, 6, 7, 8 y NA
  Then 1, 1, 9, 2, 3, 3, 9, NA
**Parameters:** `"1:4 = 1; 5 = 2; 6:7 = 3; else = 9"`.
**Edge cases handled:** —
**Suspected defect:** las notas con decimales entre 4 y 5 (p. ej. 4,5) quedan como 9.
**Confidence:** High

### RULE-026: Recodificación de labelled por lista
**Category:** Calculation
**Priority:** P1
**Source:** `R/rec_labelled.R:48-81`
**Plain English:** Cada elemento de la lista se nombra `"valor-Etiqueta"` y contiene los códigos de origen; gana la primera categoría que contenga el valor.
**Specification:**
  Given 1, 2, 3, 4, 5, NA y la lista `"1-AB" = 1:2, "2-C" = 3, "3-DE" = 4:5, "99-NA" = NA`
  Then 1, 1, 2, 3, 3, 99, con etiquetas
  Given el valor 7, o un NA sin entrada NA en la lista
  Then error "Result must be length 1, not 0." (verificado)
**Parameters:** regex `(\d*)-(.*)` sobre los nombres.
**Edge cases handled:** NA se recodifica solo si la lista trae una entrada `= NA`.
**Suspected defect:** no hay valor por defecto: cualquier valor no mapeado aborta con un error críptico de purrr. Los nombres sin el formato "N-…" dan NA silenciosos.
**Confidence:** High

### RULE-027: Invertir niveles de factor
**Category:** Calculation
**Priority:** P1
**Source:** `R/rev_niveles.R:30-49`
**Plain English:** Sin `niveles_inv` se invierten todos los niveles; con `niveles_inv`, esos van primero en orden inverso y los demás después.
**Specification:**
  Given niveles a, b, c, NS y `niveles_inv = c("a", "b", "c")`
  Then el orden queda c, b, a, NS
**Parameters:** `niveles_inv`.
**Edge cases handled:** se conserva el atributo `label`.
**Confidence:** High

### RULE-028: Invertir valores labelled/numéricos
**Category:** Calculation
**Priority:** P1
**Source:** `R/rev_niveles.R:54-104`
**Plain English:** Los valores dentro de `rango_inv = [lo, hi]` deben invertirse como `lo + hi − val`, junto con sus etiquetas; los valores fuera del rango no cambian.
**Specification:**
  Given un labelled 2, 3, 4, 5
  Then lo esperado es 5, 4, 3, 2; hoy devuelve 4, 3, 2, 1, con etiquetas en valores que no existían (verificado)
  Given `c(1, 2, 3, 4, 5, 9)` y `rango_inv = c(1, 5)`
  Then 5, 4, 3, 2, 1, 9
**Parameters:** `rango_inv` (por defecto `range(x)`).
**Edge cases handled:** valores fuera del rango.
**Suspected defect:**
- La fórmula usada es `hi + 1 − val`: solo es correcta cuando lo = 1.
- Un NA en x hace que `range(x)` sea NA, y todo el resultado queda NA.
- Si un extremo del rango no aparece en los datos, las posiciones dan NA.
- El rango por defecto incluye los códigos missing (9, 99), que también se invierten.
- La clase resultante es `"haven_labelled"` sin `vctrs_vctr`/`double` (l.112).
**Confidence:** High — reproducido.

### RULE-029: `rev_niveles` por defecto invierte elementos
**Category:** Calculation
**Priority:** P2
**Source:** `R/rev_niveles.R:23-25`
**Plain English:** Para tipos sin método propio (p. ej. character) se invierte el orden de los elementos del vector, no de las categorías.
**Specification:**
  Given `c("a", "b", "c")`
  Then `c("c", "b", "a")`
**Parameters:** —
**Edge cases handled:** —
**Suspected defect:** los datos se desalinean de sus filas.
**Confidence:** Medium — Pregunta SME: ¿un character debería tratarse como factor?

### RULE-030: Disposición final de casos AAPOR
**Category:** Lifecycle
**Priority:** P0
**Source:** `R/rec_codigos_aapor.R:41-66`
**Plain English:** El código de disposición final de cada caso se agrupa por decena en I(11), P(12), R(21), NC(22), O(23), UH(31) y OH(39), y por centena en NE(40, códigos 400–499). Todo lo demás queda NA.
**Specification:**
  Given 110, 120, 211, 225, 236, 318, 390, 463, 500, NA, 2111 y 2112
  When `rec_cdf()`
  Then 11, 12, 21, 22, 23, 31, 39, 40, NA, NA, NA, NA (verificado); el resultado es `haven_labelled`
**Parameters:** etiquetas "I - Entrevistas Completas", "P - Entrevistas Parciales", "R - Rechazos", "NC - No Contacto", "O - Otros, No Responde", "UH - Elegibilidad Desconocida", "OH - Elegibilidad Desconocida, Otros", "NE - No Elegible" (l.56-63). Tabla de referencia Casen 2015 en roxygen.
**Edge cases handled:** sin default en `case_when`: lo no reconocido queda NA sin aviso.
**Suspected defect:**
- La documentación lista 2111 y 2112 como rechazos, pero `2111 %/% 10 = 211`: quedan NA y se pierden rechazos en las tasas de respuesta.
- Los códigos 32x–38x (otra elegibilidad desconocida) quedan NA.
- La etiqueta "OH" difiere del estándar AAPOR "UO".
- La documentación dice que devuelve factor; devuelve labelled.
**Confidence:** Medium — Pregunta SME: ¿2111/2112 deben contar como Rechazo (21)? ¿Existen 32x–38x en las bases DESUC? ¿"OH" es convención interna o debe ser "UO"?

### RULE-031: Factor con niveles en orden de `case_when`
**Category:** Calculation
**Priority:** P2
**Source:** `R/fct_case_when.R:36-60`
**Plain English:** Igual que `case_when`, pero devuelve un factor cuyos niveles siguen el orden de los lados derechos (o de sus niveles si son factores), con etiqueta opcional.
**Specification:**
  Given región 15 → "Norte", 5 → "Centro", 13 → "RM", 8 → "Sur"
  Then los niveles son Norte, Centro, RM, Sur (no alfabéticos)
**Parameters:** `label`.
**Edge cases handled:** un lado derecho factor aporta sus niveles en orden.
**Suspected defect:** sin argumentos, `1:arg_len` itera sobre `1:0` y falla; el lado derecho se evalúa dos veces; los casos no cubiertos quedan NA sin aviso.
**Confidence:** High

### RULE-032: `varnames_to_label` exige al menos una variable
**Category:** Validation
**Priority:** P2
**Source:** `R/varnames_to_label.R:56-57`
**Plain English:** Debe haber al menos una columna que calce con `pattern_detect`.
**Specification:**
  Given ninguna columna que calce
  Then error de `stopifnot`: "sum(var_detect_l) > 0 is not TRUE"
**Parameters:** `pattern_detect`.
**Edge cases handled:** —
**Confidence:** High

## RUT

### RULE-033: Edad estimada desde el RUT
**Category:** Calculation
**Priority:** P1
**Source:** `R/edad_rut.R:29-78`
**Plain English:** El año decimal de nacimiento se estima como `rut × 3,3363697569700348e-06 + 1932,2573852507373`; la edad es `floor(días/365,25)` hasta la fecha de referencia.
**Specification:**
  Given un RUT de 20 millones y la fecha 2024-01-31
  Then nacimiento ≈ 1999,38 y edad = 24
  Given un RUT de 5 millones
  Then edad = 75
**Parameters:** pendiente `3.3363697569700348e-06`; intercepto `1932.2573852507373`; 365,25 días por año.
**Edge cases handled:**
- Si todos los RUT son NA, devuelve NA; un RUT NA da NA.
- Un nacimiento estimado posterior a la referencia da edad 0.
- `fecha_referencia` se recicla, con warning si los largos no calzan.
**Suspected defect:** una `fecha_referencia` NA aborta con error en `if`. No se valida que el RUT venga sin dígito verificador: un RUT con DV concatenado (×10) da edad 0 en silencio. El cálculo es fila a fila con `mapply`.
**Confidence:** Medium — Pregunta SME: ¿se validaron los coeficientes con datos DESUC? ¿Qué edad debe tener un RUT de persona extranjera (≥ 1e8)?

### RULE-034: Consulta de RUT sin validación ni control de error
**Category:** Validation
**Priority:** P1
**Source:** `R/rut_informacion.R:24-43`
**Plain English:** El RUT se envía tal cual al servicio de Registro Civil de `servicios-prd.mercadopublico.cl` y se devuelve el JSON, sin ninguna guarda.
**Specification:**
  Given un RUT mal formado, o el servicio responde 500
  Then no se lanza error: el cuerpo de error se parsea como si fuera un resultado, o falla `resp_body_json` si no es JSON
**Parameters:** formato esperado según la documentación (no el código): sin puntos, con guion y DV.
**Edge cases handled:** ninguno.
**Suspected defect:** `req_error(is_error = \(resp) FALSE)` (l.34) silencia todo error HTTP. No se validan el formato ni el DV. `cat()` imprime el RUT en consola (PII en logs). Ver SEC-001/002/003 en ASSESSMENT.md.
**Confidence:** High

## SurveyToGo

### RULE-035: Fecha para filtros de SurveyToGo
**Category:** Calculation
**Priority:** P1
**Source:** `R/sg_date.R:26-66`
**Plain English:** Una Date se convierte a `YYYY-MM-DDT00:00:00.0000000±HH:MM` ("mañana") o a `T23:59:59.9990000` ("tarde"); un POSIXct conserva su hora con 7 decimales en los segundos.
**Specification:**
  Given `as.Date("2024-08-26")`, `hora = "tarde"` y la zona −04:00
  Then "2024-08-26T23:59:59.9990000-04:00"
  Given `"2024-08-26"` (character)
  Then error "'date' debe ser un objeto de tipo Date o POSIXct."
  Given `hora = "noche"`
  Then error "'hora' debe ser 'mañana' o 'tarde'."
**Parameters:** "mañana" = 00:00:00.0000000; "tarde" = 23:59:59.9990000.
**Edge cases handled:** con POSIXct se ignora `hora`; `hora` con más de un valor da error.
**Suspected defect:**
- Con una Date, el offset sale de `Sys.time()` (l.50) y no de la fecha pedida. En America/Santiago, las fechas del otro período de horario de verano quedan corridas 1 hora (verificado).
- La l.44 es código muerto.
- `%OS70` trunca las fracciones de segundo (0,123 → .1229990).
- El mensaje de error con "mañana" depende del locale y hace fallar `test-sg_date.R:35` en locale C.
**Confidence:** Medium — Pregunta SME: ¿qué zona horaria espera SurveyToGo para los filtros de fecha?

### RULE-036: SurveyToGo: tipos de contenido permitidos
**Category:** Validation
**Priority:** P1
**Source:** `R/sg_get.R:37-49`
**Plain English:** `type` debe ser `application/json`, `text/xml` o `text/csv`; si se omite, se usa JSON.
**Specification:**
  Given `type = "text/html"`
  Then error "\"type\" must be one of: ..."
  Given `type` omitido
  Then se envía `Accept: application/json`
**Parameters:** los 3 tipos.
**Edge cases handled:** la omisión de `type`.
**Suspected defect:** la validación `sum(%in%) == length` acepta varios tipos a la vez, que pasan al header `Accept`. Si se omite `api_operation`, `type` queda como vector de 3 y pasa la validación.
**Confidence:** High

### RULE-037: SurveyToGo: estados de respuesta
**Category:** Lifecycle
**Priority:** P1
**Source:** `R/sg_get.R:78-117`
**Plain English:** Un fallo HTTP produce un error que nombra la operación; un tipo de contenido conocido se parsea; uno desconocido devuelve NULL con warning.
**Specification:**
  Given `SimpleExport` falla con HTTP 401
  Then error "Error: falló la consulta a SurveyToGo 'SimpleExport': <mensaje original>"
  Given content-type `application/json` o `application/octet-stream`
  Then lista (octet-stream se parsea como JSON)
  Given `text/xml`
  Then `xml_document`; con `text/csv`, data.frame vía `read.csv`
  Given `text/html`
  Then warning "...tipo de contenido no soportado ('text/html'); se devuelve NULL." y NULL invisible
**Parameters:** host `https://api.dooblo.net/newapi/<operación>`; autenticación básica `"<api_key>/<user>"` (credenciales no registradas).
**Edge cases handled:** la condición original no se arrastra (solo el mensaje).
**Confidence:** High

### RULE-038: SurveyToGo: límite de tasa y reintentos
**Category:** Policy
**Priority:** P1
**Source:** `R/sg_get.R:57-70`
**Plain English:** Las solicitudes a SurveyToGo se limitan a 2 por segundo y se reintentan hasta 5 veces en total.
**Specification:**
  Given 10 lotes consecutivos
  When `sg_get_data()`
  Then salen a no más de 2/s, cada uno con hasta 5 intentos ante errores transitorios
**Parameters:** `rate = 2`; `max_tries = 5`; el criterio de transitorio (429/503) y el backoff son los defaults de httr2.
**Edge cases handled:** agotados los reintentos, aplica RULE-037.
**Confidence:** High

### RULE-039: SurveyToGo: descarga en lotes de 99 entrevistas
**Category:** Policy
**Priority:** P1
**Source:** `R/sg_get_data.R:29-79`
**Plain English:** Los IDs de entrevista se agrupan de a 99 como máximo (`ceiling(i/99)`), con una llamada por grupo; solo `SimpleExport` combina los resultados.
**Specification:**
  Given 250 IDs y `api_operation = "SimpleExport"`
  Then 3 llamadas con 99, 99 y 52 IDs en `subjectIDs`, y una lista aplanada de los `Subjects`
  Given `api_operation = "OperationData"`
  Then una lista de 3 respuestas sin combinar
  Given `api_operation = "Surveys"`
  Then error "\"api_operation\" must be one of: ..."
**Parameters:** lote 99; operaciones `SimpleExport` (por defecto) y `OperationData`; `type` por defecto `"application/json"`.
**Edge cases handled:** `api_operation` omitido → `SimpleExport`.
**Suspected defect:**
- Se acepta `c("SimpleExport", "OperationData")`, y luego `if` (l.73) falla con "the condition has length > 1".
- `as.integer` convierte en silencio los IDs inválidos en NA y envía "NA".
- `@return` dice data.frame, pero devuelve una lista.
- Con `text/csv`, `pluck('Subjects')` no tiene sentido.
**Confidence:** High — Pregunta SME (contrato): ¿`OperationData` también debe combinarse en una sola tabla?

## Alchemer

### RULE-040: Alchemer: validación previa de credenciales, IDs y paginación
**Category:** Validation
**Priority:** P1
**Source:** `R/alchemer_functions.R:206-250`
**Plain English:** Antes de llamar a la API se exige:
- credenciales no vacías;
- `survey_id` y `campaign_id` numéricos de largo 1;
- `results_per_page` en (0, 500];
- `page` igual a "all" o un número positivo.
**Specification:**
  Given `ALCHEMER_API_SECRET` vacía
  Then error "...no pueden estar vacías. Revisa tus variables de entorno." sin tocar la red
  Given `results_per_page = 600`
  Then error "...entre 1 y 500."
  Given `page = 0` o `page = "todas"`
  Then error "'page' debe ser la cadena \"all\" o un número entero positivo."
  Given `survey_id = "123"`
  Then error "'survey_id' debe ser un único valor numérico."
**Parameters:** máximo 500 por página (API v5); valores por defecto 500 y `"all"`; credenciales desde las variables de entorno `ALCHEMER_API_KEY` y `ALCHEMER_API_SECRET` (valores no registrados).
**Edge cases handled:** IDs vectoriales; `page` vectorial.
**Suspected defect:** se aceptan no enteros (`page = 1.5`, `results_per_page = 2.5`), NaN, Inf y negativos en los IDs. Con NA o largo > 1, la validación de credenciales da un error de R no amigable.
**Confidence:** High

### RULE-041: Alchemer: paginación completa (`page = "all"`)
**Category:** Lifecycle
**Priority:** P1
**Source:** `R/alchemer_functions.R:254-320`
**Plain English:** Con una página numérica se trae solo esa página. Con "all":
- se pide la página 1;
- si `total_count = 0`, se devuelve tal cual;
- si no, se piden las páginas 2..`total_pages` y se concatena `data`.
Al final se marca `page = "all"` y `results_per_page = total_count`.
**Specification:**
  Given `page = 3`
  Then 1 GET con `page=3`, respuesta sin modificar
  Given `total_count = 1200`, `total_pages = 3` y 500 por página
  Then 3 GET y `data` con 1.200 registros
  Given `total_pages = 1` y `total_count = 40`
  Then 1 GET; `page = "all"`, `results_per_page = 40`
**Parameters:** base `https://api.alchemer.com/v5`; endpoints `survey/{id}/surveyresponse` y `survey/{id}/surveycampaign/{cid}/surveycontact`.
**Edge cases handled:** respuesta vacía; una sola página.
**Suspected defect:**
- Las páginas 2..n no se revisan con `result_ok`: una página fallida aporta `data = NULL` y el resultado queda incompleto en silencio.
- No se valida `length(data) == total_count`.
- Si falta `total_count`, `if (NULL == 0)` falla con un error críptico.
- No hay retry ni throttle (a diferencia de RULE-038).
- Las credenciales van en el query string (SEC-004).
**Confidence:** High (en el código; no probado contra la API)

### RULE-042: Alchemer: error de API solo detectado en modo "all"
**Category:** Lifecycle
**Priority:** P1
**Source:** `R/alchemer_functions.R:275-292`
**Plain English:** Si Alchemer responde HTTP 200 con `result_ok = FALSE`, la función se detiene con el mensaje de la API, pero solo cuando `page = "all"`.
**Specification:**
  Given `page = "all"` y la página 1 con `result_ok = FALSE` y `message = "Invalid survey"`
  Then error "Error: la API de Alchemer rechazó la consulta (survey/123/surveyresponse): Invalid survey"
  Given `page = 1` y `result_ok = FALSE`
  Then se devuelve la respuesta sin error
**Parameters:** campos `result_ok` y `message`.
**Edge cases handled:** sin `message`, el texto termina en "sin mensaje.".
**Suspected defect:** con página numérica no hay manejo de error.
**Confidence:** High

## Geografía de Chile

### RULE-043: Orden de regiones de norte a sur
**Category:** Calculation
**Priority:** P1
**Source:** `R/region_orden.R:18-47`
**Plain English:** El código de región (1–16) se convierte en un factor ordenado de norte a sur: 15, 1, 2, 3, 4, 5, 13, 6, 7, 16, 8, 9, 14, 10, 11, 12.
**Specification:**
  Given 1, 13, 5 y 15
  Then Tarapacá, Metropolitana, Valparaíso y Arica y Parinacota, con niveles en orden geográfico
  Given 17
  Then NA, sin warning (verificado)
**Parameters:** vector `reg_num`; 16 regiones hardcodeadas.
**Edge cases handled:** con `as.factor = FALSE` devuelve labelled.
**Suspected defect:** un código desconocido queda NA sin aviso (a diferencia de RULE-044); con `as.factor = FALSE`, el 17 se conserva. La lista no sale de `regiones_y_comunas`: hay dos fuentes de verdad.
**Confidence:** High

### RULE-044: Comuna desde CUT, en orden geográfico
**Category:** Calculation
**Priority:** P1
**Source:** `R/comuna_orden.R:25-54`
**Plain English:** El CUT comunal (numérico o texto con ceros a la izquierda) se convierte en el nombre de la comuna, ordenado de norte a sur según `regiones_y_comunas$comuna18`. Un CUT desconocido genera un warning y queda NA.
**Specification:**
  Given `"01101"`
  Then se trata como 1101 → Iquique
  Given `c("01101", 99999)`
  Then warning "CUT comunal no reconocido, se convertirá(n) a NA: 99999"; con `as.factor = TRUE`, Iquique, NA
**Parameters:** columna `comuna18` (346 comunas).
**Edge cases handled:** ceros a la izquierda; un NA de entrada se mantiene sin warning.
**Suspected defect:**
- Con `as.factor = FALSE`, el 99999 se conserva en el labelled, contra el warning y la documentación (verificado).
- Un texto no numérico se vuelve NA con warning de coerción, no como "CUT no reconocido".
- Los CUT anteriores a la creación de Ñuble (2018) quedan NA.
**Confidence:** High

## Educación (códigos MINEDUC)

### RULE-045: Factor de códigos de enseñanza MINEDUC
**Category:** Calculation
**Priority:** P1
**Source:** `R/fct_educacion.R:15-71`
**Plain English:** Cada código COD_ENSE recibe su descripción oficial como nivel de factor.
**Specification:**
  Given los códigos 460 y 461
  Then ambos reciben la misma etiqueta y el factor queda con 40 niveles, no con los 44 documentados
**Parameters:** códigos 0, 10, 110, …, 963 (hardcodeados; no se lee `codigos_ensenanza`).
**Edge cases handled:** un código no listado da NA.
**Suspected defect:** 460/461, 560/561, 660/661 y 760/761 tienen etiquetas idénticas y `factor()` fusiona sus niveles. `data-raw/codigos_ensenanza.csv` trae las mismas etiquetas duplicadas.
**Confidence:** Medium — Pregunta SME: ¿cuál es la descripción oficial MINEDUC de 461, 561, 661 y 761? ¿La fusión es intencional?

### RULE-046: Clasificación de educación especial
**Category:** Calculation
**Priority:** P1
**Source:** `R/fct_educacion.R:105-123`
**Plain English:** El código 214 es "Educación especial Trastornos del Lenguaje"; 211–299 es "Educación especial"; todo lo demás es "No".
**Specification:**
  Given 214, 211, 250, 299, 300 y NA
  Then TEL, Especial, Especial, Especial, No, No (verificado)
**Parameters:** 214 tiene prioridad; rango `211:299`.
**Edge cases handled:** —
**Suspected defect:** un NA se clasifica como "No" e infla esa categoría. Los códigos inexistentes de 220 a 298 cuentan como especial. `case_match` está superseded en dplyr 1.2.
**Confidence:** Medium — Pregunta SME: ¿un NA debe quedar como NA?

### RULE-047: Detección de educación de adultos
**Category:** Calculation
**Priority:** P1
**Source:** `R/fct_educacion.R:309-317`
**Plain English:** Un código de enseñanza es de adultos si su penúltimo dígito es 6, tras rellenar con ceros a 4 dígitos.
**Specification:**
  Given 160, 963, 110, 0 y 1060
  Then TRUE, TRUE, FALSE, FALSE, TRUE
  Given `"160"` (character) o `160.5`
  Then error de `sprintf` "invalid format '%04d'" (verificado)
  Given `factor(160)`
  Then FALSE, porque usa el código interno del factor (verificado)
**Parameters:** formato `%04d`; regex `.*6.$`.
**Edge cases handled:** —
**Suspected defect:** la documentación dice que acepta cadenas, pero con character da error. Un NA da FALSE en vez de NA.
**Confidence:** Medium — Pregunta SME: ¿hay códigos de adultos que no sigan el patrón x6x?

### RULE-048: Otros factores MINEDUC
**Category:** Calculation
**Priority:** P2
**Source:** `R/fct_educacion.R:140-292`
**Plain English:** Asignaciones fijas de código a etiqueta:
- COD_ENSE2: 1–8
- COD_ENSE3: 1–7
- COD_DEPE2: 1–5 (Municipal, Subvencionado, Part. Pagado, Adm. Delegada, SLE)
- ENS: 1–13
- RURAL_RBD: 0 = Urbano, 1 = Rural
**Specification:**
  Given COD_DEPE2 = 5
  Then "SLE"
**Parameters:** las listas citadas.
**Edge cases handled:** un valor fuera de la lista da NA.
**Suspected defect:** la documentación de `edu_fct_ens` cita la variable `COD_DEPE2` (error de copia).
**Confidence:** High

## Helpers de variables

### RULE-049: Desplazamiento de no respuesta (`shift_missing`)
**Category:** Policy
**Priority:** P1
**Source:** `R/helpers_variables.R:22-55`
**Plain English:** En preguntas de menciones sucesivas, si la primera mención es missing (77, 88, 99 o NA), toma el valor de la segunda y la segunda queda NA; sin segunda variable, la primera queda NA.
**Specification:**
  Given (p1, p2) = (88, 3), (2, 5) y (NA, 4)
  When `shift_missing(df, p1, p2)`
  Then (3, NA), (2, 5) y (4, NA)
  Given solo `.var1` con (99, 1)
  Then (NA, 1)
**Parameters:** `missing = c(77L, 88L, 99L)`, más NA siempre.
**Edge cases handled:** `.var2` opcional.
**Suspected defect:** es un solo paso: si p2 también es missing (p. ej. 99), p1 recibe ese código y no se encadena a p3. Asigna `NA_integer_` incluso en columnas labelled o character.
**Confidence:** Medium — Pregunta SME: ¿77/88/99 son los códigos institucionales de NS/NR/No aplica en todas las encuestas DESUC? ¿Se espera un desplazamiento en cascada para más de 2 menciones?

### RULE-050: Reescalar a N dígitos enteros
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_variables.R:165-169`
**Plain English:** `x / 10^(floor(log10|x|) − digits + 1)` deja x con `digits` dígitos enteros.
**Specification:**
  Given 0,1234, 1234 y −12345, con `digits = 3`
  Then 123,4, 123,4 y −123,45
**Parameters:** `digits = 2` por defecto.
**Edge cases handled:** negativos, con `abs`.
**Suspected defect:** x = 0 da NaN.
**Confidence:** High

### RULE-051: Orden de preguntas según una categoría
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_variables.R:209-239`
**Plain English:** Las preguntas se ordenan por el valor máximo de `.val` en la categoría `cat_orden`; el resto de las categorías cuenta como 0.
**Specification:**
  Given la pregunta A con "Muy de acuerdo" = 0,6 y la pregunta B con 0,4
  Then A queda antes que B
**Parameters:** `.desc = FALSE`.
**Edge cases handled:** —
**Suspected defect:** con valores negativos gana el 0; un NA propaga NA.
**Confidence:** High

### RULE-052: Validación de correo electrónico
**Category:** Validation
**Priority:** P2
**Source:** `R/helpers_variables.R:191-195`
**Plain English:** Devuelve TRUE si el texto contiene una dirección con forma usuario@dominio (patrón tipo RFC 5322).
**Specification:**
  Given "a@b.cl"
  Then TRUE; con "ab.cl", FALSE
  Given "A@B.CL"
  Then FALSE; con "x a@b.cl", TRUE (verificado)
**Parameters:** el regex de la l.192.
**Edge cases handled:** —
**Suspected defect:** el patrón no está anclado y distingue mayúsculas.
**Confidence:** High

### RULE-053: Texto entre paréntesis
**Category:** Calculation
**Priority:** P2
**Source:** `R/helpers_variables.R:135-142`
**Plain English:** Extrae el texto entre "(" y ")" y quita espacios; sin paréntesis, devuelve el original.
**Specification:**
  Given "P1 (Confianza) Gobierno"
  Then "Confianza"
**Parameters:** —
**Edge cases handled:** se conservan los nombres del vector.
**Confidence:** High

## Salida y formato

### RULE-054: Formato de dinero y números
**Category:** Calculation
**Priority:** P2
**Source:** `R/format_print.R:9-22`
**Plain English:** El número se redondea a `digits` y se formatea con "." de miles y "," decimal, con prefijo "CLP ", "$ " o ninguno.
**Specification:**
  Given 1234,5678 y `digits = 2`
  Then "1.234,57"
  Given 2,5 con `format_dinero`
  Then "$ 2"
**Parameters:** `digits = 0`; `scientific = FALSE`.
**Edge cases handled:** NA se muestra como "$ NA".
**Suspected defect:** `format()` sobre un vector rellena con espacios al mismo ancho (`format_clp(c(1, 1e6))` → "CLP         1"); `round()` redondea al par.
**Confidence:** High

### RULE-055: Frecuencias con etiquetas truncadas
**Category:** Calculation
**Priority:** P2
**Source:** `R/output_print.R:19-52`
**Plain English:** Frecuencia de cada valor observado o etiquetado, con `raw.prc = round(100 × frq/N, 2)` (N incluye NA), `cum.prc` acumulado sin la fila NA, y etiquetas truncadas a 50 caracteres.
**Specification:**
  Given 1, 1, 2 y NA
  Then `raw.prc` = 50, 25, 25 y `cum.prc` = 50, 75, NA
**Parameters:** `width = 50`; ellipsis "...".
**Edge cases handled:** etiquetas sin casos con frecuencia 0.
**Confidence:** High

### RULE-056: Reparto de tabla en columnas
**Category:** Calculation
**Priority:** P2
**Source:** `R/output_print.R:134-145`
**Plain English:** Se agrega una fila de totales y cada fila i va a la columna `ceiling(i/n × ncols)`.
**Specification:**
  Given 10 filas más el total y `ncols = 2`
  Then grupos de 5 y 6 filas
**Parameters:** `ncols = 2`.
**Edge cases handled:** —
**Suspected defect:** si los grupos tienen distinto tamaño, `bind_cols` falla con "Can't recycle"; también falla con menos filas que `ncols` (verificado por el extractor).
**Confidence:** High

### RULE-057: Formato numérico de tablas DESUC
**Category:** Policy
**Priority:** P2
**Source:** `R/output_print.R:79-114`
**Plain English:** Las tablas se muestran con 1 decimal, "," decimal, "." de miles y letra 8.
**Specification:**
  Given 1234,56
  Then "1.234,6"
**Parameters:** `digits = 1`; `font_size = 8`.
**Edge cases handled:** —
**Confidence:** High

### RULE-058: Gráfico de 3 niveles: requisitos y etiquetas
**Category:** Validation
**Priority:** P2
**Source:** `R/graficos_output.R:72-166`
**Plain English:** La tabla debe tener `pregunta_lab`, `prop` y `pregunta_cat`. Con 4 o más niveles hay que declarar `missing`, que se suma y se muestra aparte. Las etiquetas de barra son |round(prop × 100)|.
**Specification:**
  Given una tabla sin `prop`
  Then error "No están presentes en tab alguna de las variables ..."
  Given los niveles Acuerdo, Neutral, Desacuerdo, NS y `missing = NULL`
  Then error "4 niveles o más en pregunta_cat sin missing explícito"
  Given `prop = −0,1`
  Then la etiqueta dice "10"
**Parameters:** colores `#ec363e`, `#dba008` y `#0b5ed6`; `y_na = 1.1`; `x_na = 0.6`.
**Edge cases handled:** un prop missing NA se muestra como 0.
**Suspected defect:** con `pregunta_cat` character, `droplevels` falla (verificado). Con `missing` declarado, no se verifica que queden exactamente 3 niveles. La fuente por defecto es 'Roboto' y la documentación dice 'Calibre'.
**Confidence:** High

### RULE-059: Corrector ortográfico (distancia ≤ 2)
**Category:** Calculation
**Priority:** P2
**Source:** `R/rec_ortografia.R:21-42`
**Plain English:** Propone la palabra más frecuente del corpus cuya distancia de Levenshtein sea ≤ min(distancia mínima, 2); si no hay ninguna, deja la palabra original.
**Specification:**
  Given "pais", "arbol" y "xyzqwk"
  Then "país", "árbol" y "xyzqwk"
**Parameters:** umbral 2; diccionario: las primeras 5000 palabras de `corpus_rae`.
**Edge cases handled:** ante empates gana la más frecuente; distingue mayúsculas.
**Confidence:** High

### RULE-060: Figuras inválidas en LaTeX
**Category:** Lifecycle
**Priority:** P2
**Source:** `R/include_graphics2.R:45-122`
**Plain English:** En salida PDF, una figura .svg o .gif se reemplaza por `alt_path` si existe, o por el texto del `handler` si no; fuera de LaTeX se inserta tal cual.
**Specification:**
  Given PDF, `path = "x.gif"` y sin `alt_path`
  Then texto "View gif at x.gif"
  Given `alt_path = "x.png"`
  Then se inserta x.png
  Given `alt_path = "y.svg"`
  Then error de `stopifnot`
  Given salida HTML
  Then `knitr::include_graphics(path)` sin revisión
**Parameters:** extensiones inválidas "svg", "SVG", "gif" y "GIF".
**Edge cases handled:** una alternativa también inválida da error.
**Suspected defect:** "Svg" y "Gif" pasan como válidas; una URL con query string ("a.gif?x=1") no se detecta.
**Confidence:** High

### RULE-061: Descarga de figura remota para LaTeX
**Category:** Lifecycle
**Priority:** P2
**Source:** `R/include_graphics2.R:82-101`
**Plain English:** Si la figura que se va a usar es una URL http(s), se descarga a `downloadFigs4latex_<documento>/<chunk>.<ext>` y se inserta desde la ruta local.
**Specification:**
  Given el documento `informe.Rmd`, el chunk `fig1` y `alt_path = "https://h/a.png"`
  When se genera el PDF
  Then se crea `downloadFigs4latex_informe/` si no existe, se descarga `fig1.png` y se inserta esa ruta
**Parameters:** prefijo "downloadFigs4latex_"; nombre = etiqueta del chunk + extensión.
**Edge cases handled:** la carpeta ya existe.
**Suspected defect:** se vuelve a descargar en cada render, sin caché; dos URL en el mismo chunk se pisan; falta `mode = "wb"` (corrompe binarios en Windows). Ver SEC-010.
**Confidence:** High

## Datos empaquetados

### RULE-062: Regeneración de datasets del paquete
**Category:** Lifecycle
**Priority:** P2
**Source:** `data-raw/corpus_rae.R:17-47`
**Plain English:** Cada script de `data-raw/` lee su fuente, normaliza a UTF-8 y sobrescribe `data/<nombre>.rda`. `corpus_rae` usa la lista de 10.000 formas, no el CREA completo.
**Specification:**
  Given `full <- FALSE`
  When se ejecuta `data-raw/corpus_rae.R`
  Then se descarga `10000_formas.TXT`, `Frec.absoluta` "1,234,567" pasa a 1234567 y se sobrescribe `data/corpus_rae.rda`
**Parameters:** `overwrite = TRUE`; `full = FALSE`. Fuentes CSV con `read.csv2` en `data-raw/codigos_ensenanza.R:3-10` y `data-raw/regiones_y_comunas.R:3-9`.
**Edge cases handled:** columnas de texto a UTF-8.
**Suspected defect:** la fuente RAE es una URL http sin versión ni checksum (no reproducible); la ejecución es manual, sin registro.
**Confidence:** High

---

## Afirmaciones solo en documentación (no son reglas)

El código no cumple estas afirmaciones de roxygen o comentarios. No se cuentan como reglas, pero `brief` debe decidir si corregir el código o la documentación:

- `R/alchemer_functions.R:344-345`: las respuestas múltiples "se unen con '; '". El código (l.431-441) no lo hace.
- `R/rec_nse_aim2023.R:10, 53-54, 124-132`: argumento `residentes` y escalas 1–5/1–6 (RULE-020).
- `R/fct_educacion.R:12`: "44 levels"; son 40 (RULE-045).
- `R/fct_educacion.R:303`: acepta "numérico o cadenas"; con cadenas falla (RULE-047).
- `R/rec_codigos_aapor.R:11-12`: lista 2111/2112 como rechazos; el código no los clasifica (RULE-030).
- `R/sg_date.R:13`: "zona horaria correspondiente"; el código usa la de hoy (RULE-035).
- `R/graficos_output.R:28`: fuente 'Calibre'; el código usa 'Roboto' (RULE-058).

## Rules requiring SME confirmation

**P0 que necesitan una persona** (defecto sospechado, pregunta o confianza menor que High): 10 reglas.

| Regla | Prioridad | Motivo | Pregunta |
|---|---|---|---|
| RULE-001 | P0 | Defecto | Un peso NA, ¿excluye el caso, aborta o propaga NA? ¿Las filas con segmento NA deben aparecer? |
| RULE-003 | P0 | Defecto menor | ¿`prop_val` de un segmento sin válidos debe ser NA, como en la versión survey? |
| RULE-004 | P0 | Defecto | ¿`tabla_categorias(miss = 99)` debe excluir la categoría etiquetada con 99? |
| RULE-006 | P0 | Defecto | ¿El Total numérico debe excluir el segmento NA, como el categórico? |
| RULE-007 | P0 | Medium | ¿Una numérica con etiquetas solo para códigos perdidos debe promediarse? |
| RULE-015 | P0 | Medium | ¿`diff_sig` compara categorías dentro del segmento o segmentos entre sí? ¿Se excluyen las categorías missing? ¿Debe existir para medias? |
| RULE-020 | P0 | Medium | ¿El tramo ya es el YPCE o hay que calcularlo con residentes? ¿Ocupación tiene 9 o 10 categorías? ¿La entrada es en códigos crudos o en escala AIM? |
| RULE-021 | P0 | Medium | Validar las 210 celdas de la matriz contra el manual AIM 2023. |
| RULE-022 | P0 | Defecto crítico | Confirmar que el arreglo es conservar el orden de entrada (no hay duda de negocio, solo aprobación). |
| RULE-030 | P0 | Medium | ¿2111/2112 son Rechazo (21)? ¿Existen 32x–38x? ¿"OH" o "UO"? |

**Otras reglas Medium o Low (P1/P2):**

| Regla | Pregunta |
|---|---|
| RULE-029 | ¿Un character en `rev_niveles` debe tratarse como factor? |
| RULE-033 | ¿Se validaron los coeficientes de edad con datos DESUC? ¿Qué edad debe tener un RUT de persona extranjera (≥ 1e8)? |
| RULE-035 | ¿Qué zona horaria espera SurveyToGo para los filtros de fecha? |
| RULE-045 | ¿Descripción oficial de 461, 561, 661 y 761? ¿La fusión es intencional? |
| RULE-046 | ¿Un NA en educación especial debe quedar como NA en vez de "No"? |
| RULE-047 | ¿Hay códigos de adultos que no sigan el patrón x6x? |
| RULE-049 | ¿77/88/99 son los códigos institucionales de NS/NR/No aplica? ¿Desplazamiento en cascada? |

**Preguntas de contrato (High, pero piden una decisión):** RULE-039 (¿`OperationData` debe combinarse en una sola tabla?).
