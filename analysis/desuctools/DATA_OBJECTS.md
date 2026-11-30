# DATA_OBJECTS — desuctools

- **Fecha:** 2026-11-25
- **Fuente:** `legacy/desuctools` (raíz del repo), commit `2de16a4`.
- **Qué es un "objeto de datos" aquí:** el paquete no tiene base de datos. Sus registros centrales son las estructuras que pasan entre funciones (vectores etiquetados, la tabla larga de resultados, diseños muestrales), los 3 datasets empaquetados y las respuestas de las APIs externas. El acoplamiento entre dominios ocurre a través de estos contratos y no por llamadas entre funciones (ver `topology.json`).
- Las reglas citadas están en `BUSINESS_RULES.md`.

## 1. Vector etiquetado (`haven_labelled`)

| Campo | Tipo | Notas |
|---|---|---|
| valores | double o integer | códigos de respuesta (p. ej. 1–5, 9, 99) |
| `labels` | vector con nombres (etiqueta → código) | define si la variable es categórica (RULE-007) |
| `label` | character(1) | texto de la pregunta; pasa a `pregunta_lab` |
| clase | `c("haven_labelled", "vctrs_vctr", "double")` | `rev_niveles` y `varnames_to_label` construyen hoy solo `"haven_labelled"` (RULE-028) |

- **Lo producen:** `rec_cat_5a3`/`rec_cat_7a3` (RULE-024/025), `rec_labelled` (026), `rec_cdf` (030), `rec_nse_aim2023` con `factor = FALSE` (022), `region_orden`/`comuna_orden` con `as.factor = FALSE` (043/044), `varnames_to_label` (032), `alch_create_df` (atributo `label`).
- **Lo consumen:** `tabla_*` (RULE-003, 004, 007, 013), `rev_niveles` (028), `frq_trunc` (055).
- **Ubicación:** `R/rec_variables.R`, `R/rec_labelled.R`, `R/varnames_to_label.R`, `R/rev_niveles.R`, `R/tablas_output.R:213-231`.

## 2. Tabla larga de resultados

Es la salida de `tabla_vars_segmentos`, `svy_tabla_vars_segmentos` y `tabla_categorias`. La consumen `gg_bar_3_niveles_stack` y `kable_desuc`.

| Campo | Tipo | Regla |
|---|---|---|
| `segmento_var` | character | nombre de la variable de segmento, o "Total" |
| `segmento_lab` | character | etiqueta del segmento (`label`), o "-" |
| `segmento_cat` | factor o character | categoría del segmento; "Total" con `total = TRUE` (RULE-005) |
| `pregunta_var` | character | nombre de la variable |
| `pregunta_lab` | character | etiqueta de la pregunta, o "-" |
| `pregunta_cat` | factor o character | categoría de respuesta (NA explícito, RULE-008), o "mean" si es numérica |
| `casos` | double | suma ponderada (RULE-001); `survey_total` en la versión survey (RULE-012) |
| `casos_se` | double | solo en la versión survey, cuando `vartype` incluye "se" |
| `casos_unwt` | integer | n sin ponderar (solo versión survey) |
| `casos_val` | double | casos válidos, cuando hay `miss` o la variable es numérica (RULE-006, 013, 014) |
| `prop`, `prop_low`, `prop_upp`, `prop_se` | double | proporción e IC xlogit (RULE-002, 012) |
| `prop_val` | double | proporción válida (RULE-003, 004, 013) |
| `mean`, `mean_low`, `mean_upp`, `mean_se` | double | variables numéricas (RULE-006, 014) |
| `diff_sig` | logical | solo en la versión survey, cuando `vartype` incluye "ci" (RULE-015) |

- **Ubicación:** `R/tablas_output.R`, `R/tablas_survey.R:141-150` (orden de columnas).
- **Restricción:** la API exportada no cambia (PREFLIGHT). Agregar o quitar columnas (p. ej. `casos_se`) es un cambio de contrato.

## 3. Diseño muestral

| Campo | Tipo | Notas |
|---|---|---|
| clase | `tbl_svy` (srvyr) o `survey.design2` (survey) | RULE-010 |
| `variables` | data.frame | columnas de la encuesta |
| pesos, estratos y conglomerados | definidos al crear el diseño | no los valida el paquete |
| columnas internas | `.desuc_segmento`, `.desuc_is_valid`, `.desuc_val` | se agregan durante la tabulación (`R/tablas_survey.R:41, 102-103`) |

- **Ubicación:** `R/tablas_survey.R`.
- **Nota:** `INTENT.md` registra la meta de quitar `srvyr`. El método `tbl_svy` se mantiene porque el dispatch es por nombre de clase.

## 4. Insumos y salida NSE AIM 2023

| Campo | Tipo | Valores |
|---|---|---|
| `.edu_jh` | numérico | 1–10, 99, NA (RULE-020) |
| `.ocu_jh` | numérico | 1–9, 99, NA |
| `.tramo_ingreso` | numérico | 1–7, 99, NA |
| salida | labelled 1–7 o factor ordenado | E < D < C3 < C2 < C1b < C1a < AB (RULE-021, 022) |
| `tabla_gse` (interna) | data.frame edu_psh × ocu_psh × ypce → gse | 30 combinaciones × 7 tramos (RULE-021) |

**Ubicación:** `R/rec_nse_aim2023.R`.

## 5. Datasets empaquetados

### `regiones_y_comunas`
- **Contenido:** 346 filas × 19 variables, en `data/regiones_y_comunas.rda`.
- **Columnas clave:** códigos y nombres de región, provincia y comuna; `comuna18` (posterior a Ñuble, 2018); `comuna_nom`; `region_orden`; `region_capital`; `gran_santiago`; `comuna_extrema`; `hacinamiento`; `decil`.
- **Lo escribe:** `data-raw/regiones_y_comunas.R` (RULE-062).
- **Lo lee:** `comuna_orden` (RULE-044).
- **Ubicación:** `R/data-regiones_y_comunas.R`, `data-raw/regiones_y_comunas.csv`.

### `codigos_ensenanza`
- **Contenido:** 44 filas × 6 variables: `cod_ense`, `descripcion`, `cod_ense2`, `cod_ense2_lab`, `cod_ense3`, `cod_ense3_lab`.
- **Lo escribe:** `data-raw/codigos_ensenanza.R`.
- **Lo lee:** ningún código; `edu_fct_*` hardcodea el mismo mapeo (RULE-045). Hay dos fuentes de verdad.
- **Ubicación:** `R/data-codigos_ensenanza.R`, `data-raw/codigos_ensenanza.csv`.

### `corpus_rae`
- **Contenido:** 3 variables: `Orden` (forma), `Frec.absoluta` (entero) y `Frec.normalizada`. Lista de 10.000 formas del CREA 3.2.
- **Lo escribe:** `data-raw/corpus_rae.R` (RULE-062).
- **Lo lee:** `rec_ortografia`, que usa las primeras 5000 (RULE-059).
- **Ubicación:** `R/data-corpus_rae.R`.

## 6. Respuestas de APIs externas

### Alchemer (lista JSON)

| Campo | Tipo | Regla |
|---|---|---|
| `result_ok` | logical | RULE-042 |
| `message` | character | RULE-042 |
| `total_count`, `total_pages`, `page`, `results_per_page` | numeric (o "all") | RULE-041 |
| `data[[i]][["survey_data"]]` | lista de preguntas: `id`, `question`, `answer` | `alch_create_df` |

**Ubicación:** `R/alchemer_functions.R`.

### SurveyToGo

| Campo | Tipo | Regla |
|---|---|---|
| respuesta | `list` (JSON/octet-stream), `xml_document` o `data.frame` (CSV); NULL si el tipo no está soportado | RULE-037 |
| `Subjects` | lista de entrevistas (`SimpleExport`) | RULE-039 |
| `subjectIDs` | character con hasta 99 IDs separados por coma | RULE-039 |

**Ubicación:** `R/sg_get.R`, `R/sg_get_data.R`.

### Registro Civil (vía mercadopublico)
- **Entrada:** RUT, character con guion y DV.
- **Salida:** lista JSON con datos personales.
- **Regla:** RULE-034. Contiene PII: ver SEC-001 a SEC-003.
- **Ubicación:** `R/rut_informacion.R`.

## 7. Códigos de disposición final AAPOR

| Campo | Tipo | Valores |
|---|---|---|
| código detallado | integer | 110–499 (tabla Casen 2015 en roxygen) |
| grupo | labelled | 11 I, 12 P, 21 R, 22 NC, 23 O, 31 UH, 39 OH, 40 NE (RULE-030) |

**Ubicación:** `R/rec_codigos_aapor.R`.
