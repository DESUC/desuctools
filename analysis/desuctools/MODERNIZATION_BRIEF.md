# MODERNIZATION BRIEF — desuctools

- **Fecha:** 2026-11-26
- **Fuente:** `legacy/desuctools` (symlink a la raíz del repo), commit `2de16a4`, más un cambio local sin commit en `R/rec_nse_aim2023.R`: el rango válido de `.ocu_jh` pasa de 1–9 a 1–10.
- **Insumos (última modificación):**
  - `INTENT.md` 2026-11-25 19:41
  - `PREFLIGHT.md` 2026-11-25 19:29
  - `ASSESSMENT.md` 2026-11-25 19:37
  - `topology.json` 2026-11-25 19:52
  - `BUSINESS_RULES.md` 2026-11-25 20:34
  - `RULE_REVIEWS.json` 2026-11-26 13:21
  - `DELTA_CATALOG.md` 2026-11-26 13:32
- **Estado:** aprobado solo para la Fase 1 (2026-11-26), que está cerrada. La Fase 6 (agregada a pedido del usuario) quedó aprobada el 2026-11-26. Las fases 2 a 5 necesitan una nueva aprobación.

> **Cómo se dirige la ejecución:** editando este archivo. Los comandos de build leen los criterios de entrada y salida como obligatorios. Pueden marcar una casilla o agregar una nota, pero no reescribir un criterio: un cambio propuesto va en una línea `Proposed revision:` para quien aprueba. Un criterio editado aquí se respeta; un mensaje en el chat, no.

## 1. Objetivo

`desuctools` es el paquete R interno de DESUC para recodificar, tabular (incluido el diseño muestral complejo), graficar y bajar datos de Alchemer y SurveyToGo. Tiene 3,3 KSLOC, 48 exports y usuarios externos al repositorio. Ya corre sobre un stack vigente (R 4.6.2 y las versiones actuales de CRAN), así que el objetivo no es migrar de tecnología. Se trata de **corregir los bugs silenciosos y mejorar la performance sin cambiar la API exportada**, con prueba de que nada más cambió.

La urgencia viene de la correctitud:
- `rec_nse_aim2023` asigna el GSE a la persona equivocada.
- Un peso NA anula celdas completas.
- `rev_niveles` invierte mal las escalas.
- Dos celdas de la matriz GSE difieren del manual AIM 2023.

Estos errores producen cifras equivocadas en informes sin ningún aviso. Además, el dueño quiere quitar la dependencia `srvyr` y llamar a `survey` directamente.

El objetivo declarado en `INTENT.md` es "entender primero". Este plan es la propuesta para ejecutar ese trabajo si se aprueba, y la ruta "entender" termina aquí.

## 2. Arquitectura objetivo

La arquitectura no cambia: sigue siendo un paquete R con los mismos dominios y la misma API. Cambian el motor de la tabulación con diseño complejo (`survey` en vez de `srvyr`), un cliente HTTP interno común y el código corregido.

```mermaid
C4Container
  title desuctools — estado final (mismo stack R)
  Person(analista, "Analista DESUC", "Scripts R e informes Quarto/Rmd")
  Person(coord, "Coordinadora de terreno", "Revisa avance en SurveyToGo")
  System_Boundary(pkg, "Paquete R desuctools (API exportada congelada)") {
    Container(rec, "Recodificación", "R", "rec_*, rev_niveles, fct_case_when, varnames_to_label, rec_nse_aim2023")
    Container(tab, "Tabulación", "R + survey", "tabla_vars_segmentos (S3), tabla_categorias, svy_tabla_vars_segmentos, svy_diff_sig")
    Container(dom, "Dominios Chile", "R", "edu_*, region_orden, comuna_orden, edad_rut")
    Container(out, "Salida y gráficos", "R + ggplot2 + kableExtra", "gg_bar_3_niveles_stack, kable_desuc, format_*")
    Container(http, "Cliente HTTP interno", "R + httr2", "builder común: retry, throttle, timeout, user agent")
    Container(api, "Clientes API", "R", "alch_*, sg_get, sg_get_data, sg_date")
    ContainerDb(data, "Datos empaquetados", "data/*.rda", "regiones_y_comunas, corpus_rae, codigos_ensenanza")
  }
  System_Ext(alch, "Alchemer v5", "api.alchemer.com")
  System_Ext(stg, "SurveyToGo", "api.dooblo.net")
  System_Ext(rc, "Registro Civil vía mercadopublico", "solo si se conserva rut_informacion")
  Rel(analista, rec, "usa")
  Rel(analista, tab, "usa")
  Rel(analista, out, "usa")
  Rel(coord, api, "usa")
  Rel(rec, tab, "vectores haven_labelled + atributo label")
  Rel(tab, out, "tabla larga de resultados")
  Rel(dom, data, "lee")
  Rel(api, http, "usa")
  Rel(http, alch, "HTTPS")
  Rel(http, stg, "HTTPS")
  Rel(dom, rc, "HTTPS (decisión pendiente)")
```

| Componente legacy (`topology.json`) | Componente objetivo | Cambio |
|---|---|---|
| `tablas_output`, `tablas_survey` | Tabulación | `srvyr` → `survey` (`svyby`, `svytotal`, `svymean`, `svyciprop(method = "xlogit")`); factores preparados una vez; correcciones de RULE-001/004/007/015 según se decida |
| `helpers_moe` | Eliminado, o exportado con tests | decisión pendiente (sección 7) |
| `rec_nse_aim2023` | Recodificación | lookup con `match()` que conserva el orden; matriz alineada al manual AIM 2023 |
| `rec_labelled`, `rev_niveles`, `rec_codigos_aapor`, `rec_variables`, `fct_case_when`, `varnames_to_label`, `rec_ortografia`, `data-corpus_rae` | Recodificación | lookups vectorizados, `haven::labelled()` bien formado, reglas corregidas |
| `fct_educacion`, `data-codigos_ensenanza` | Dominios Chile | `case_match` reemplazado; decisión sobre una sola fuente de verdad |
| `region_orden`, `comuna_orden`, `data-regiones_y_comunas`, `edad_rut` | Dominios Chile | `edad_rut` vectorizado y tolerante a NA |
| `data-regiones_y_comunas` (columnas comunales) | Nuevo dataset largo `comunas_indicadores` | `regiones_y_comunas` queda solo administrativo; indicadores CASEN (SAE), ENUSC y Censo por comuna y año (Fase 6) |
| `rut_informacion` | Dominios Chile, o retirado | decisión legal pendiente (SEC-001) |
| `helpers_variables` | Helpers | sin cambio funcional previsto |
| `graficos_output`, `output_print`, `format_print`, `include_graphics2` | Salida y gráficos | APIs superseded, `tabla_columnas` sin crash, descarga HTTPS |
| `alchemer_functions`, `sg_get`, `sg_get_data`, `sg_date` | Clientes API + cliente HTTP interno | un solo builder; `result_ok` chequeado en cada página; offset horario por fecha |
| `globals`, `job:*` | Infraestructura | `DESCRIPTION`: `survey` pasa a Imports y `srvyr` a Suggests |
| `ds:*` externos | sin cambio | — |

### Target versions

Lo instalado coincide con lo publicado en CRAN, así que el stack objetivo es el mismo que el actual.

| Componente | Versión | Soporte termina | Verificado (fuente, fecha) | Estado |
|---|---|---|---|---|
| R | 4.6.2 (release; old-release 4.5.3) | none published | `cloud.r-project.org/src/base/VERSION-INFO.dcf`, 2026-11-26 | supported |
| survey | 4.5 | none published | CRAN `available.packages()`, 2026-11-26 | supported |
| dplyr | 1.2.1 | none published | CRAN, 2026-11-26 | supported |
| testthat | 3.3.2 (edición 3) | none published | CRAN, 2026-11-26 | supported |
| httr2 | 1.3.0 | none published | CRAN, 2026-11-26 | supported |
| haven / labelled | 2.5.5 / 2.16.1 | none published | CRAN, 2026-11-26 | supported |
| ggplot2 | 4.0.4 | none published | CRAN, 2026-11-26 | supported |
| srvyr | 1.3.1 (pasa a Suggests) | none published | CRAN, 2026-11-26 | supported |

La versión mínima declarada (`Depends: R (>= 4.2)`) es una decisión de compatibilidad, no de soporte. Subirla a 4.4.0 cerraría CVE-2024-27322 (`readRDS`) para los usuarios (SEC-011); queda como pregunta abierta.

### Deltas de versión

`DELTA_CATALOG.md` lista 20 deltas, D01 a D20. Hoy `R CMD check --as-cran` da 0 errors, 0 warnings y 1 NOTE de CRAN incoming. Los deltas que ordenan este plan son:

- **D01–D03, corte coordinado.** La salida de `srvyr` deja un `importFrom` que rompe `R CMD check` (ERROR), 8 llamadas `srvyr::` en `R/tablas_survey.R` y tests que construyen diseños con srvyr.
- **D04, D05, D12, D18, mínimos.** `DESCRIPTION` declara mínimos que el código ya no cumple: `tidyr`, `purrr`, `httr2` y `rlang`.
- **D06.** `dplyr::case_match` está deprecado en `R/fct_educacion.R:106`.
- **D08–D09, cambio silencioso.** Desde httr2 1.1.0, `req_throttle(rate = 2)` permite ráfagas de 120 requests, y `req_retry` ya no reintenta los fallos de red.
- **D15–D16, locale.** Los tests y `varnames_to_label` dependen de una sesión UTF-8.
- **D19, preexistente.** Hay objetos `haven_labelled` mal formados que pierden sus etiquetas al subindexar.

## 3. Secuencia por fases

El orden es **hojas primero en el grafo de build**: primero los módulos sin dependientes internos, al final el núcleo de tabulación y los clientes API. Así se aplican las tres reglas de un uplift:

1. **El harness de tests no es un prerrequisito bloqueante.** testthat 3e corre hoy sobre el stack objetivo: 231 tests pasan con `LANG=en_US.UTF-8`. La dependencia del locale (2 fallas en `C`) se corrige en la Fase 1 como parte de la línea base, y no necesita una fase propia. Lo confirma `DELTA_CATALOG.md`: 231 expectativas, 0 warnings de lifecycle y ninguna API de testthat deprecada.
2. **La salida de `srvyr` es un corte coordinado.** Toca `tablas_survey`, `tablas_output` (ciclo S3), `DESCRIPTION` y los tests de diseño complejo, así que se hace entera en la Fase 3 y no módulo a módulo.
3. **La API exportada tiene consumidores fuera del alcance** (PREFLIGHT, Check 6). Ninguna fase cambia `NAMESPACE`, nombres ni argumentos. Un cambio de **valores de salida** solo entra donde la sección 7 lo aprobó, y queda en `NEWS.md` como corrección de bug. Si una fase descubre que necesita cambiar la API, se detiene y propone una revisión aquí.

**La Fase 1 es un piloto, y este brief es una hipótesis.** Lo que el piloto descubra es esperable que obligue a revisar el brief: un delta que el análisis no vio, un prerrequisito que reordena fases, un dato del entorno que nadie escribió. Regenerarlo después del piloto es el camino normal.

```mermaid
flowchart LR
  P1["Fase 1 — Piloto: línea base + NSE AIM 2023"] --> P2["Fase 2 — Recodificación y dominios"]
  P1 --> P3["Fase 3 — Núcleo de tabulación (srvyr → survey)"]
  P2 --> P4["Fase 4 — Salida y gráficos"]
  P3 --> P4
  P1 --> P5["Fase 5 — Clientes API y HTTP"]
  P1 --> P6["Fase 6 — Datos comunales en el tiempo"]
```

#### Phase 1 — Piloto: línea base y NSE AIM 2023
Command: /code-modernization:modernize-uplift
Modules: rec_nse_aim2023
Scale: S
Risk: Medio. (1) La línea base fija la salida actual, defectos incluidos: los tests de caracterización deben marcar como "defecto conocido" cada regla revisada como `wrong`, para no consagrarla. (2) Corregir el orden y la matriz cambia el GSE asignado en bases ya procesadas; se mitiga con una nota en `NEWS.md` y un script de comparación para que los analistas re-corran sus bases.
Entry criteria:
- [x] Este brief aprobado (al menos "Phase 1 only") en la sección 8.
- [x] Preguntas abiertas Q-020 y Q-021 de la sección 7 marcadas.
- [x] La unidad piloto es `rec_nse_aim2023` (`R/rec_nse_aim2023.R`), y el cambio local sin commit en ese archivo (rango `.ocu_jh` 1–10) está commiteado o descartado explícitamente.
  - Nota: commit `7cda618` en la rama `uplift-fase-1` (2026-11-26).
Exit criteria:
- [x] `analysis/desuctools/BASELINE.md` existe y registra: resultado de `devtools::test()` con `LANG=en_US.UTF-8` y con `LANG=C`, resultado de `R CMD check --as-cran`, cobertura `covr`, y benchmarks de `tabla_vars_segmentos` (data.frame y diseño), `alch_create_df`, `rec_nse_aim2023`, `rec_labelled` y `edad_rut` con cargas de tamaño DESUC.
- [x] Existen tests de caracterización para los 48 exports. Los 16 exports sin test directo tienen al menos un test.
- [x] `rec_nse_aim2023` devuelve el GSE en el orden de entrada (RULE-022) para entradas repetidas y con NA o 99 en cualquier posición, probado con un test de propiedad contra un lookup de referencia.
- [x] La matriz GSE de `rec_nse_aim2023` coincide celda a celda con la lámina 14 del manual AIM 2023 (210 celdas), probado con un test que codifica la tabla del manual.
- [x] Los rangos válidos de `.edu_jh` y `.ocu_jh` son 1–10 y 99, y la documentación roxygen describe los códigos crudos y no menciona `residentes`.
- [x] Los tests pasan también con `LANG=C` (D15), y `varnames_to_label` tiene un test con nombres acentuados en UTF-8 y en C (D16).
- [x] `DESCRIPTION` declara los mínimos de D04, D05, D12 y D18 (`tidyr (>= 1.3.0)`, `purrr (>= 1.0.0)`, `httr2 (>= 1.1.0)`, `rlang (>= 1.1.0)`) y el de R según Q-RMIN, y `R CMD check --as-cran` da 0 errors y 0 warnings.
- [x] El playbook del piloto (`analysis/desuctools/uplift/PLAYBOOK.md` o donde el comando lo escriba) está aprobado por una persona.
  - Nota (2026-11-26): piloto hecho en `modernized/desuctools-uplifted/` (commits 6209446..007b93d). La evidencia está en `BASELINE.md`, `baseline/target-*`, `PLAYBOOK.md` y `modernized/desuctools-uplifted/UPLIFT_NOTES.md`. Playbook aprobado por Cristián Ayala (2026-11-26). Llevado a la rama `uplift-fase-1` del repositorio real: commits c099eea..acec355; los tests pasan en UTF-8 y en C (262 tests, 0 fallos). Sin push.

#### Phase 2 — Recodificación y dominios Chile
Command: /code-modernization:modernize-uplift
Modules: rec_labelled, rev_niveles, rec_codigos_aapor, rec_variables, fct_case_when, varnames_to_label, rec_ortografia, data-corpus_rae, fct_educacion, data-codigos_ensenanza, region_orden, comuna_orden, data-regiones_y_comunas, edad_rut, helpers_variables
Scale: M
Risk: Medio. (1) `rev_niveles` y `rec_labelled` cambian valores que hoy son incorrectos; algún script de usuario puede depender del valor incorrecto. Se mitiga con `NEWS.md` y con tests que muestran antes y después. (2) La fusión 460/461 en `fct_educacion` cambia el número de niveles; no se toca sin la decisión Q-045.
Entry criteria:
- [ ] Phase 1 cerrada (todas sus casillas de salida marcadas) y su playbook aprobado.
- [ ] Preguntas Q-030 y Q-045 de la sección 7 marcadas.
Exit criteria:
- [ ] `rev_niveles` invierte con `min + max - valor` y produce objetos `haven::labelled()` válidos (`vctrs::vec_assert` no falla); RULE-028 tiene test.
- [ ] `rec_labelled` con un valor no mapeado devuelve NA con un warning en vez de abortar; RULE-026 tiene test.
- [ ] `rec_cdf` clasifica según la decisión Q-030, con un test por cada grupo AAPOR.
- [ ] `edad_rut` es vectorizada y deja pasar NA en `fecha_referencia`.
- [ ] `R/fct_educacion.R` no usa `dplyr::case_match` (D06): un test de caracterización previo con `c(211, 214, 216, 110, NA)` → `1, 2, 1, 3, 3` sigue pasando con el reemplazo.
- [ ] `rev_niveles` y `varnames_to_label` construyen sus objetos con `haven::labelled()`, y `x[1:2]` y `c(x, x)` conservan las etiquetas (D19), con test.
- [ ] Los tests de caracterización de la Fase 1 para estos módulos pasan, salvo los cambios aprobados en la sección 7, cada uno listado en `NEWS.md`.
- [ ] Ningún benchmark de la línea base para estos módulos empeora más de 10 %.

#### Phase 3 — Núcleo de tabulación (corte coordinado `srvyr` → `survey`)
Command: /code-modernization:modernize-uplift
Modules: tablas_output, tablas_survey, helpers_moe
Scale: L
Risk: Alto. (1) Equivalencia numérica de `survey` contra `srvyr`: celdas vacías (`.drop = FALSE` entrega ceros, `svyby` las omite), nombres de columnas `_se`/`_low`/`_upp`, `casos_se` e IC xlogit. Se mitiga con una diferencia de doble ejecución (srvyr contra survey) sobre diseños reales, con tolerancia `1e-10`. (2) Las reglas RULE-001, 004, 007 y 015 cambian salidas que los usuarios ven en informes; no se implementan sin las decisiones Q-001, Q-004, Q-007 y Q-015.
Entry criteria:
- [x] Phase 1 cerrada.
- [x] Preguntas Q-001, Q-004, Q-007, Q-015, Q-CASOS_SE y Q-MOE de la sección 7 marcadas.
- [x] Existe un conjunto de al menos 3 diseños muestrales reales o sintéticos realistas (estratos, conglomerados, pesos) guardado como fixture de test, con la salida actual de `srvyr` registrada.
  - Nota (2026-11-27): `tests/testthat/fixtures/` (3 diseños sintéticos: estratificado por conglomerados, estratificado con fpc, ponderado simple; 6 casos cada uno). El diseño posestratificado no tiene línea base srvyr porque srvyr falla con él (D25).
Exit criteria:
- [ ] `DESCRIPTION` tiene `survey` en Imports y `srvyr` en Suggests; `R/` no llama a `srvyr::`, y `tabla_vars_segmentos.tbl_svy` sigue despachando.
  - Nota (2026-11-27): `survey (>= 4.1)` en Imports y `srvyr` en Suggests; `NAMESPACE` no importa srvyr y `tbl_svy` despacha. **No se cumple al pie de la letra:** `R/tablas_survey.R:73-128` conserva llamadas `srvyr::`, protegidas con `requireNamespace`, para los `tbl_svy` que no son `survey.design2` (pesos replicados), que de otro modo dejarían de funcionar.
  - Proposed revision: "`R/` solo llama a `srvyr::` en la ruta de diseños que no son `survey.design2`, protegida con `requireNamespace`".
- [x] Para cada fixture, la salida de `svy_tabla_vars_segmentos` y `tabla_vars_segmentos` coincide con la línea base `srvyr` en columnas, orden de columnas, filas (incluidas celdas con 0 casos) y valores (tolerancia `1e-10`), salvo los cambios aprobados en la sección 7.
  - Nota (2026-11-27): 18 casos (3 diseños × 6) coinciden con tolerancia 1e-10 en columnas, orden, tipos, filas y valores; la diferencia máxima medida es 1,9e-11. Se excluye solo `diff_sig`, que cambia por Q-015 (`tests/testthat/test-tablas_survey_equivalencia.R`).
- [x] Las reglas P0 del Behavior Contract de la sección 5 que tocan este módulo tienen cada una un test que pasa.
  - Nota (2026-11-27): RULE-001, 004, 007 y 015 con tests nuevos en `test-caracterizacion-tablas.R`; el resto, con los tests de caracterización existentes.
- [x] Los IC de `prop` y `mean` se calculan con `df = survey::degf()` del diseño completo, y coinciden con srvyr en un diseño SRS ponderado y en uno por conglomerados (riesgo 1 del mapa en `DELTA_CATALOG.md`).
  - Nota (2026-11-27): `desuc_svy_q()`; coinciden con srvyr en el diseño ponderado simple y en los dos estratificados por conglomerados.
- [x] Las celdas sin casos conservan sus filas con `casos = 0` (double), `prop = 0` y `prop_low`/`prop_upp` NaN, y los tests `test-tablas_survey.R:68, 80-88` pasan sin cambios.
  - Nota (2026-11-27): `test-tablas_survey.R` solo cambió la creación del diseño (`svydesign` en vez de `as_survey_design`); las expectativas no cambiaron.
- [ ] `R CMD check --as-cran` da 0 errors y 0 warnings sin `srvyr` instalado (D01, D03).
  - Nota (2026-11-27): 0 errors y 0 warnings con `_R_CHECK_FORCE_SUGGESTS_=false` (`baseline/fase3-rcmdcheck.log`). **No verificado sin srvyr:** srvyr también está en la librería del sistema de este equipo (`.Library`), que R siempre carga. Todos los tests que usan srvyr tienen `skip_if_not_installed("srvyr")`.
- [x] Un peso NA se maneja según Q-001, con test.
  - Nota (2026-11-27): `test-caracterizacion-tablas.R`, tests RULE-001.
- [x] `diff_sig` sigue la definición de Q-015, con test.
  - Nota (2026-11-27): `test-caracterizacion-tablas.R`, tests RULE-015, incluido el caso de medias.
- [x] Los benchmarks de tabulación de la línea base no empeoran; la meta es mejorar al menos 20 % en `tabla_vars_segmentos` con diseño.
  - Nota (2026-11-27): `svy_tabla_vars_segmentos` (20 variables × 5 segmentos): de 3,597 a 0,304 s. `tabla_vars_segmentos` con data.frame: 0,208 contra 0,196 s (ruido). Están en `baseline/bench-fase3.csv`.
  - Nota (2026-11-27): portado a la rama local `uplift-fase-1` como `3d3788d`, `b04a2b4` y `eeedc08` (sin `UPLIFT_NOTES.md`). En una copia de la rama pasan 296 tests en UTF-8 y en C. No se hizo push.

#### Phase 4 — Salida y gráficos
Command: /code-modernization:modernize-uplift
Modules: graficos_output, output_print, format_print, include_graphics2
Scale: S
Risk: Bajo. (1) Los gráficos cambian de aspecto al reemplazar APIs de ggplot2; se mitiga con snapshots `vdiffr` tomados en la línea base. (2) `include_graphics2` descarga por HTTP; pasar a HTTPS puede romper URLs viejas; se mitiga con un warning claro.
Entry criteria:
- [ ] Phases 2 y 3 cerradas.
- [ ] Hay snapshots `vdiffr` de `gg_bar_3_niveles_stack` en la línea base.
Exit criteria:
- [ ] `tabla_columnas` no falla cuando `nrow + 1` no es divisible por `ncols` (rellena con NA), con test.
- [ ] `gg_bar_3_niveles_stack` usa `pick()` y `.groups`, y sus snapshots no cambian salvo diferencias aprobadas.
- [ ] `include_graphics2` descarga con `mode = "wb"` y sanitiza el nombre de destino, con test.
- [ ] `gg_bar_3_niveles_stack` no usa `group_by(across())` sin `.fns` ni `summarise()` sin `.groups` (D13, D14).

#### Phase 5 — Clientes API y cliente HTTP común
Command: /code-modernization:modernize-uplift
Modules: alchemer_functions, sg_get, sg_get_data, sg_date, rut_informacion, globals
Scale: M
Risk: Medio. (1) Los tests actuales usan APIs reales con datos de producción (SEC-007); se reemplazan por fixtures grabados con `httptest2` antes de tocar el código. (2) `rut_informacion` puede no tener base legal; no se refactoriza sin la decisión Q-RUT.
Entry criteria:
- [ ] Phase 1 cerrada.
- [ ] Preguntas Q-RUT, Q-035, Q-THROTTLE y Q-CI-SECRETS de la sección 7 marcadas.
- [ ] Hay fixtures `httptest2` limpiados de datos personales para Alchemer y SurveyToGo, y los tests corren sin red ni credenciales.
Exit criteria:
- [ ] Un solo builder interno de httr2 (retry, throttle, timeout, user agent) atiende Alchemer y SurveyToGo.
- [ ] `alch_get_responses` chequea `result_ok` en cada página y aborta con un error con clase si una falla, con test.
- [ ] `alch_create_df` hace un solo `pivot_wider` y produce la misma base que la línea base; su benchmark mejora al menos 10 veces.
- [ ] `sg_get` usa `req_throttle` y `req_retry` según Q-THROTTLE, con test (D08, D09); `xml2` está en Suggests y se chequea con `rlang::check_installed` (D11); `sg_get_data` no usa `purrr::flatten` (D07).
- [ ] `sg_date` calcula el offset UTC de cada fecha, no de `Sys.time()`, con test para fechas de verano e invierno en `America/Santiago`.
- [ ] El secreto de Alchemer no aparece en `print(req)` ni en el mensaje de error (SEC-004), con test.
- [ ] El ejemplo de `rut_informacion` no envía RUT reales (SEC-002), o la función se retiró según Q-RUT.

#### Phase 6 — Datos comunales en el tiempo (`comunas_indicadores`)
Command: /code-modernization:modernize-uplift
Modules: data-regiones_y_comunas, job:regiones_y_comunas, ds:regiones_y_comunas
Scale: M
Risk: Alto. (1) Quitar 6 columnas de `regiones_y_comunas` rompe los scripts que las usen. Es un cambio de API exportada aprobado por el usuario (INTENT.md, 2026-11-26). Se mitiga así: versión menor nueva, aviso en `NEWS.md` con la receta de reemplazo, y un error claro en `comuna_orden` si alguna vez dependiera de ellas (hoy usa solo `comuna18` y `comuna_nom`). (2) Fuentes con cobertura y métodos distintos: SAE del MDSF para todas las comunas; ENUSC solo urbana, en comunas de muestra y alternando entre estimación directa y SAE; Censo con conteos. Se mitiga con columnas obligatorias `fuente`, `metodo` y `cobertura`, y una documentación que diga qué comparar y qué no.
Entry criteria:
- [x] Este brief aprobado para la Fase 6 en la sección 8.
- [x] Preguntas Q-SAE6, Q-NOMBRE, Q-ANIOS-ENUSC y Q-DESCARGA de la sección 7 marcadas.
- [x] Cada fuente tiene registrados en `data-raw/comunas_indicadores/FUENTES.md` la URL oficial, la fecha de descarga y la licencia o los términos de uso.
  - Nota (2026-11-26): `data-raw/comunas_indicadores/FUENTES.md` registra la institución, la URL de publicación, la ruta en la Biblioteca DESUC y el SHA-256. Los archivos salen de la Biblioteca; no se descargó nada.
Exit criteria:
- [x] `regiones_y_comunas` tiene solo columnas administrativas (las 13 actuales sin `educ_sup_com`, `hacinamiento`, `allegamiento_int`, `carente_ser_bas`, `carente_entorno` y `decil`), su documentación roxygen lo dice, y `NEWS.md` anuncia el retiro con la alternativa.
- [x] Existe el dataset exportado `comunas_indicadores` en formato largo, con las columnas `comuna18`, `anio`, `fuente`, `indicador`, `valor`, `metodo`, `cobertura`, `n`, `error_estandar`, `li` y `ls`. `n`, `error_estandar`, `li` y `ls` quedan NA cuando la fuente no los publica. Está documentado con roxygen, con la definición de cada indicador y su fuente.
- [ ] Contiene estos indicadores:
  - SAE de pobreza por ingresos y multidimensional de Casen 2017, 2022 y 2024.
  - Estimación directa de los 6 indicadores actuales (educación superior, hacinamiento, allegamiento interno, carencia de servicios básicos, carencia de entorno y decil promedio) para Casen 2017, 2022 y 2024. Cada uno lleva su error estándar, el n de hogares, y NA si el CV supera 30 % o n < 30.
  - Inmigrantes como % de la población de Censo 2017 y 2024.
  - Victimización de hogares de ENUSC 2023 y 2025 (directa, urbana).
  - Nota (2026-11-26): pendiente, decisión del usuario "Solo 2024 por ahora". Están SAE 2022 y 2024, Casen 2024 directa, ENUSC 2023 y 2025, y Censo 2017 y 2024. Faltan Casen 2017 y 2022 directa y SAE 2017: en la Biblioteca, los microdatos de 2017 y 2022 tienen 0 bytes y el SAE 2017 no está.
- [ ] Cada uno de los 6 indicadores directos tiene documentada su definición operacional por año: variables Casen usadas, unidad (hogar) y numerador/denominador. Su estimación nacional coincide con la publicada por el MDSF para ese año, dentro de su IC.
  - Nota (2026-11-26): las definiciones están documentadas en `?comunas_indicadores` y `FUENTES.md`. Contraste nacional: `decil` coincide. `hacinamiento` da 4,08 % contra 3,84 % del MDSF (tabla 78 de Vivienda): diferencia sin explicar. Los otros 4 no tienen cifra nacional publicada con la misma definición.
- [x] La caché de microdatos Casen está en `.gitignore` y `.Rbuildignore`, y ningún microdato entra al repositorio ni al paquete.
  - Nota (2026-11-26): no hay caché: los microdatos se leen desde la Biblioteca (`DESUC_BIBLIOTECA`) y nunca se copian al repositorio ni al paquete.
- [x] Todo valor está a nivel `comuna18` (CUT 2018). Una comuna sin dato de una fuente no tiene fila, en vez de una fila con NA, y la documentación lo explica.
- [x] `data-raw/comunas_indicadores.R` reconstruye el dataset desde los archivos oficiales sin pasos manuales. Una persona puede agregar un año nuevo agregando un archivo y una entrada en una tabla de fuentes.
- [x] Hay tests de integridad: claves únicas (`comuna18`, `anio`, `fuente`, `indicador`); todos los `comuna18` existen en `regiones_y_comunas`; las proporciones están entre 0 y 1; 3 valores por fuente coinciden con la publicación oficial (archivo y celda citados en el test).
- [x] `R CMD check --as-cran` da 0 errors y 0 warnings, y el tamaño de `data/` no pasa el límite de CRAN (5 MB).
  - Nota (2026-11-26): 0 errors y 0 warnings. `data/comunas_indicadores.rda` pesa 88 KB.
- [x] Se registra `metodo = "sae"` para SAE, `"directa"` para estimaciones directas y `"censo"` para conteos, de modo que nunca se compare una serie de método distinto sin verlo.
  - Nota (2026-11-26): se agregó `"sae_sintetica"` para las comunas donde el MDSF asigna solo la estimación del modelo.
  - Nota (2026-11-26): Fase 6 llevada a la rama `uplift-fase-1`, commit `f13f5c5`. Los tests pasan en UTF-8 y en C (272 tests, 0 fallos). Sin push.

## 4. Recorridos de negocio

**Descargar una encuesta web de Alchemer.** Persona: Analista DESUC.

| Paso | Qué pasa | Módulos legacy | Fase |
|---|---|---|---|
| 1 | Pide las respuestas de la encuesta, página por página | `alchemer_functions`, `ds:api.alchemer.com` | 5 |
| 2 | Arma la base con una columna por pregunta y su etiqueta | `alchemer_functions` | 5 |
| 3 | Recodifica las categorías a valores etiquetados | `rec_labelled`, `rec_variables` | 2 |
| 4 | Tabula los resultados por segmento | `tablas_output` | 3 |

**Tabular resultados con diseño muestral.** Persona: Analista DESUC.

| Paso | Qué pasa | Módulos legacy | Fase |
|---|---|---|---|
| 1 | Agrupa escalas likert de 5 o 7 a 3 categorías | `rec_variables` | 2 |
| 2 | Ordena regiones y comunas de norte a sur | `region_orden`, `comuna_orden`, `ds:regiones_y_comunas` | 2 |
| 3 | Calcula proporciones e intervalos por segmento | `tablas_output`, `tablas_survey` | 3 |
| 4 | Grafica la escala positivo, neutro y negativo | `graficos_output`, `helpers_variables` | 4 y 2 |
| 5 | Imprime las tablas con formato DESUC | `output_print`, `format_print` | 4 |

**Revisar el avance del terreno en SurveyToGo.** Persona: Coordinadora de terreno.

| Paso | Qué pasa | Módulos legacy | Fase |
|---|---|---|---|
| 1 | Fija el rango de fechas con la zona horaria de la API | `sg_date` | 5 |
| 2 | Consulta las entrevistas del estudio | `sg_get`, `ds:api.dooblo.net` | 5 |
| 3 | Baja los datos individuales de cada entrevista | `sg_get_data`, `sg_get` | 5 |
| 4 | Estima la edad de cada encuestado a partir de su RUT | `edad_rut` | 2 |

**Clasificar hogares por GSE AIM 2023.** Persona: Analista DESUC. Este flujo no está en `topology.json`; se deriva del export `rec_nse_aim2023` y necesita confirmación de una persona.

| Paso | Qué pasa | Módulos legacy | Fase |
|---|---|---|---|
| 1 | Valida educación, ocupación y tramo de ingreso del principal sostenedor | `rec_nse_aim2023` | 1 |
| 2 | Asigna a cada hogar su grupo E, D, C3, C2, C1b, C1a o AB | `rec_nse_aim2023` | 1 |

## 5. Behavior Contract

Son las reglas P0 que deben probarse antes de cerrar la fase que cubre su módulo. Se convierten en la suite de regresión, junto con la línea base de la Fase 1 (`analysis/desuctools/BASELINE.md`), que el código nuevo debe reproducir salvo los cambios aprobados.

| Regla | Qué fija | Módulo | Fase | Estado |
|---|---|---|---|---|
| RULE-003 | `prop_val` = casos válidos de la categoría / casos válidos del segmento; missing = NA | `tablas_output` | 3 | Confirmada por una persona |
| RULE-006 | Media ponderada: `casos`, `casos_val`, `mean` de los válidos; sin válidos → NA | `tablas_output` | 3 | Confirmada por una persona |
| RULE-022 | El GSE se asigna en el orden de entrada; entradas repetidas no se reordenan | `rec_nse_aim2023` | 1 | Confirmada por una persona (el código actual la viola; la Fase 1 la cumple) |
| RULE-002 | `prop` = casos de la categoría / total del segmento; 0/0 vale 0 | `tablas_output` | 3 | High, sin revisión humana |
| RULE-005 | Con `total = TRUE`, el segmento "Total" suma los casos de todos los segmentos | `tablas_output` | 3 | High, sin revisión humana |
| RULE-010 | `svy_tabla_vars_segmentos` solo acepta `tbl_svy` o `survey.design2` | `tablas_survey` | 3 | High, sin revisión humana |
| RULE-011 | Pregunta y segmento deben existir en `.df$variables` | `tablas_survey` | 3 | High, sin revisión humana |
| RULE-012 | `casos_unwt`, `casos` (total con SE) y `prop` con IC logit al nivel `level` | `tablas_survey` | 3 | High, sin revisión humana |
| RULE-013 | `prop_val` con diseño: total de la categoría / suma de totales no missing; sin IC | `tablas_survey` | 3 | High, sin revisión humana |
| RULE-014 | Media con diseño: `casos`, `casos_val`, `mean` con IC y SE | `tablas_survey` | 3 | High, sin revisión humana |
| RULE-019 | Educación, ocupación y tramo deben tener el mismo largo | `rec_nse_aim2023` | 1 | High, sin revisión humana |

**No están en el contrato:** las reglas P0 RULE-001, 004, 007, 015, 020, 021 y 030, que una persona marcó como incorrectas o no deseadas. Cada una está en la sección 7 como pregunta abierta y bloquea la fase de su módulo. Las reglas P0 sin revisión humana tienen confianza High; ninguna P0 con confianza menor queda en el contrato.

## 6. Estrategia de validación

| Fase | Caracterización | Contrato (reglas P0) | Doble ejecución | Propiedades | UAT manual |
|---|---|---|---|---|---|
| 1 | Sí: los 48 exports | RULE-019, 022 | Contra la tabla del manual AIM (210 celdas) | Sí: orden preservado con entradas aleatorias, repetidas y con NA | Un analista re-corre una base real y revisa la distribución GSE |
| 2 | Sí | — (P1/P2) | No | Sí: `rev_niveles(rev_niveles(x)) == x` | No |
| 3 | Sí | RULE-002, 003, 005, 006, 010–014 | Sí: `srvyr` contra `survey` sobre los fixtures | Sí: `prop` suma 1 por segmento; `prop_val` suma 1 sobre válidos | Un analista compara un informe real antes y después |
| 4 | Sí, con snapshots `vdiffr` | — | No | No | Revisión visual de un informe PDF |
| 5 | Sí, con fixtures `httptest2` | — | Sí: base de `alch_create_df` antes y después sobre las mismas respuestas grabadas | No | Una coordinadora baja un estudio real |

## 7. Preguntas abiertas

Cada pregunta la decide una persona antes de que empiece la fase indicada. Marcar la casilla y escribir la decisión debajo.

**Reglas marcadas por la revisión (`RULE_REVIEWS.md`)**

- [x] **Q-001 (RULE-001, Fase 3).** Revisión: *"Un peso NA debe excluir solo ese caso y entregar un warning respecto del numero de casos peridos."* Por confirmar: ¿aplica igual en `tabla_categoria` (l.39-48) y a las filas con segmento NA, que hoy desaparecen?
  - **Decisión (2026-11-27):** un peso NA excluye solo ese caso, con un warning que indica cuántos casos se excluyeron, en `tabla_vars_segmentos` (y su versión survey) y en `tabla_categoria`. Las filas con segmento NA no desaparecen: el NA pasa a ser una categoría más del segmento, igual que en la pregunta (RULE-008).
- [x] **Q-004 (RULE-004, Fase 3).** Revisión: incorrecta. Propuesta: `tabla_categorias(miss = 9)` traduce el código a su etiqueta y la excluye de `prop_val`, igual que RULE-003 y RULE-013.
  - **Decisión (2026-11-27):** se corrige: `miss` acepta el código (9) o la etiqueta ("NS"); esa categoría queda con `prop_val` NA y fuera del denominador, igual que RULE-003 y RULE-013.
- [x] **Q-007 (RULE-007, Fase 3).** Revisión: incorrecta (una numérica con etiquetas solo para códigos perdidos debe promediarse). Por decidir: cómo se reconoce "solo códigos perdidos": ¿etiquetas cuyo valor está en `miss`, o un umbral de categorías?
  - **Decisión (2026-11-27):** una `haven_labelled` numérica cuyas etiquetas tienen todas su código en `miss` se trata como numérica: se calcula la media excluyendo esos códigos. Sin `miss`, sigue siendo categórica.
- [x] **Q-015 (RULE-015, Fase 3).** Revisión: *"se debe comparar la primera categoría dentro de un segmento con el resto de ellas. Será TRUE para cada categoría si los intervalos de confianza entre la primera categoría y la categoría de referencia no se solapan. Es FALSE para la primera categoría (que es la de referencia) y cualquiera otra categoría dentro del segmento con intervalos de confianza que se solapen con ella."* Por confirmar: ¿las categorías missing (NS/NR) entran en la comparación?, ¿qué hace `diff_sig` en variables numéricas?
  - **Decisión (2026-11-27):** cada categoría se compara contra la primera categoría válida del segmento (la referencia queda FALSE). Las categorías de `miss` y NA no entran: quedan con `diff_sig` NA y no pueden ser la referencia. En variables numéricas (una media por segmento), cada segmento se compara contra el primer segmento con la misma regla de no traslape.
- [x] **Q-020 (RULE-020, Fase 1).** Revisión: *"tanto .edu_jh como .ocu_jh tienen categorías de respuesta de 1 a 10."* Verificado contra las láminas 17–18 del manual: los mapeos actuales coinciden y el tramo ya es el YPCE (láminas 19 y 22). Por confirmar: commitear el cambio local del rango de `.ocu_jh`.
  - **Decisión (2026-11-26):** se conserva el cambio local (rango `.ocu_jh` 1–10) como parte de la Fase 1.
- [x] **Q-021 (RULE-021, Fase 1).** Revisión: la matriz debe coincidir con el manual. Dos celdas difieren de la lámina 14: Técnica/Univ incompleta × Empleados de oficina, YPCE7 (código C1a, manual C1b); Univ completa × Oficiales, operarios y artesanos, YPCE2 (código D, manual C3). Por confirmar: corregir ambas al valor del manual.
  - **Decisión (2026-11-26):** ambas celdas se corrigen al valor de la lámina 14 (C1b y C3), con un test de las 210 celdas.
- [ ] **Q-030 (RULE-030, Fase 2).** Revisión: incorrecta, sin nota. Por decidir: ¿2111 y 2112 cuentan como Rechazo (21)?, ¿qué hacer con 32x–38x?, ¿la etiqueta es "OH" o "UO"?
  - **Decisión parcial (2026-12-25):** 2111 y 2112 son Rechazo (21) y 240 es No contacto (22): es un código DESUC, equivalente a 2.21 de AAPOR 2023. Los códigos sin grupo quedan en NA con un warning. Siguen por decidir 201, 32x–38x y la etiqueta "OH" o "UO".

**Decisiones de contrato y de alcance**

- [x] **Q-CASOS_SE (Fase 3).** ¿Se conserva la columna `casos_se` en la salida con diseño complejo? Quitarla mejora la performance, pero cambia el esquema de la tabla larga.
  - **Decisión (2026-11-27):** argumento nuevo para omitir `casos_se`; por defecto se conserva, así que el esquema no cambia.
- [x] **Q-MOE (Fase 3).** `R/helpers_moe.R` es código muerto: ¿se elimina, o se exporta con tests? Exportarlo amplía la API.
  - **Decisión (2026-11-27):** se elimina `R/helpers_moe.R` (no está exportado; la API no cambia).
- [ ] **Q-045 (RULE-045, Fase 2).** ¿Cuál es la descripción oficial MINEDUC de 461, 561, 661 y 761? ¿La fusión de niveles es intencional? ¿`edu_*` debe leer `codigos_ensenanza` como fuente única?
- [ ] **Q-035 (RULE-035, Fase 5).** ¿Qué zona horaria espera SurveyToGo en los filtros de fecha?
- [ ] **Q-RUT (Fase 5).** ¿`rut_informacion` tiene base legal (Ley 19.628 / 21.719) para consultar datos del Registro Civil? Si no, se retira. Retirar un export cambia la API: requiere aprobación explícita aquí.
- [x] **Q-RMIN (antes de la Fase 1).** ¿Se sube `Depends` a `R (>= 4.4.0)` para cerrar CVE-2024-27322 (SEC-011), aceptando dejar fuera a usuarios con R 4.2 o 4.3?
  - **Decisión (2026-11-26):** `Depends: R (>= 4.4.0)`.
- [x] **Q-BENCH (antes de la Fase 1).** ¿Qué bases DESUC representan la carga real para los benchmarks (casos, variables, segmentos, respuestas de Alchemer)? Sin ellas, la línea base usa datos sintéticos de tamaño declarado.
  - **Decisión (2026-11-26):** datos sintéticos de tamaño DESUC, con los tamaños declarados en `BASELINE.md`.
- [ ] **Q-HARDEN.** ¿Se corre `/code-modernization:modernize-harden desuctools` antes de la Fase 1? SEC-002 (RUT reales en ejemplos) y SEC-008 (workflow sin `permissions:`) son baratos de cerrar y no dependen de este plan.
- [ ] **Q-INFRA (PREFLIGHT, respuesta 3: "Don't know").** ¿Hay infraestructura de build propia de DESUC, credenciales o variables de entorno que un recién llegado no adivinaría? ¿Cuándo hay que re-ejecutar `data-raw/`?
- [ ] **Q-THROTTLE (D08–D09, Fase 5).** Con httr2 ≥ 1.1.0, `sg_get` permite ráfagas de 120 requests y ya no reintenta los fallos de red. ¿Se restaura el límite estricto de 2 requests por segundo (`capacity = 2, fill_time_s = 1`) y el reintento ante fallos de red (`retry_on_failure = TRUE`)?
- [ ] **Q-CI-SECRETS (Fase 5).** Los tests de SurveyToGo llaman a la API real con las variables `SG_*`, y CI no define esos secretos. ¿Se reemplazan por fixtures grabados (recomendado), o se agregan secretos a CI?

**Datos comunales (Fase 6, agregados 2026-11-26)**

- [x] **Q-SAE6.** Elegiste "Usar estimaciones SAE oficiales", pero el MDSF no publica SAE para ninguno de los 6 indicadores actuales: educación superior, hacinamiento, allegamiento, servicios básicos, entorno y decil. Solo publica pobreza por ingresos, pobreza multidimensional e inseguridad alimentaria. ¿Qué se hace con esos 6?
  - (a) Se dejan de publicar, y la base comunal usa solo indicadores con SAE oficial.
  - (b) Se calculan por estimación directa desde los microdatos Casen, marcados con `metodo = "directa"`, con error estándar, y en NA donde la precisión no alcance (por ejemplo, CV > 30 %).
  - (c) Otra opción.
  Mientras no se decida, los valores actuales sin fuente documentada no pasan a la base nueva.
  - **Decisión (2026-11-26):** (b), estimación directa desde los microdatos Casen 2017, 2022 y 2024 con el diseño muestral, con `metodo = "directa"`, error estándar, n de hogares y NA si el CV supera 30 % o hay menos de 30 hogares (umbral elegido por el usuario).
- [x] **Q-NOMBRE.** Como la base incluye CASEN, ENUSC y Censo, `comunas_casen` ya no describe su contenido. ¿Se llama `comunas_indicadores`, o se usa otro nombre? ¿El CSV fuente se llama igual?
  - **Decisión (2026-11-26):** `comunas_indicadores`, con el dataset exportado y `data-raw/comunas_indicadores.csv`.
- [x] **Q-ANIOS-ENUSC.** ENUSC tiene estimaciones comunales directas en 2023 y 2025, y SAE experimental en 2024 (solo para victimización por delitos violentos, en 136 comunas). Además, cubre solo zonas urbanas. ¿Qué años e indicadores entran?
  - **Decisión (2026-11-26):** ENUSC 2023 y 2025, estimaciones comunales directas de los indicadores principales de victimización de hogares, con `metodo = "directa"` y `cobertura = "urbana"`. El SAE experimental 2024 no entra.
- [x] **Q-DESCARGA.** ¿Los archivos oficiales (tabulados SAE, ENUSC y Censo) se versionan en `data-raw/` (son pequeños y se puede reproducir sin red), o el script los descarga y solo se versiona el CSV final?
  - **Decisión (2026-11-26):** los tabulados oficiales pequeños (SAE, ENUSC, Censo) se versionan en `data-raw/`. El script descarga los microdatos Casen a una caché local ignorada por git y en `.Rbuildignore`; solo se versiona el resultado.

- [ ] **Q-HACINA (Fase 6, 2026-11-26).** El hacinamiento nacional de Casen 2024 con `ind_hacina` ≥ 2,5 personas por dormitorio da 4,08 % (EE 0,12). La tabla 78 de `Vivienda_Casen_2024.xlsx` del MDSF da 3,84 %. "Sin dato" coincide (0,02 %). ¿Qué filtro o ponderador usa el MDSF? Hasta resolverlo, `hacinamiento` 2024 queda con esta definición, documentada.

## 8. Aprobación

```
Approved by: Cristián Ayala  Date: 2026-11-26
Approval covers: Phase 1 only
Approved by: Cristián Ayala  Date: 2026-11-26
Approval covers: Phase 6
Approval covers: Phase 3 (2026-11-27; fixtures: 3 diseños sintéticos realistas)
```
