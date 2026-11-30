# INTENT — desuctools

- **Fecha:** 2026-11-25
- **Objetivo:** understand
- **Respuesta literal:** "Entenderlo primero"
- **Desde:** paquete R `desuctools` v0.2.0.9006 (R >= 4.2; R local 4.6.2), 29 archivos en `R/`, 24 en `tests/testthat/`, ~5.700 líneas R.
- **Hacia:** sin objetivo fijado aún; la evaluación (`assess`) recomendará uplift, transform o reimagine.
- **Ubicación del código:** la raíz de este repositorio, usada vía `--source`. No se creó `legacy/desuctools`: un symlink a la raíz del propio repo formaría un ciclo.

## Qué debe mantenerse cierto

Respuesta literal: "mejorar su performance,Corregir bugs"

- mejorar su performance (texto libre del usuario: objetivo de rendimiento, no una restricción de compatibilidad)
- Corregir bugs (arreglar errores conocidos en el camino)

No elegidas: el sistema actual no tiene que seguir funcionando en paralelo; no se exige comportamiento idéntico incluidas rarezas; no se pidió seguridad primero.

## Cambios deseados (agregados 2026-11-25)

Respuesta literal: "Sería útil eliminar la dependencia del paquete srvyr por la función survey_mean."

Alcance verificado en el código:
- `srvyr` no se usa solo por `survey_mean`: es el motor de `svy_tabla_var_segmento()` (`R/tablas_survey.R:64-118`). Usa `group_by()`/`summarise()` sobre `tbl_svy`, más `unweighted()`, `survey_total()`, `survey_prop(prop_method = "xlogit")` y `survey_mean()`. También usa `as_survey_design()` en `tabla_vars_segmentos.survey.design2` (`R/tablas_survey.R:261`).
- Reemplazo: llamar `survey` directamente (`svyby` con `svytotal`, `svymean` y `svyciprop(method = "xlogit")`). `survey` pasa de `Suggests` a `Imports`, y `srvyr` pasa a `Suggests` (tests y README).
- API: el método `tabla_vars_segmentos.tbl_svy` se mantiene. El dispatch S3 es por nombre de clase y no requiere importar `srvyr`. Un `tbl_svy` también hereda de `survey.design2`.
- Riesgos de equivalencia, a fijar con tests de caracterización antes del cambio: celdas vacías (`.drop = FALSE` entrega ceros; `svyby` las omite), nombres y orden de columnas (`_se`, `_low`, `_upp`), `casos_se` y los IC xlogit.
- Conecta con el ítem 6 de deuda técnica (ASSESSMENT.md): la reescritura puede preparar los factores una sola vez, en vez de V×S veces.

## Cambios deseados (agregados 2026-11-26): datos comunales

Respuesta literal: "Adicionalmente, para esta modernización es actualizar en regiones_y_comunas.csv el dato de educ_sup_com	hacinamiento	allegamiento_int	carente_ser_bas	carente_entorno	decil a partir de datos de las encuestas CASEN. Aún mejor sería tener una base de datos adicional en que se registren esas variables a partir de datos de encuesta casen 2024, 2022 y 2017. De esta forma se puede tener una base de datos con información comunal a lo largo del tiempo que pueda ser actualizada también. Esto permite que regiones_y_comunas.csv quede solo con información administrativa mientras que comunas_casen.csv contenga la información comunal que es útil para calificar comunas en muestras y análisis. Podría complementarse con datos de victimización desde la ENUSC y porcentaje de población migrante desde el Censo."

Decisiones del usuario (pop-up, 2026-11-26):
- **Columnas en `regiones_y_comunas`:** "Quitarlas ahora". Es un cambio de la API exportada, aprobado explícitamente; la restricción del preflight queda exceptuada solo para estas 6 columnas.
- **Método:** "Usar estimaciones SAE oficiales".
- **Fuentes:** "CASEN + ENUSC + Censo".
- **Formato:** "Largo": una fila por comuna × año × indicador.
- **Q-SAE6 (6 indicadores sin SAE):** "Directa con error": estimación directa desde los microdatos Casen, con error estándar.
- **Q-NOMBRE:** "comunas_indicadores".
- **Q-ANIOS-ENUSC:** "2023 y 2025 directas".
- **Q-DESCARGA:** "Tabulados sí, microdatos no".
- **Umbral de precisión:** "CV > 30 % o n < 30" pasa a NA.

Verificado en fuentes públicas (2026-11-26):
- **MDSF:** publica estimaciones comunales SAE de pobreza por ingresos y pobreza multidimensional para Casen 2017, 2022 y 2024, y de inseguridad alimentaria para 2022 y 2024. **No publica SAE de** educación superior, hacinamiento, allegamiento, servicios básicos, entorno ni decil. Elegir SAE implica reemplazar esos 6 indicadores por los que sí tienen SAE (ver Q-SAE6 en el brief).
- **ENUSC:** estimaciones comunales directas en 2023 y 2025 (bienales), y SAE experimental de victimización por delitos violentos en 2024 (136 comunas). Solo cubre zonas urbanas, y no todas las comunas.
- **Censo:** el porcentaje de población inmigrante comunal es un conteo, no una estimación. Disponible para 2017 y 2024; los microdatos del Censo 2024 se publicaron el 2025-12-04.
- **Origen de los valores actuales:** las 6 columnas actuales de `data-raw/regiones_y_comunas.csv` no documentan año ni método. Se agregaron en commits de 2020-01 y 2020-04, probablemente con Casen 2017. No se pueden reproducir.

## Target versions

Ninguna verificada: objetivo "understand", sin migración de versión.

## Ítems abiertos

- Definir métricas de performance (qué funciones, qué cargas de datos) en `assess`.
- Listar bugs conocidos a corregir (issues de GitHub, NEWS.md).
