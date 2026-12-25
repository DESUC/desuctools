# desuctools 0.3.0

## Cambios incompatibles

* Se eliminan `rec_ortografia()`, que no tenía uso, y el dataset `corpus_rae`, que solo usaba esa
  función.
* `rec_cdf()` clasifica tres códigos que antes quedaban en `NA`: 2111 y 2112 (rechazo del hogar y
  del seleccionado) son 21, rechazo, y 240 es 22, no contacto (código DESUC, equivalente a 2.21 de
  AAPOR). **Las tablas de disposición final de bases con esos códigos cambian.** Los demás códigos
  sin grupo, como 201, siguen en `NA`, ahora con un warning que los nombra. También acepta códigos
  como texto.
* `rec_labelled()` falla con un mensaje claro si un nombre de `ls_niveles` no tiene la forma
  "valor-Etiqueta". Antes generaba etiquetas `NA` sin aviso.

## Corrección de errores

* `rec_labelled()` ya no se detiene con valores sin categoría: quedan en `NA`, con un warning que
  los nombra. Los `NA` sin entrada en `ls_niveles` se mantienen. Acepta códigos finales negativos
  ("-88-No sabe"), que antes perdían el signo. Es unas 500 veces más rápida con 100 mil casos.
* `edad_rut()` acepta fecha-hora (`POSIXct`), que antes daba edades de millones de años, y devuelve
  `NA` si la fecha es `NA`, en vez de detenerse. Es unas 150 veces más rápida con 100 mil casos.
* `svy_tabla_vars_segmentos()` entrega siempre `NaN` en `prop_low` y `prop_upp`, y `NA` en
  `diff_sig`, si una categoría reúne el 100% del segmento. Antes el intervalo era `NaN` o [1, 1]
  según el redondeo de cada plataforma.
* Se repone `svy_tabla_var_segmentos()`, retirada en 2023 y todavía usada en scripts de proyectos.
  Está obsoleta: emite un warning y entrega la tabla de `svy_tabla_vars_segmentos()`.

## Funciones y argumentos nuevos

* `moe_prop()` y `moe_mean()`: margen de error muestral de proporciones y medias, con corrección de
  población finita y efecto de diseño.
* `deff_kish()`: efecto de diseño por desigualdad de los ponderadores. No considera la
  conglomeración.
* `repartir_enteros()`: reparte un total en enteros proporcionales por el método del mayor resto,
  con un mínimo opcional por grupo.
* `tasas_aapor()`: tasas de respuesta, cooperación, rechazo y contacto de AAPOR. El argumento
  `tabla` traduce códigos propios del cuestionario y `e` no tiene valor por defecto.
* `svy_tabla_vars_segmentos()` y `tabla_vars_segmentos()` tienen el argumento `deff`. Con
  `deff = TRUE` agregan `deff`, `gl` (grados de libertad) y `n_upm` de cada segmento. Solo para
  diseños `survey.design2`.
* `alch_create_df()` tiene los argumentos `expandir` y `sep`. Con `expandir = TRUE` crea una columna
  por subpregunta y une las respuestas múltiples en un texto. Por defecto no cambia la salida.
* `format_clp()`, `format_dinero()` y `format_num()` tienen el argumento `trim`. Con `trim = TRUE`
  no se rellena con espacios.

## Tests

* Tests para todo lo anterior. `deff`, `gl` y `n_upm` se contrastan con el paquete `survey`.
* Se actualizan dos tests que fallaban: la descarga binaria de `include_graphics2()` y el HTML de
  `kable_desuc()`, que cambió con las versiones nuevas de `knitr`.

# desuctools 0.2.0.9006

* **Cambio incompatible:** `regiones_y_comunas` queda solo con información administrativa (13
  variables). Se retiraron `educ_sup_com`, `hacinamiento`, `allegamiento_int`, `carente_ser_bas`,
  `carente_entorno` y `decil`, que no tenían año ni fuente documentados. Para obtener valores
  actualizados se usa `comunas_indicadores`; por ejemplo, para el hacinamiento 2024:
  `subset(comunas_indicadores, indicador == "hacinamiento" & anio == 2024)`, y se une por
  `comuna18`.
* Nuevo dataset `comunas_indicadores`: indicadores comunales en formato largo (comuna, año, fuente,
  indicador), con método, cobertura, n, error estándar e intervalo de confianza:
  * Casen 2024: estimación directa de los 6 indicadores anteriores. Solo se publica con al menos
    30 hogares y un CV de 30 % o menos.
  * SAE del MDSF de pobreza por ingresos y multidimensional, 2022 y 2024.
  * ENUSC 2023 y 2025: victimización de hogares, estimación directa en zonas urbanas.
  * Censo 2017 y 2024: proporción de inmigrantes internacionales.

* `svy_tabla_vars_segmentos()` y `tabla_vars_segmentos()` con diseño complejo se calculan
  directamente con `survey`, sin `srvyr`:
  * Son unas 12 veces más rápidas (20 variables × 5 segmentos: de 3,6 a 0,3 segundos).
  * Las estimaciones, errores estándar e intervalos son los mismos que antes (diferencia menor
    que 1e-10 en los tests de equivalencia).
  * Ahora funcionan con diseños posestratificados o calibrados (`survey::postStratify()`), que
    antes fallaban con "incorrect number of dimensions".
  * `srvyr` pasa de Imports a Suggests. Solo se usa con diseños de `srvyr` que no son
    `survey.design2` (por ejemplo, pesos replicados).
* `svy_tabla_vars_segmentos()` y `tabla_vars_segmentos()` con diseño complejo tienen el argumento
  `casos_se`. Con `casos_se = FALSE` omiten `casos_se` y `casos_val_se` y no calculan esos errores.
  Por defecto se mantienen.
* Se eliminó `R/helpers_moe.R`, código interno sin uso.
* Cambios de comportamiento en las tablas (corrección de bugs; los resultados pueden cambiar
  en bases ya procesadas):
  * `tabla_vars_segmentos()` y `tabla_categorias()` sin diseño complejo: un caso con ponderador
    NA se excluye y se avisa cuántos casos se excluyeron. Antes, la celda completa quedaba en 0.
  * `tabla_vars_segmentos()` sin diseño complejo: las filas con segmento NA forman la categoría
    NA del segmento (y cuentan en el total). Antes desaparecían sin aviso.
  * `tabla_categorias(miss = 9)` excluye la categoría etiquetada con el código 9 de `prop_val`,
    como las demás funciones. Antes solo funcionaba con la etiqueta (`miss = "NS"`).
  * Una variable labelled cuyas etiquetas son todas códigos de `miss` (por ejemplo, edad con
    `NS = 99`) se trata como numérica: se calcula la media sin esos códigos.
  * `svy_diff_sig()` compara cada categoría contra la primera categoría válida del segmento;
    las categorías de `miss` y NA quedan en NA. En medias, cada segmento se compara contra el
    primero. Antes, una categoría era significativa si no se traslapaba con alguna otra.
    Nuevo argumento `miss`.
* `rec_nse_aim2023()` (corrección de bugs; los GSE asignados pueden cambiar en bases ya procesadas):
  * Cada persona recibe el GSE de su propia combinación, en el orden de entrada. Antes, con
    combinaciones repetidas o con algún NA/99, `merge()` reordenaba las filas y el GSE quedaba
    asignado a otras personas sin aviso.
  * La matriz coincide con la lámina 14 del manual AIM 2023. Cambian dos celdas: Técnica o
    universitaria incompleta × Empleados de oficina en YPCE7 pasa de C1a a C1b, y Universitaria
    completa × Oficiales, operarios y artesanos en YPCE2 pasa de D a C3.
  * `.ocu_jh` acepta los 10 códigos del cuestionario (antes 1-9). La documentación describe los
    códigos crudos del cuestionario y ya no menciona un argumento `residentes`.
* `DESCRIPTION`: se requiere R >= 4.4.0 (CVE-2024-27322) y se declaran las versiones mínimas
  que el código usa: httr2 >= 1.1.0, purrr >= 1.0.0, rlang >= 1.1.0 y tidyr >= 1.3.0.
* Tests: caracterización de los 48 exports y tests independientes del locale y de las
  credenciales del entorno.

* Se hacen explícitos los estados de las funciones que consultan APIs externas:
  * `alch_get_survey_responses()` y `alch_get_survey_contacts()` comparten una única
    implementación interna de validación y paginación (`alch_get_paginado()`). Con
    `page = "all"`, si Alchemer responde `result_ok = FALSE` se entrega un error con el
    mensaje de la API (antes fallaba con un error críptico).
  * `sg_get()`: cuando la consulta falla, el error indica la operación consultada (antes se
    obtenía un error sobre un objeto `try-error`). Si la respuesta tiene un tipo de
    contenido no soportado se mantiene el retorno `NULL`, pero ahora con un `warning`.
  * `sg_get_data()`: `type` usa por defecto `"application/json"` (el valor anterior, `NA`,
    hacía fallar la función si no se indicaba `type`).
  * `sg_date()`: la hora para objetos `Date` ya no depende de la codificación del sistema
    (en locale `C` se generaba una fecha sin hora). Error claro si `hora` tiene más de un
    valor.
  * `include_graphics2()`: en salida LaTeX, la decisión entre figura original, figura
    alternativa o `handler` queda en una función interna (`latex_img_estado()`). La figura
    que se termina usando es la que se revisa para descargar si es URL.
* Nuevos tests con respuestas HTTP simuladas (sin red ni credenciales) para la paginación de
  Alchemer y los estados de `sg_get()`.

# desuctools 0.2.0.9005

* Se corrige `comuna_orden()` para que funcione al llamarla mediante
  `desuctools::comuna_orden()` sin adjuntar previamente el paquete.

# desuctools 0.2.0.9004

* Nueva función `comuna_orden()` para convertir CUT comunal (numérico o character, con
  o sin ceros a la izquierda) al nombre de la comuna, como factor ordenado geográficamente
  de norte a sur (o como vector `labelled`), a partir de los datos de `regiones_y_comunas`.
  Emite un `warning` (y retorna `NA`) cuando el CUT ingresado no corresponde a ninguna
  comuna conocida.
* `region_orden()` queda en su propio archivo `R/region_orden.R` (antes compartía archivo
  con `comuna_orden()`).
* Se corrige `NOTE` de `R CMD check` (`no visible binding for global variable`) agregando
  `regiones_y_comunas` a `utils::globalVariables()`.
* Se evita que los tests que dependen de la API externa de Alchemer
  (`test-alch_create_df.R`, `test-alch_get_survey_responses.R`) fallen con `ERROR` cuando
  el servicio no responde (p.ej. timeout HTTP 504): ahora usan `skip_on_cran()` y
  `testthat::skip()` ante errores de red, en vez de abortar el archivo de tests completo.

# desuctools 0.2.0.9003

* Mejoras en `svy_tabla_vars_segmentos()` y `tabla_vars_segmentos()` para diseños de encuesta:
  * Corrección: los códigos de `miss` (p.ej. `9`) ahora se reconocen en variables `labelled` aunque el factor muestre la etiqueta (antes quedaban en el denominador de `prop_val`).
  * `prop_val` es `NA` (antes `NaN`) cuando un segmento no tiene casos válidos.
  * Se acepta `.vars` y `.segmentos` con la misma variable (antes fallaba).
  * Una columna llamada `total` en los datos ya no interfiere con el cálculo del total.
  * Error claro cuando `.var` o `.segmento` no existen en los datos.
  * `svy_tabla_vars_segmentos()` acepta también objetos `survey.design2`.
  * El denominador de casos válidos se calcula sin una segunda agregación sobre el diseño (más rápido); se elimina la columna `casos_val_se` en tablas categóricas.
* `tabla_vars_segmentos()` con `data.frame`: los códigos de `miss` (p.ej. `9`) ahora también se reconocen en variables `labelled` y se excluyen del denominador de `prop_val`, alineando el comportamiento con el método para diseños de encuesta.
* Se elimina la dependencia de `sjmisc`:
  * `rec_cat_5a3()` y `rec_cat_7a3()` usan ahora un recodificador interno que soporta rangos (`a:b`), valores separados por coma y `else` (los `NA` se mantienen como `NA`).
  * `frq_trunc()` calcula la tabla de frecuencias internamente y retorna una `data.frame` con columnas `val`, `label`, `frq`, `raw.prc` y `cum.prc`; recibe un vector como primer argumento en vez de `...`.
* Se actualiza `README.Rmd` (pipe nativo `|>` y tidyselect en `tabla_vars_segmentos()`).

# desuctools 0.2.0.9002

* Correcciones para pasar R CMD check.

# desuctools 0.2.0.9001

* `tabla_vars_segmentos()` queda como punto de entrada principal con despacho S3.
* Nuevos métodos S3 para `tabla_vars_segmentos`: `data.frame`, `tbl_svy` y `survey.design2`.
* `svy_tabla_vars_segmentos()` se mantiene por compatibilidad y ahora delega en `tabla_vars_segmentos()`.
* Se corrige bug en `svy_tabla_vars_segmentos()` por validación de clase (`inherits(.df, "tbl_svy")`).
* Selección de variables y segmentos con tidyselect en todos los métodos de `tabla_vars_segmentos` (`starts_with()`, `all_of()`, `c(...)`) y compatibilidad con estilo previo `vars(...)`.
* Lógica explícita por tipo de variable en `.vars`:
  * Categóricas (incluye `haven_labelled` con labels): cálculo de `prop` y `prop_val`.
  * Numéricas: salida con `pregunta_cat == "mean"` y cálculo de `mean` (excluyendo `NA` y `miss`).
* En métodos de encuesta, variables numéricas ahora soportan errores de estimación para media vía `vartype` (`ci`, `se`).
* Ajustes de documentación (`roxygen`/`NAMESPACE`/`.Rd`) para nuevos métodos, argumentos y reglas de cálculo.
* Actualización y ampliación de tests en tablas de output y survey (despacho S3, tidyselect, `prop`/`prop_val`, `mean`).
* Nueva función para obtener información a partir de un rut: `rut_información`.

# desuctools 0.1.5.9010

* Creación de función `rec_nse_aim2023` para clasificar a personas según criterio 
de AIM 2023. Reemplaza antigua función `calculo_nse` por estár desactualizada.

# desuctools 0.1.5.9009

* Se agrega la función `sg_date` para formatear fechas según los requerimientos de la 
API de SurveyToGo.
* Se agregan funciones para codificar a factores variables habituales en bases de 
datos del [Ministerio de Educación](https://centroestudios.mineduc.cl/datos-abiertos/)

# desuctools 0.1.5.9008

* Se agrega la función `edad_rut` para calcular la edad utilizando el rut.

# desuctools 0.1.5.9007

* Se agrega la función `rec_labelled` para facilitar la recodificación de variables en formato labelled.
* Función para bajar y leer bases spss desde Alchemer.

# desuctools 0.1.5.9006

* Aumentar la cantidad de encuestas que descarga la función `sg_get`.

# desuctools 0.1.5.9005

* Actualizar función `sg_get` para lidiar con errores.

# desuctools 0.1.5.9004

* Actualizar función `sg_get` con el paquete `httr2`. 
Tiene sencillas maneras de controlar la cantidad de request por segundo y re--intentos.
* Remover dependencia de `httr`.
* Actualización de funciones para eliminar advertencias y errores.

# desuctools 0.1.5.9003

* Agregar pausa a llamados a API de SurveyToGo `sg_get`.
* Subir requerimientos de paquetes.

# desuctools 0.1.5.9002

* Cambio de caracteres en el nombre de regiones en función `region_orden`.

# desuctools 0.1.5.9001

* Added a `NEWS.md` file to track changes to the package.

## New functions

* Función `is_email` para validar sintaxis de correos electrónicos.
* Función `svy_tabla_vars_segmentos` para obtener estadísticos de multiples variables y segmentos.
* Función `fct_case_when` a partir de @pewmethods.
* función `rec_ortografia` para corregir ortografía de palabras.
* función `format_num` para impresión de número con separador de miles.
* función `region_orden` para pasar de regiones como números a factor ordenadoh de norte a sur.
* función `sg_get` para rescatar información de SurveyToGo desde su 
           [REST API](https://support.dooblo.net/hc/en-us/articles/208294645-How-To-Use-The-SurveyToGo-REST-API).
* función `varnames_to_label` para simplificar nombre de bases de datos obtenidas desde
      servicios web.
           
## Features

* Agregar columna `comuna18` para tener el código comunal luego de la creación de la región del Ñuble en 2018.
* Nuevas variables en `regiones_y_comunas` para ajustes de no respuesta.
* Base de datos con `codigos_ensenanza` para tener equivalencias y descripción de la nomenclatura utilizada por MINEDUC en sus bases de datos.

## Gráfico

* Función `gg_bar_3_niveles_stack`.

## Bug fix

* Correccion de bug por `get_label`.
* En `tabla_vars_segmentos` si una variable no tiene etiquetas, deja pregunta_lab en blanco.
* Corrección y simplificación de `shift_missing` para que mantenga atributos de variables de clase `haven_labelled`.
* Corregir test para missings en `tabla_vars_segmentos`.
* Actualizar testthat a 3a edición.
