# Construye tibble de respuestas desde la lista de Alchemer

Construye una tabla (tibble) a partir de la salida de la API de Alchemer
(objeto devuelto por `alch_get_survey_responses`). Extrae para cada
pregunta los campos `id`, `question` y `answer`, pivotea las respuestas
a formato ancho (una fila por respuesta) creando columnas `var<id>` y
asigna la etiqueta de variable (atributo `"label"`) con el texto de la
pregunta (etiquetas HTML son limpiadas).

## Usage

``` r
alch_create_df(ls_alchemer, expandir = FALSE, sep = " | ")
```

## Arguments

- ls_alchemer:

  List. Objeto parseado de la API de Alchemer; debe contener el elemento
  `data` con las respuestas (lista de respuestas).

- expandir:

  logical. Si es `TRUE`, crea una columna de texto por subpregunta y
  reúne en un texto las respuestas múltiples. Por defecto `FALSE`.

- sep:

  character. Separador de las respuestas múltiples cuando
  `expandir = TRUE`.

## Value

Tibble. Una fila por respuesta de encuesta con las columnas de metadatos
originales y columnas de respuesta llamadas `var<id>`. Cada columna de
respuesta recibe el atributo `"label"` con la pregunta correspondiente
(texto limpio).

## Details

- Si una pregunta no tiene `answer`, el valor resultante será `NA`.

- Con `expandir = FALSE`, las subpreguntas y las opciones marcadas que
  Alchemer entrega fuera de `answer` no se incluyen. Un `answer` con
  varios valores queda como columna de lista, y la función falla si esa
  misma respuesta viene como texto en otra encuesta: usar
  `expandir = TRUE`.

- Con `expandir = TRUE`, cada subpregunta (matrices y grillas) queda en
  una columna `var<id>_<id de la subpregunta>`, con la etiqueta
  `"pregunta - subpregunta"`. Las opciones marcadas de una misma
  pregunta se unen con `sep`. Todas las columnas `var*` son de texto.

- La función asume que `ls_alchemer[["data"]]` es una lista con la
  estructura estándar de la API (cada elemento contiene sub-listas con
  elementos `id`, `question`, `answer` entre otros).

## Examples

``` r
if (FALSE) { # \dontrun{
resp <- alch_get_survey_responses(survey_id = 8487186)
df <- alch_create_df(resp)
head(df)
# una columna por subpregunta y respuestas múltiples en un texto
alch_create_df(resp, expandir = TRUE)
# ver label de la columna var3
attr(df$var3, "label")
} # }
```
