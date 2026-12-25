# Tabla con intervalos de confianza

Devuelve tabla de frecuencias con intervalos de confianza para un nivel
`level`de significancia entre las categorías de respuesta de la variable
`.vars`.

Puede procesar varias variables y segmentos a la vez.

## Usage

``` r
svy_tabla_vars_segmentos(
  .df,
  .vars,
  .segmentos = NULL,
  miss = NULL,
  vartype = c("ci", "se"),
  level = 0.95,
  casos_se = TRUE,
  deff = FALSE
)
```

## Arguments

- .df:

  `tbl_svy` o `survey.design2`, data.frame con diseño de encuesta.

- .vars:

  c(). Variables de interés respecto.

- .segmentos:

  c(). Lista de variables por las que se quiere segmentar `.vars`.

- miss:

  chr vector. Categorías a excluir en el denominador de `prop_val` y
  `mean`.

- vartype:

  chr vector. Tipo de error para estimaciones (`ci`, `se`, etc.).

- level:

  double. Nivel de confianza para intervalos.

- casos_se:

  logical. Si es `FALSE`, omite las columnas `casos_se` y `casos_val_se`
  y no calcula esos errores estándar, lo que acelera el cálculo. Por
  defecto `TRUE`.

- deff:

  logical. Si es `TRUE`, agrega tres columnas para evaluar la precisión
  de cada estimación. Por defecto `FALSE`. Solo para diseños
  `survey.design2`.

  - `deff`: efecto de diseño de `prop` o `mean`. Compara la varianza
    estimada con la de una muestra aleatoria simple con reemplazo del
    mismo tamaño dentro del segmento, igual que
    `survey::svymean(deff = "replace")`. Es `NA` si no hay variabilidad.

  - `gl`: grados de libertad del segmento, UPM menos estratos con casos.
    Los intervalos de confianza no usan este valor, sino los grados de
    libertad del diseño completo.

  - `n_upm`: número de unidades primarias de muestreo con casos en el
    segmento.

  En variables numéricas las tres columnas consideran solo los casos
  válidos.

## Value

tibble

## Details

El intervalo de `prop` no está definido si la proporción es 0 o 1:
`prop_low` y `prop_upp` son `NaN` y `diff_sig` es `NA`.
