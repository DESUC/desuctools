# Tabla con intervalos de confianza (obsoleta)

Nombre anterior de
[`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md), retirado en
2023. Se repone para que los scripts que lo usan sigan funcionando.
Emite un warning de obsolescencia y entrega la tabla de la función
actual, por lo que las columnas y el tratamiento de los `NA` son los de
[`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md).

## Usage

``` r
svy_tabla_var_segmentos(.df, .var, .segmentos = NULL, ...)
```

## Arguments

- .df:

  `tbl_svy` o `survey.design2`, data.frame con diseño de encuesta.

- .var:

  Variable de interés.

- .segmentos:

  [`vars()`](https://dplyr.tidyverse.org/reference/vars.html) o
  [`c()`](https://rdrr.io/r/base/c.html). Variables por las que se
  quiere segmentar `.var`.

- ...:

  Otros argumentos de
  [`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md), como
  `level` o `miss`.

## Value

tibble
