# Comparación entre intervalos de confianza

Determina diferencias significativas según intervalos de confianza
calculados con `survey`. Cada fila se compara contra la fila de
referencia: la primera fila válida (con casos, intervalo definido y que
no es una categoría missing). `diff_sig` es `TRUE` si los intervalos no
se traslapan, `FALSE` si se traslapan (o si es la referencia) y `NA` en
filas sin casos, sin intervalo o missing.

En [`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md), las
categorías se comparan dentro de cada segmento contra la primera
categoría; las medias se comparan contra el primer segmento.

## Usage

``` r
svy_diff_sig(.df, miss = NULL)
```

## Arguments

- .df:

  data.frame con variables `\\*_upp` y `\\*_low`. Si tiene `casos`, las
  filas con 0 casos quedan en `NA`; si tiene `pregunta_cat`, las
  categorías missing (`NA` y las de `miss`) quedan en `NA`.

- miss:

  chr vector. Categorías de `pregunta_cat` excluidas de la comparación.

## Value

data.frame
