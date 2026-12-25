# Efecto de diseño de Kish por ponderación

Pérdida de precisión por la desigualdad de los ponderadores:
`n * sum(w^2) / sum(w)^2`. Vale 1 si todos los ponderadores son iguales.
El tamaño de muestra efectivo es `n / deff_kish(w)`.

**No es el efecto de diseño total.** No considera la conglomeración ni
la estratificación, y supone que los ponderadores no se relacionan con
la variable de interés. Para el efecto de diseño de una estimación, ver
`deff` en [`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md).

## Usage

``` r
deff_kish(w)
```

## Arguments

- w:

  numeric. Ponderadores. Los `NA` se excluyen con un warning. Los casos
  con ponderador 0 no aportan información y no se cuentan en `n`.

## Value

numeric de largo 1.

## Examples

``` r
w <- c(0.5, 0.8, 1, 1.2, 1.5)
deff_kish(w)
#> [1] 1.116

# Tamaño de muestra efectivo
length(w) / deff_kish(w)
#> [1] 4.480287
```
