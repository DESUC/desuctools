# Margen de error muestral

Margen de error (semiancho del intervalo de confianza) de una proporción
o de una media, a partir del tamaño muestral. Sirve para planificar
muestras y para informar la precisión en propuestas. Con la base de
datos disponible conviene estimar el error con el diseño, por ejemplo
con [`svy_tabla_vars_segmentos()`](svy_tabla_vars_segmentos.md).

## Usage

``` r
moe_prop(n, p = 0.5, N = Inf, deff = 1, conf = 0.95)

moe_mean(n, sd, N = Inf, deff = 1, conf = 0.95, usar_t = TRUE)
```

## Arguments

- n:

  numeric. Tamaño de la muestra.

- p:

  numeric. Proporción, entre 0 y 1. Por defecto 0.5, varianza máxima.

- N:

  numeric. Tamaño de la población. Con `Inf` (por defecto) o `NA` no se
  corrige por población finita. Si `N < n` el resultado es `NA`, con un
  warning.

- deff:

  numeric. Efecto de diseño. Por defecto 1, muestreo aleatorio simple.

- conf:

  numeric. Nivel de confianza. Por defecto 0.95.

- sd:

  numeric. Desviación estándar de la variable.

- usar_t:

  logical. Si es `TRUE` (por defecto), el valor crítico de la media es
  el de una t con `n - 1` grados de libertad; si es `FALSE`, el de una
  normal.

## Value

numeric. Margen de error en la escala de la variable: `0.031` equivale a
3,1 puntos porcentuales.

## Details

El error estándar es `sqrt(p * (1 - p) / n)` para una proporción
(aproximación de Wald) y `sd / sqrt(n)` para una media. Se multiplica
por `sqrt(deff)` y por la corrección de población finita,
`sqrt((N - n) / (N - 1))`.

La aproximación de Wald es poco fiable con muestras pequeñas o
proporciones cercanas a 0 o 1.

Los argumentos `n`, `p`, `sd`, `N` y `deff` aceptan vectores: deben
tener largo 1 o el largo del vector más largo.

## Examples

``` r
moe_prop(n = 1000)
#> [1] 0.03098975
moe_prop(n = c(400, 1000), N = 5000, deff = 1.5)
#> [1] 0.05756667 0.03395097
moe_mean(n = 400, sd = 12)
#> [1] 1.179556
```
