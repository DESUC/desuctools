# Repartir un total en enteros proporcionales

Reparte `n` unidades (por ejemplo, encuestas o puntos muestrales) en
proporción a `pob`, con el método del mayor resto. La suma del resultado
es siempre exactamente `n`.

## Usage

``` r
repartir_enteros(pob, n, minimo = 0)
```

## Arguments

- pob:

  numeric. Tamaño de cada grupo: población, viviendas o proporciones.
  Sin `NA` ni valores negativos.

- n:

  Entero. Total que se reparte.

- minimo:

  Entero. Asignación mínima de cada grupo con población. Por defecto 0.

## Value

integer del largo de `pob` y con sus nombres.

## Details

Con `minimo`, los grupos cuya cuota proporcional es menor que el mínimo
reciben el mínimo, y el resto se reparte en proporción a `pob` entre los
demás grupos. El paso se repite hasta que ningún grupo queda bajo el
mínimo. Por eso, con `minimo` la asignación deja de ser proporcional y
los ponderadores deben corregirlo.

Los grupos con población 0 reciben 0, también si hay un mínimo. Los
empates se resuelven por orden de aparición. No se verifica que la
asignación sea menor que la población del grupo.

## Examples

``` r
repartir_enteros(c(norte = 500, centro = 300, sur = 200), n = 7)
#>  norte centro    sur 
#>      4      2      1 

# Al menos 2 en cada grupo
repartir_enteros(c(norte = 900, centro = 80, sur = 20), n = 10, minimo = 2)
#>  norte centro    sur 
#>      6      2      2 
```
