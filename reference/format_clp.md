# Dinero en formato CLP

Transforma número a texto como `CLP` con separación de miles con `.` y
decimales con `,`.

## Usage

``` r
format_clp(x, digits = 0, trim = FALSE)
```

## Arguments

- x:

  numeric

- digits:

  cantidad de dígitos del número entero que se quiere obtener. Por
  defecto digits = 0.

- trim:

  logical. Si es `FALSE` (por defecto), los textos se rellenan con
  espacios para que todos tengan el mismo ancho. Con `TRUE` no se
  agregan espacios, lo que conviene para insertar los valores en un
  párrafo.

## Value

character

## Examples

``` r

format_clp(1000000)
#> [1] "CLP 1.000.000"
format_clp(c(1, 1000000), trim = TRUE)
#> [1] "CLP 1"         "CLP 1.000.000"
```
