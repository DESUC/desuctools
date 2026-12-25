# Tasas de resultado AAPOR

Calcula las tasas de respuesta (RR), cooperación (COOP), rechazo (REF) y
contacto (CON) de AAPOR a partir de los códigos de disposición final.
Agrupa los códigos con [`rec_cdf()`](rec_cdf.md).

## Usage

``` r
tasas_aapor(codigo, tabla = NULL, e = NULL, wt = NULL)
```

## Source

The American Association for Public Opinion Research, *Standard
Definitions: Final Dispositions of Case Codes and Outcome Rates for
Surveys*.

## Arguments

- codigo:

  Código de disposición final de cada caso (110, 2111, ...), o el grupo
  que entrega [`rec_cdf()`](rec_cdf.md) (11, 12, 21, ...).

- tabla:

  Vector con nombres para traducir códigos propios del cuestionario a
  códigos AAPOR, como `c("1" = 2111, "2" = 223)`. Los códigos de
  `codigo` que no están en los nombres se usan tal cual, por lo que
  `tabla` no debe reutilizar códigos AAPOR. Revisar la tabla en cada
  estudio: los códigos de la selección Kish no son iguales en todos los
  cuestionarios.

- e:

  numeric entre 0 y 1. Proporción estimada de elegibles entre los casos
  de elegibilidad desconocida.

- wt:

  numeric. Ponderador de cada caso, normalmente el inverso de la
  probabilidad de selección. Por defecto todos los casos pesan 1.

## Value

tibble con una fila por tasa y las columnas `tasa`, `numerador`,
`denominador` y `valor` (proporción). `valor` es `NA` si el denominador
es 0.

## Details

Con I = entrevistas completas (grupo 11), P = parciales (12), R =
rechazos (21), NC = no contacto (22), O = otros (23) y U = elegibilidad
desconocida (31 y 39):

    RR1   = I / (I + P + R + NC + O + U)       RR2   = (I + P) / mismo denominador
    RR3   = I / (I + P + R + NC + O + e * U)   RR4   = (I + P) / mismo denominador
    RR5   = I / (I + P + R + NC + O)           RR6   = (I + P) / mismo denominador
    COOP1 = I / (I + P + R + O)                COOP2 = (I + P) / mismo denominador
    COOP3 = I / (I + P + R)                    COOP4 = (I + P) / mismo denominador
    REF1, REF2, REF3 = R / denominador de RR1, RR3 y RR5
    CON1, CON2, CON3 = (I + P + R + O) / denominador de RR1, RR3 y RR5

Los casos no elegibles (40) no entran en ninguna tasa.

`e` es la proporción de casos de elegibilidad desconocida que se estima
elegible. No tiene valor por defecto porque depende del estudio: sin
`e`, las tasas que la usan (RR3, RR4, REF2 y CON2) son `NA`. Una opción
habitual es la proporción de elegibles entre los casos de elegibilidad
conocida; AAPOR pide informar cómo se obtuvo.

Cada caso debe aparecer una vez, con su disposición final. Los casos sin
grupo AAPOR y los `NA` se excluyen con un warning, lo que puede inflar
las tasas: conviene clasificarlos antes.

## Examples

``` r
codigos <- rep(c(110, 120, 2111, 223, 231, 317, 461), c(60, 5, 20, 10, 5, 8, 12))
tasas_aapor(codigos)
#> # A tibble: 16 × 4
#>    tasa  numerador denominador  valor
#>    <chr>     <dbl>       <dbl>  <dbl>
#>  1 RR1          60         108  0.556
#>  2 RR2          65         108  0.602
#>  3 RR3          60          NA NA    
#>  4 RR4          65          NA NA    
#>  5 RR5          60         100  0.6  
#>  6 RR6          65         100  0.65 
#>  7 COOP1        60          90  0.667
#>  8 COOP2        65          90  0.722
#>  9 COOP3        60          85  0.706
#> 10 COOP4        65          85  0.765
#> 11 REF1         20         108  0.185
#> 12 REF2         20          NA NA    
#> 13 REF3         20         100  0.2  
#> 14 CON1         90         108  0.833
#> 15 CON2         90          NA NA    
#> 16 CON3         90         100  0.9  
tasas_aapor(codigos, e = 0.9)
#> # A tibble: 16 × 4
#>    tasa  numerador denominador valor
#>    <chr>     <dbl>       <dbl> <dbl>
#>  1 RR1          60        108  0.556
#>  2 RR2          65        108  0.602
#>  3 RR3          60        107. 0.560
#>  4 RR4          65        107. 0.606
#>  5 RR5          60        100  0.6  
#>  6 RR6          65        100  0.65 
#>  7 COOP1        60         90  0.667
#>  8 COOP2        65         90  0.722
#>  9 COOP3        60         85  0.706
#> 10 COOP4        65         85  0.765
#> 11 REF1         20        108  0.185
#> 12 REF2         20        107. 0.187
#> 13 REF3         20        100  0.2  
#> 14 CON1         90        108  0.833
#> 15 CON2         90        107. 0.840
#> 16 CON3         90        100  0.9  

# Códigos propios del cuestionario: 1 es rechazo del hogar y 2, sin acceso
tasas_aapor(c(110, 110, 1, 2), tabla = c("1" = 2111, "2" = 223))
#> # A tibble: 16 × 4
#>    tasa  numerador denominador  valor
#>    <chr>     <dbl>       <dbl>  <dbl>
#>  1 RR1           2           4  0.5  
#>  2 RR2           2           4  0.5  
#>  3 RR3           2          NA NA    
#>  4 RR4           2          NA NA    
#>  5 RR5           2           4  0.5  
#>  6 RR6           2           4  0.5  
#>  7 COOP1         2           3  0.667
#>  8 COOP2         2           3  0.667
#>  9 COOP3         2           3  0.667
#> 10 COOP4         2           3  0.667
#> 11 REF1          1           4  0.25 
#> 12 REF2          1          NA NA    
#> 13 REF3          1           4  0.25 
#> 14 CON1          3           4  0.75 
#> 15 CON2          3          NA NA    
#> 16 CON3          3           4  0.75 
```
