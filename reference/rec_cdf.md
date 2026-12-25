# Codigos de disposición final según AAPOR

Recodificación de códigos de disposición final de casos según AAPOR.

El grupo se obtiene de los dos primeros dígitos del código: 11, 12, 21,
22, 23, 31 y 39. Los códigos 400 a 499 son 40, no elegible. Hay tres
excepciones: 2111 y 2112 (rechazo del hogar y del seleccionado) son 21,
rechazo, y 240 es 22, no contacto.

El 240 no es un código de AAPOR, sino de los cuestionarios DESUC:
persona seleccionada no ubicable o que no puede atender. Equivale a
2.21, *Selected respondent unavailable*, que AAPOR (2023) ubica en 2.20,
*Non-contact*.

Los demás códigos (por ejemplo, 201 o 320 a 389) no tienen grupo: quedan
en `NA` y se informan con un warning. Los `NA` de entrada se mantienen
sin warning.

Tabla de códigos a partir de Casen 2015:

    val                                                      label
    110                                        Entrevista completa
    120                                         Entrevista parcial
    211                                   Se rechazó la entrevista
    2111                            Se rechazó la entrevista Hogar
    2112                     Se rechazó la entrevista Seleccionado
    212                               Se interrumpió la entrevista
    223                            Se impidió acceso a la vivienda
    224                   Vivienda ocupada sin moradores presentes
    225                  Informante no ubicable o no puede atender
    231                                      Muerte del informante
    232           Informante impedido físico/mental para contestar
    233                                         Problema de idioma
    236                                        Otra razón elegible
    311                                      No se envió a terreno
    317                         Area peligrosa o de difícil acceso
    318                      No fue posible localizar la dirección
    390                     Otra razón de elegibilidad desconocida
    410                                           Fuera de muestra
    451            Empresa, oficina de gobierno u otra institución
    452     Institución (Hospital, cárcel, asilo de ancianos, etc)
    453      Dormitorio colectivo (Militar, de trabajo, internado)
    454 Vivienda en demolición, incendiada, destruida o erradicada
    461                             Vivienda particular desocupada
    462                      Vivienda de veraneo o de uso temporal
    463                                     Otra razón no elegible

## Usage

``` r
rec_cdf(codigo)
```

## Arguments

- codigo:

  Código de disposición final de casos: número, o texto con el número.

## Value

vector `haven_labelled` con los códigos agrupados.

## See also

[`tasas_aapor()`](tasas_aapor.md) para calcular tasas de respuesta.

## Examples

``` r
rec_cdf(c(110, 212, 2111, 240))
#> <labelled<integer>[4]>
#> [1] 11 21 21 22
#> 
#> Labels:
#>  value                                label
#>     11            I - Entrevistas Completas
#>     12            P - Entrevistas Parciales
#>     21                         R - Rechazos
#>     22                     NC - No Contacto
#>     23               O - Otros, No Responde
#>     31        UH - Elegibilidad Desconocida
#>     39 OH - Elegibilidad Desconocida, Otros
#>     40                     NE - No Elegible
```
