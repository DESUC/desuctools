# Clasificación NSE AIM 2023

Clasifica el nivel socioeconómico (GSE) según la actualización AIM 2023,
usando:

- `.edu_jh`: educación del principal sostenedor del hogar (códigos del
  cuestionario P1: 1-10, 99 = NS/NR)

- `.ocu_jh`: ocupación del principal sostenedor del hogar (códigos del
  cuestionario P2: 1-10, 99 = NS/NR)

- `.tramo_ingreso`: tramo de ingreso autónomo per cápita equivalente
  (P4: 1-7, 99 = NS/NR). El cuestionario AIM ya pregunta el tramo según
  el número de personas del hogar (P3), por lo que el tramo es
  directamente el YPCE.

La función recodifica los códigos del cuestionario a los niveles AIM
(educación 1-5, ocupación 1-6) y asigna el GSE con la matriz de la
lámina 14 del manual. Un 99 o un NA en cualquier insumo da NA.

Devuelve el GSE (E, D, C3, C2, C1b, C1a, AB) como vector labelled (1-7)
o factor ordenado.

### Preguntas:

#### Educación del jefe de hogar

`edu_jh`: ¿Cuál es el nivel educacional alcanzado (último año aprobado)
por el principal sostenedor del hogar?

- 1 a 1 Sin estudios formales

- 2 a 1 Básica incompleta / primaria o preparatoria incompleta

- 3 a 2 Básica completa / primaria o preparatoria completa

- 4 a 3 Media científico humanista o media técnico profesional
  incompleta / humanidades incompleta

- 5 a 3 Media científico humanista o media técnico profesional completa
  / humanidades completa

- 6 a 4 Instituto técnico (CFT) o instituto profesional incompleto
  (carreras 1 a 3 años)

- 7 a 4 Instituto técnico (CFT) o instituto profesional completo
  (carreras 1 a 3 años) / hasta suboficial de FF.AA./Carabineros

- 8 a 4 Universitaria incompleta (carreras de 4 o mas años)

- 9 a 5 Universitaria completa (carreras de 4 o mas años) / oficial de
  FF.AA./Carabineros

- 10 a 5 Postgrado (Postítulo, Máster, Magíster, Doctor)

#### Ocupación del jefe de hogar

`ocu_jh` ¿Cuál de las siguientes ocupaciónes corresponde al trabajo del
principal sostenedor del hogar?  
(SI EL PRINCIPAL SOSTENEDOR DEL HOGAR ESTA CESANTE O ES JUBILADO,
PREGUNTAR POR LA ULTIMA OCUPACION REMUNERADA QUE TUVO)  
(SI EL PRINCIPAL SOSTENEDOR TIENE MAS DE 1 TRABAJO, DEBE REGISTRARSE EL
DE MAYOR INGRESO)

- 1 a 1 Trabajadores no calificados en ventas y servicios, peones
  agropecuarios, forestales, construcción, etc.

- 2 a 2 Obreros, operarios y artesanos de artes mecánicas y de otros
  oficios

- 3 a 3 Trabajadores de los servicios y vendedores de comercio y
  mercados

- 4 a 3 Agricultores y trabajadores calificados agropecuarios y
  pesqueros

- 5 a 3 Operadores de instalaciones y máquinas y montadores /
  conductores de vehículos

- 6 a 3 Otros grupos no identificados (incluye rentistas, incapacitados,
  etc.)

- 7 a 4 Empleados de oficina públicos y privados

- 8 a 5 Técnicos y profesionales de nivel medio (incluye hasta
  suboficiales FF.AA./Carabineros)

- 9 a 6 Alto ejecutivo (gerente general o gerente de area o sector) de
  empresa privadas o públicas. Director o dueño de grandes empresas.
  Alto directivo del poder ejecutivo, de los cuerpos legislativos y de
  la administracion publica (incluye oficiales de FF.AA./carabineros)

- 10 a 6 Profesionales, científicos e intelectuales

## Usage

``` r
rec_nse_aim2023(.edu_jh, .ocu_jh, .tramo_ingreso, factor = FALSE)
```

## Source

https://aimchile.cl/wp-content/uploads/2025/06/Actualizacion-y-Manual-GSE-AIM-2023.pdf

## Arguments

- .edu_jh:

  Integer. Vector de códigos de educación del cuestionario (P1 AIM:
  1-10, 99 = NS/NR).

- .ocu_jh:

  Integer. Vector de códigos de ocupación del cuestionario (P2 AIM:
  1-10, 99 = NS/NR).

- .tramo_ingreso:

  Integer. Vector de tramo de ingreso (1-7, 99 = NS/NR).

- factor:

  logical. Si es `TRUE`, retorna factor ordenado; si es `FALSE`, retorna
  labelled.

## Value

labelled. Vector con la clasificación GSE.

## Examples

``` r
personas <- data.frame(
  edu_jh        = c(3L, 10L, 2L, 99L),
  ocu_jh        = c(1L, 9L, 7L, 3L),
  tramo_ingreso = c(4L, 7L, 3L, 2L)
)
personas$gse <- rec_nse_aim2023(
  personas$edu_jh,
  personas$ocu_jh,
  personas$tramo_ingreso
)
personas
#>   edu_jh ocu_jh tramo_ingreso gse
#> 1      3      1             4   3
#> 2     10      9             7   7
#> 3      2      7             3   2
#> 4     99      3             2  NA
```
