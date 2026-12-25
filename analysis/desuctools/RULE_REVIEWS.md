# Revisión de reglas — desuctools

Veredictos de una persona que conoce el negocio sobre las reglas P0 marcadas en `BUSINESS_RULES.md` (defecto sospechado, pregunta SME o confianza menor que High). `confirmed` = la regla es correcta y deseada; `wrong` = describe mal el código, o el código lo hace hoy y no debería; `discuss` = requiere discusión. Las notas están en palabras de quien revisó; el texto entre corchetes lo agregó la verificación contra el manual GSE AIM 2023. Fuente: `RULE_REVIEWS.json`.

| Rule | Verdict | When | Title | Note |
|---|---|---|---|---|
| RULE-001 | wrong | 2026-11-26 | Conteo ponderado por segmento × categoría | Un peso NA debe excluir solo ese caso y entregar un warning respecto del numero de casos peridos. |
| RULE-003 | confirmed | 2026-11-26 | Proporción válida (`prop_val`) en data.frame |  |
| RULE-004 | wrong | 2026-11-26 | `miss` en `tabla_categorias` sin traducir etiquetas |  |
| RULE-006 | confirmed | 2026-11-26 | Media ponderada de variable numérica (data.frame) |  |
| RULE-007 | wrong | 2026-11-26 | Cuándo se calcula proporción y cuándo media | (Elegido en respuesta a: ¿una numérica con etiquetas solo para códigos perdidos debe promediarse?) |
| RULE-015 | wrong | 2026-11-26 | Diferencia significativa por no traslape de IC | se debe comparar la primera categoría dentro de un segmento con el resto de ellas. Será TRUE para cada categoría si los intervalos de confianza entre la primera categoría y la categoría de referencia no se solapan. Es FALSE para la primera categoría (que es la de referencia) y cualquiera otra categoría dentro del segmento con intervalos de confianza que se solapen con ella. |
| RULE-020 | wrong | 2026-11-26 | NSE: rangos válidos y recodificación de educación y ocupación | tanto .edu_jh como .ocu_jh tienen categorías de respuesta de 1 a 10. Se puede ver en https://aimchile.cl/wp-content/uploads/2025/06/Actualizacion-y-Manual-GSE-AIM-2023.pdf (laminas 17 y 18). [Verificado contra el manual: P1 y P2 tienen 10 opciones; map_edu = c(1,1,2,3,3,4,4,4,5,5) y map_ocu = c(1,2,3,3,3,3,4,5,6,6) coinciden con las láminas 17-18. P4 pregunta el tramo según el tamaño del hogar (láminas 19 y 22), así que el tramo ya es el YPCE y no hace falta residentes. El árbol de trabajo ya cambia el rango de .ocu_jh a 1-10 (sin commit).] |
| RULE-021 | wrong | 2026-11-26 | NSE: matriz GSE AIM 2023 | Revisa la tabla completa de AIM 2023 en el informe correspondiente (https://aimchile.cl/wp-content/uploads/2025/06/Actualizacion-y-Manual-GSE-AIM-2023.pdf). [Comparadas las 210 celdas con la lámina 14: 208 coinciden, 2 difieren. edu 4 × ocu 4 (Técnica/Univ inc × Empleados de oficina), YPCE7: código C1a, manual C1b (ISE 1,188, lámina 10). edu 5 × ocu 2 (Univ completa × Oficiales, operarios y artesanos), YPCE2: código D, manual C3 (ISE 1,052, lámina 10).] |
| RULE-022 | confirmed | 2026-11-26 | NSE: asignación del GSE a cada fila |  |
| RULE-030 | wrong | 2026-11-26 | Disposición final de casos AAPOR |  |
