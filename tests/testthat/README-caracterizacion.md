# Tests de caracterización

Los archivos `test-caracterizacion-*.R` fijan el comportamiento **actual**
(legacy) de los 48 exports de desuctools. Sirven para demostrar que un
refactor no cambia resultados. No corrigen defectos: un defecto conocido se
fija tal como está, con el comentario `# defecto conocido: RULE-0NN (cambia en Fase N)`.
Cuando esa fase cambie el comportamiento, el test se actualiza en el mismo
cambio y se anota en `NEWS.md`.

Cada test nombra la regla que fija (`RULE-NNN` de
`analysis/desuctools/BUSINESS_RULES.md`) o el delta (`Dnn` de
`DELTA_CATALOG.md`) en su descripción.

## Cómo correrlos

Desde la raíz del paquete:

```sh
R_ENVIRON_USER=/dev/null LANG=en_US.UTF-8 Rscript -e 'testthat::test_local(".", filter = "caracterizacion")'
R_ENVIRON_USER=/dev/null LANG=C LC_ALL=C Rscript -e 'testthat::test_local(".", filter = "caracterizacion")'
```

Con `LANG=C` se omiten 4 tests a propósito. Las etiquetas de
`edu_fct_cod_ense` y los warnings de `janitor::make_clean_names` dependen del
locale (D15/D16). Cualquier otra omisión es un error.

No usan red. Toda llamada HTTP se simula con
`httr2::local_mocked_responses()` o `testthat::local_mocked_bindings()`. Las
credenciales son falsas (`test-token`, `test-key`, …) y los RUT son sintéticos.

## Snapshots

Las salidas grandes (tablas con diseño, HTML/LaTeX de `kable_desuc`, la
tabla completa de `edu_fct_cod_ense`) están en
`_snaps/caracterizacion-*.md`. Se grabaron corriendo estos mismos archivos
contra una copia sin modificar del código legacy. Un snapshot que cambia es
una falla: no se acepta con `snapshot_accept()` sin revisar la diferencia.

## Agregar un caso

1. Corre la función en el código legacy con una entrada literal y pequeña.
2. Escribe el resultado observado como valor esperado literal
   (`expect_identical`/`expect_equal`). Usa `expect_snapshot_value(x, style = "serialize")`
   solo para salidas grandes.
3. Pon el `RULE-NNN` en la descripción del `test_that()`.
4. Si el valor es un defecto conocido, agrega el comentario
   `# defecto conocido: RULE-0NN (cambia en Fase N)`.
5. Verifica que el test pase con `LANG=en_US.UTF-8` y con `LANG=C`.
