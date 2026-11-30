# PLAYBOOK — uplift de desuctools (probado en el piloto, Fase 1)

- **Fecha:** 2026-11-26
- **Estado:** escrito tras el piloto `rec_nse_aim2023` y aprobado por Cristián Ayala el 2026-11-26.
- **Para quién:** un ingeniero o un agente que no leyó la conversación y va a ejecutar las fases 2 a 5 de `MODERNIZATION_BRIEF.md`.

## Hechos del entorno, descubiertos y no supuestos

1. **Rutas.**
   - El repositorio real es `/Users/caayala/DESUC Dropbox/Cristian Ayala/Apps/GitHub/desuctools`.
   - `legacy/desuctools` es un symlink a esa misma raíz y forma un ciclo. Nunca hay que seguir symlinks (`find -L`, `grep -R`).
   - Nada se construye ni se edita dentro de la raíz.
2. **Copia de trabajo.** Es `modernized/desuctools-uplifted/`, con su propio `git`; el repositorio real no se toca.
3. **Excluir carpetas al copiar.** El shell es **zsh**: una variable con varias opciones (`X='--exclude=a --exclude=b'`) **no se separa en palabras**. Hay que usar un array:

   ```bash
   X=(--exclude=/.git --exclude=/legacy --exclude=/analysis --exclude=/modernized --exclude=/docs --exclude=/.Rproj.user --exclude=/.codex --exclude=/.posit --exclude=/.claude --exclude=/.code-review-graph --exclude=/tasks --exclude=/.Rhistory --exclude=.DS_Store --exclude=/.vscode)
   rsync -a "${X[@]}" ./ destino/
   ```

   En el piloto, el primer intento sin array copió `.git` y la carpeta `modernized/` dentro de sí misma. Se borró y se rehízo.
4. **Copia del oráculo.** El legacy se mide en una copia scratch (`.../scratchpad/legacy-base`), hecha con el mismo `rsync`.
5. **Locale.** Por defecto el shell corre con `LANG` vacío, es decir, locale C. Toda corrida de R se hace dos veces: con `LANG=en_US.UTF-8` y con `LANG=C LC_ALL=C`.
6. **Credenciales.** El `.Renviron` del usuario tiene credenciales de Alchemer y SurveyToGo. Toda corrida de tests usa `R_ENVIRON_USER=/dev/null`.
7. **Tests en vivo excluidos** (decisión del usuario):
   - Archivos: `test-alch_create_df.R`, `test-alch_get_survey_responses.R`, `test-sg_get.R` y `test-sg_get_data.R`.
   - Filtro: `filter = "alch_create_df|alch_get_survey_responses|sg_get$|sg_get_data", invert = TRUE`.
   - `R CMD check --as-cran` también los salta: aparecen como `On CRAN`.
8. **Caché de herramienta.** La herramienta `code-review-graph` crea `.code-review-graph/` en cualquier carpeta indexada, incluida la copia de trabajo. Ya está en `.Rbuildignore`. Si aparece, se puede borrar.
9. **Toolchain.** R 4.6.2, testthat 3.3.2, rcmdcheck 1.4.0, covr 4.0.0 y lintr 3.4.0. `vdiffr` y `httptest2` **no** están instalados; las fases 4 y 5 los necesitan.

## Comandos que prueban que una unidad está lista

Desde `modernized/desuctools-uplifted/`:

```bash
R_ENVIRON_USER=/dev/null LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript analysis/desuctools/baseline/run_tests.R . <salida>-utf8.xml
```

```bash
R_ENVIRON_USER=/dev/null LANG=C LC_ALL=C Rscript analysis/desuctools/baseline/run_tests.R . <salida>-C.xml
```

```bash
R_ENVIRON_USER=/dev/null LANG=en_US.UTF-8 Rscript -e 'rcmdcheck::rcmdcheck(".", args = c("--no-manual", "--as-cran"), error_on = "never", check_dir = "<dir>")'
```

Una unidad está lista cuando se cumplen las cuatro condiciones:
- Las dos corridas de tests terminan con 0 fallos y 0 errores.
- `R CMD check` da `Status: 1 NOTE`. Esa NOTE, de CRAN incoming (URLs y versión de desarrollo), también está en la línea base.
- Ningún test del legacy pasa de `pass` a otro estado en el diff por test contra `analysis/desuctools/baseline/legacy-*.xml`.
- Los benchmarks de `analysis/desuctools/bench/bench.R` no empeoran más de 10 %.

`run_tests.R` está en `analysis/desuctools/baseline/run_tests.R`: es `testthat::test_local()` con el filtro de tests en vivo y un `JunitReporter`.

## Receta por unidad (en orden)

1. **Caracterización antes de tocar.**
   - Si la unidad no tiene tests suficientes, se agregan en `tests/testthat/test-caracterizacion-<dominio>.R`.
   - Se graban corriéndolos contra la copia legacy, y luego se copian los `_snaps/` a la copia de trabajo.
   - Los defectos conocidos se fijan igual, con el comentario `# defecto conocido: RULE-0NN (cambia en Fase N)`.
   - Al corregir uno, se cambia ese test y se registra en `NEWS.md`.
2. **Tests del comportamiento aprobado.** Las reglas que la sección 7 del brief decidió cambiar se escriben como tests nuevos, en un archivo aparte (`test-<unidad>-<tema>.R`). Antes de editar el código se confirma que **fallan contra el legacy**.
3. **Diff mínimo en `R/`.**
   - Se conservan nombres, estructura y firma.
   - Se cambia solo lo que la regla decidida o el delta exige.
   - Para editar vectores largos de una línea, se edita por posición y se verifica el elemento anterior: los reemplazos de texto literal fallaron en el piloto.
4. **Documentación.** Se corrige el roxygen y se corre `Rscript -e 'roxygen2::roxygenise()'` en UTF-8.
5. **`DESCRIPTION`.** Todo paquete usado con `::` en `tests/` debe estar en Suggests. En el piloto, `withr::` sin declarar dio un WARNING en `R CMD check`.
6. **`NEWS.md`.** Cada cambio de valores de salida se anota como corrección de bug, con el antes y el después.
7. **Prueba.** Los cuatro comandos de arriba, el diff por test y luego un commit en la copia de trabajo.

## Errores encontrados y su arreglo

| Error | Causa | Arreglo |
|---|---|---|
| La copia incluyó `.git` y `modernized/` | zsh no separa en palabras una variable con varias opciones | Array `"${X[@]}"` |
| `assert s.count(old) == 1` falló al reemplazar un vector de `R/rec_nse_aim2023.R` | El texto literal no coincidió | Edición por número de línea y posición, verificando el valor anterior |
| `test-alch_get_survey_contacts.R:24, 51`: error "credenciales ... no pueden estar vacías" | La validación de credenciales corre antes que la de parámetros. Sin `.Renviron`, el test no llega a lo que prueba. El legacy también falla aquí. | Pasar `api_token = "test-token", api_token_secret = "test-secret"` en esas llamadas |
| Con `LANG=C`, el regex `"num.rico"` no coincide | `stop()` traduce "é" a `<U+00E9>`, que son 8 caracteres | Usar `.+` en lugar de cada carácter no ASCII (`"num.+rico"`, `"ma.+ana"`) |
| `R CMD check` WARNING: `'::' or ':::' import not declared from: 'withr'` | Los tests nuevos usan `withr::` | `withr` en Suggests |
| `R CMD check` NOTE: hidden directory `.code-review-graph` | Caché de una herramienta externa | `^\.code-review-graph$` en `.Rbuildignore` |
| Línea base srvyr: `x$prob[i, ]` "incorrect number of dimensions" | srvyr no soporta diseños posestratificados en `group_by` (D25) | Ese diseño queda fuera de la línea base srvyr y se contrasta contra `survey::svyby` |
| Suite completa: `could not find function "model.frame"` en `svydesign`, solo con todos los archivos | `detach()` en `test-comuna_orden.R` cambia el padre del entorno del paquete (D26) | Restaurar `parent.env(pkg_env)` al salir; acotar con `filter=` por grupos de archivos para encontrar al culpable |
| `R CMD check` WARNING non-ASCII en `R/tablas_survey.R` | Un `stop()` con "ñ" en el código | `\u00f1` en el string |

## Receta Fase 3: corte `srvyr` → `survey` (piloto)

1. **Fixtures antes de tocar código:** `Rscript tests/testthat/fixtures/make_svy_fixtures.R` con la versión srvyr. Genera `svy_datos.rds` y `svy_baseline_srvyr.rds`. No volver a generarla después del corte: es el oráculo.
2. **Estimación por dominios** (`R/tablas_survey_dominios.R`): replicar las fórmulas exactas de survey para que los casos límite den igual (p = 1 exacto da IC NaN):
   - totales `colSums(x / prob)`;
   - medias `colSums(x * pweights / psum)` sobre las filas del dominio;
   - SE con `survey::svyrecvar(z, cluster, strata, fpc, postStrata)` sobre el diseño completo, con z = 0 fuera del dominio;
   - IC t con `survey::degf()` del diseño completo; xlogit con método delta;
   - segmentos vacíos con 0; grupo NA del segmento al final.
3. Solo los `survey.design2` usan la ruta nueva. Los demás diseños `tbl_svy` (pesos replicados) siguen por srvyr, que queda en Suggests.
4. **Prueba:**
   - `test-tablas_survey_equivalencia.R`: 3 diseños × 6 casos, tolerancia 1e-10. Además, `tbl_svy`, posestratificado contra `svyby` y réplicas.
   - Suite con `baseline/run_tests.R` en UTF-8 y C.
   - `rcmdcheck --as-cran` con `_R_CHECK_FORCE_SUGGESTS_=false`.

## Gaps para las fases siguientes

- **Fase 3:** `svy_diff_sig()` sin columna `casos` compara todas las filas contra el IC de la primera, así que siempre da FALSE. Es un defecto nuevo de RULE-015, fijado en `test-caracterizacion-tablas.R:344`.
- **Fase 2:** con `LANG=C`, `edu_fct_cod_ense()` produce etiquetas con el texto literal `<U+00F3>`. Viene de los nombres no ASCII de `c("...ó..." = 0)`. Está en `DELTA_CATALOG.md` como D21. La caracterización salta 3 tests en C (`skip_if_not(l10n_info()[["UTF-8"]])`).
- **Fase 2:** la especificación de RULE-033 en `BUSINESS_RULES.md` (`edad_rut`) da 24 años donde el código da 25. Los tests fijan 25.
- **Fases 4 y 5:** hay que instalar `vdiffr` y `httptest2` antes de empezar.
- **Benchmarks:** las diferencias de ±5 % entre corridas son ruido de este equipo. Para comparar se usa el mínimo, no una sola iteración.
