# BASELINE — desuctools (oráculo de la Fase 1)

- **Fecha:** 2026-11-26
- **Código medido:** commit `7cda618` (rama `uplift-fase-1`), copiado a una carpeta scratch con `rsync`. Nada se construyó dentro de `legacy/desuctools`.
- **Runtime:** R 4.6.2 (aarch64-apple-darwin), testthat 3.3.2 (edición 3). Las dependencias son las de `DELTA_CATALOG.md`.
- **Dual run:** posible aquí. El origen y el objetivo corren en el mismo R 4.6.2. Esta línea base es el lado legacy; la copia de trabajo `modernized/desuctools-uplifted/` debe reproducirla, salvo los cambios aprobados en el brief.
- **Recorded:**
  - `baseline/legacy-en_US.UTF-8.xml` y `baseline/legacy-C.xml`: JUnit de testthat.
  - `baseline/legacy-rcmdcheck.log`: `R CMD check --as-cran --no-manual`.
  - `baseline/legacy-coverage.txt`: covr.
  - `baseline/bench-legacy.csv`: benchmarks.

## Cómo se corrió

Los tests se corrieron sin el `.Renviron` del usuario, así que no había credenciales:

```bash
R_ENVIRON_USER=/dev/null LANG=<locale> LC_ALL=<locale> Rscript run_tests.R <paquete> <salida.xml>
```

El runner llama a `testthat::test_local(filter = "alch_create_df|alch_get_survey_responses|sg_get$|sg_get_data", invert = TRUE)` con un reporter JUnit.

**No ejecutados (decisión del usuario, 2026-11-26).** Los 4 archivos que llaman a las APIs de producción de Alchemer y SurveyToGo:
- `test-alch_create_df.R`
- `test-alch_get_survey_responses.R`
- `test-sg_get.R`
- `test-sg_get_data.R`

La Fase 5 los reemplaza por fixtures grabados.

## Resultado

| Corrida | Archivos | Tests (`test_that`) | Expectativas | Fallos | Errores | Warnings |
|---|---|---|---|---|---|---|
| `LANG=en_US.UTF-8` | 20 | 113 | 210 | 0 | 2 | 0 |
| `LANG=C` | 20 | 113 | 221 | 0 | 3 | 13 |

Fallas que el legacy ya tiene (el objetivo debe reproducirlas, o cada cambio se adjudica):

| Test | UTF-8 | C | Causa |
|---|---|---|---|
| `test-alch_get_survey_contacts.R:24` (`valida parámetros numéricos`) | error | error | La validación de credenciales corre antes que la de parámetros. Sin `ALCHEMER_API_*` en el entorno, el test no llega a lo que prueba. Depende del entorno. |
| `test-alch_get_survey_contacts.R:51` (`valida parámetro page`) | error | error | Ídem. |
| `test-sg_date.R:35` | pass | error | D15: el mensaje con "mañana" se traduce a `<U+00F1>` en locale C. |

Con `LANG=C` hay además 13 warnings de `janitor::make_clean_names` en `test-varnames_to_label.R` (D16).

## R CMD check

`rcmdcheck --no-manual --as-cran`, sobre el mismo árbol: **0 errors, 0 warnings, 1 NOTE**. La NOTE es de CRAN incoming: URLs con redirección, el Title y la versión de desarrollo. El log completo está en `baseline/legacy-rcmdcheck.log`.

## Cobertura

Se midió con `covr::package_coverage(type = "none")`, sin los tests en vivo: **70,0 %**. El detalle por archivo está en `baseline/legacy-coverage.txt`. Estos archivos tienen 0 %:
- `fct_educacion.R`
- `helpers_moe.R`
- `rec_codigos_aapor.R`
- `rut_informacion.R`

## Benchmarks (sintéticos, Q-BENCH)

El script es `analysis/desuctools/bench/bench.R`, con `set.seed(2026)` y sin datos reales. Los tiempos son `system.time` en segundos, en este equipo.

| Caso | Carga | Iteraciones | Mediana (s) |
|---|---|---|---|
| `tabla_vars_segmentos` (data.frame) | 2.000 casos × 100 variables labelled × 5 segmentos, ponderado, `miss = 9` | 3 | 0,208 |
| `svy_tabla_vars_segmentos` | 2.000 casos × 20 variables × 5 segmentos, `svydesign(ids = ~1, weights = ~w)` | 1 | 3,597 |
| `rec_nse_aim2023` | 100.000 casos | 3 | 0,124 |
| `rec_labelled` | 100.000 casos, 5 → 3 categorías | 3 | 2,843 |
| `edad_rut` | 100.000 números sintéticos | 3 | 3,147 |
| `alch_create_df` | 1.000 respuestas × 40 preguntas, lista simulada | 1 | 4,853 |

El diseño complejo usa 20 variables, no 100, para que el benchmark termine en un tiempo razonable: el costo crece con V × S.

## Resultado por test (JUnit, UTF-8 y C)

En JUnit cada expectativa es un caso. Los nombres de caso que se repiten dentro de un archivo colapsan en la columna C.

| Archivo (suite) | Caso | UTF-8 | C |
|---|---|---|---|
| alch_get_paginado | pagina_unica_devuelve_la_respuesta_de_la_API_sin_modificar | pass | pass |
| alch_get_paginado | pagina_unica_devuelve_la_respuesta_de_la_API_sin_modificar | pass | pass |
| alch_get_paginado | sin_datos_devuelve_la_primera_p_gina_tal_cual | pass | pass |
| alch_get_paginado | sin_datos_devuelve_la_primera_p_gina_tal_cual | pass | pass |
| alch_get_paginado | una_pagina_marca_los_metadatos_como_combinados | pass | pass |
| alch_get_paginado | una_pagina_marca_los_metadatos_como_combinados | pass | pass |
| alch_get_paginado | una_pagina_marca_los_metadatos_como_combinados | pass | pass |
| alch_get_paginado | paginas_restantes_concatena_todas_las_p_ginas_en_orden | pass | pass |
| alch_get_paginado | paginas_restantes_concatena_todas_las_p_ginas_en_orden | pass | pass |
| alch_get_paginado | paginas_restantes_concatena_todas_las_p_ginas_en_orden | pass | pass |
| alch_get_paginado | error_api_informa_el_mensaje_entregado_por_Alchemer | pass | pass |
| alch_get_paginado | las_funciones_exportadas_usan_el_endpoint_correcto | pass | pass |
| alch_get_paginado | las_funciones_exportadas_usan_el_endpoint_correcto | pass | pass |
| alch_get_survey_contacts | alch_get_survey_contacts_valida_credenciales_faltantes | pass | pass |
| alch_get_survey_contacts | alch_get_survey_contacts_valida_credenciales_faltantes | pass | pass |
| alch_get_survey_contacts | alch_get_survey_contacts_valida_par_metros_num_ricos | error | error |
| alch_get_survey_contacts | alch_get_survey_contacts_valida_par_metro_page | error | error |
| comuna_orden | comuna_orden_convierte_CUT_num_rico_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_convierte_CUT_num_rico_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_convierte_CUT_num_rico_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_convierte_CUT_character_con_ceros_a_la_izquierda_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_convierte_CUT_character_con_ceros_a_la_izquierda_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_convierte_CUT_character_con_ceros_a_la_izquierda_a_nombre_correcto | pass | pass |
| comuna_orden | comuna_orden_num_rico_y_character_producen_el_mismo_resultado | pass | pass |
| comuna_orden | comuna_orden_respeta_el_orden_geogr_fico_norte_a_sur_de_regiones_y_comunas | pass | pass |
| comuna_orden | comuna_orden_devuelve_NA_y_emite_warning_para_CUT_inexistente | pass | pass |
| comuna_orden | comuna_orden_devuelve_NA_y_emite_warning_para_CUT_inexistente | pass | pass |
| comuna_orden | comuna_orden_no_emite_warning_cuando_la_entrada_ya_es_NA | pass | pass |
| comuna_orden | comuna_orden_no_emite_warning_cuando_la_entrada_ya_es_NA | pass | pass |
| comuna_orden | comuna_orden_no_emite_warning_cuando_todos_los_CUT_son_v_lidos | pass | pass |
| comuna_orden | comuna_orden_con_as.factor_FALSE_devuelve_vector_labelled | pass | pass |
| comuna_orden | comuna_orden_con_as.factor_FALSE_devuelve_vector_labelled | pass | pass |
| comuna_orden | comuna_orden_con_as.factor_FALSE_devuelve_vector_labelled | pass | pass |
| comuna_orden | comuna_orden_funciona_sin_adjuntar_desuctools | pass | pass |
| edad_rut | edad_rut_returns_correct_age_for_single_RUT | pass | pass |
| edad_rut | edad_rut_returns_correct_age_for_single_RUT | pass | pass |
| edad_rut | edad_rut_handles_different_reference_dates | pass | pass |
| edad_rut | edad_rut_handles_different_reference_dates | pass | pass |
| edad_rut | edad_rut_handles_different_reference_dates | pass | pass |
| edad_rut | edad_rut_works_with_vector_inputs | pass | pass |
| edad_rut | edad_rut_works_with_vector_inputs | pass | pass |
| edad_rut | edad_rut_works_with_vector_inputs | pass | pass |
| edad_rut | edad_rut_works_with_vector_inputs | pass | pass |
| edad_rut | edad_rut_works_with_vector_inputs | pass | pass |
| edad_rut | edad_rut_handles_edge_cases | pass | pass |
| edad_rut | edad_rut_handles_edge_cases | pass | pass |
| edad_rut | edad_rut_works_with_different_reference_date_vectors | pass | pass |
| edad_rut | edad_rut_works_with_different_reference_date_vectors | pass | pass |
| edad_rut | edad_rut_works_with_different_reference_date_vectors | pass | pass |
| edad_rut | edad_rut_returns_NA_for_NA_inputs | pass | pass |
| edad_rut | edad_rut_returns_NA_for_NA_inputs | pass | pass |
| fct_case_when | Order_factor | pass | pass |
| fct_case_when | Order_factor | pass | pass |
| fct_case_when | Label_order_factor | pass | pass |
| fct_case_when | Label_order_factor | pass | pass |
| format_print | Formato_CLP_y_numerico | pass | pass |
| format_print | Formato_CLP_y_numerico | pass | pass |
| format_print | Formato_CLP_y_numerico | pass | pass |
| graficos_output | gg_bar_3_niveles_stack | pass | pass |
| helpers_variables | str_collapse_funciona | pass | pass |
| helpers_variables | str_entre_funciona | pass | pass |
| helpers_variables | str_entre_funciona | pass | pass |
| helpers_variables | str_entre_funciona | pass | pass |
| helpers_variables | digitos_entero_funciona | pass | pass |
| helpers_variables | is_email_funciona | pass | pass |
| helpers_variables | shift_missing_para_var1 | pass | pass |
| helpers_variables | shift_missing_mantiene_etiquetas | pass | pass |
| helpers_variables | shift_missing_para_var2 | pass | pass |
| helpers_variables | fct_reorder_cat_para_factores_y_characters | pass | pass |
| helpers_variables | fct_reorder_cat_para_factores_y_characters | pass | pass |
| helpers_variables | fct_reorder_cat_orden_de_niveles | pass | pass |
| helpers_variables | region_orden_devuelve_region_ordenada | pass | pass |
| helpers_variables | region_orden_devuelve_region_ordenada | pass | pass |
| helpers_variables | region_orden_devuelve_region_ordenada | pass | pass |
| helpers_variables | region_orden_devuelve_region_ordenada | pass | pass |
| include_graphics2 | latex_img_estado_distingue_los_tres_estados | pass | pass |
| include_graphics2 | latex_img_estado_distingue_los_tres_estados | pass | pass |
| include_graphics2 | latex_img_estado_distingue_los_tres_estados | pass | pass |
| include_graphics2 | latex_img_estado_distingue_los_tres_estados | pass | pass |
| include_graphics2 | latex_img_estado_distingue_los_tres_estados | pass | pass |
| include_graphics2 | include_graphics_latex_usa_handler_alternativa_o_figura_original | pass | pass |
| include_graphics2 | include_graphics_latex_usa_handler_alternativa_o_figura_original | pass | pass |
| include_graphics2 | include_graphics_latex_usa_handler_alternativa_o_figura_original | pass | pass |
| output_print | frq_trunc_works | pass | pass |
| rec_labelled | Recodificaci_n_de_etiquetas | pass | pass |
| rec_labelled | Recodificaci_n_de_valores | pass | pass |
| rec_labelled | Clase | pass | pass |
| rec_nse_aim2023 | rec_nse_aim2023_usa_educaci_n_ocupaci_n_e_ingreso_output_labelled | pass | pass |
| rec_nse_aim2023 | rec_nse_aim2023_usa_educaci_n_ocupaci_n_e_ingreso_output_labelled | pass | pass |
| rec_nse_aim2023 | rec_nse_aim2023_usa_educaci_n_ocupaci_n_e_ingreso_output_labelled | pass | pass |
| rec_nse_aim2023 | rec_nse_aim2023_usa_educaci_n_ocupaci_n_e_ingreso_output_labelled | pass | pass |
| rec_ortografia | multiplication_works | pass | pass |
| rec_ortografia | multiplication_works | pass | pass |
| rec_variables | Recodificaci_n_a_3_niveles | pass | pass |
| rec_variables | Recodificaci_n_a_3_niveles | pass | pass |
| rev_niveles | rev_niveles_haven_labelled | pass | pass |
| rev_niveles | rev_niveles_haven_labelled | pass | pass |
| rev_niveles | rev_niveles_haven_labelled | pass | pass |
| rev_niveles | rev_niveles_haven_labelled | pass | pass |
| rev_niveles | rev_niveles_haven_labelled | pass | pass |
| rev_niveles | rev_niveles_factor | pass | pass |
| rev_niveles | rev_niveles_factor | pass | pass |
| rev_niveles | rev_niveles_factor | pass | pass |
| rev_niveles | rev_niveles_factor | pass | pass |
| rev_niveles | rev_niveles_factor | pass | pass |
| rev_niveles | rev_niveles_numeric | pass | pass |
| rev_niveles | rev_niveles_numeric | pass | pass |
| rev_niveles | rev_niveles_numeric | pass | pass |
| rev_niveles | rev_niveles_numeric | pass | pass |
| rev_niveles | rev_niveles_numeric | pass | pass |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_date | sg_date_function_works_correctly | pass | error |
| sg_get_estados | sg_get_interpreta_json_octet_stream_y_csv | pass | pass |
| sg_get_estados | sg_get_interpreta_json_octet_stream_y_csv | pass | pass |
| sg_get_estados | sg_get_interpreta_json_octet_stream_y_csv | pass | pass |
| sg_get_estados | sg_get_informa_la_operaci_n_cuando_la_consulta_falla | pass | pass |
| sg_get_estados | sg_get_avisa_ante_un_tipo_de_contenido_no_soportado | pass | pass |
| sg_get_estados | sg_get_avisa_ante_un_tipo_de_contenido_no_soportado | pass | pass |
| sg_get_estados | sg_get_valida_type | pass | pass |
| sg_get_estados | sg_get_data_funciona_con_el_type_por_defecto | pass | pass |
| sg_get_estados | sg_get_data_funciona_con_el_type_por_defecto | pass | pass |
| sg_get_estados | sg_get_data_funciona_con_el_type_por_defecto | pass | pass |
| tablas_output | tabla_categorias_proporcion_de_una_categor_a_labelled | pass | pass |
| tablas_output | tabla_categorias_proporcion_de_dos_variables_labelled | pass | pass |
| tablas_output | tabla_categoria_agrega_en_pregunta_lab_la_etiqueta_de_categoria | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_numerica | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_numerica_con_missing | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_labelled_con_peso | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_numerica_con_missing_con_peso | pass | pass |
| tablas_output | tabla_var_segmento_proporcion_de_categor_a_y_total | pass | pass |
| tablas_output | tabla_vars_segmentos_proporcion_de_categor_a_y_total | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_y_total_y_missing_factor | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_y_total_y_missing_num_rico | pass | pass |
| tablas_output | tabla_categoria_media_de_varias_categor_as | pass | pass |
| tablas_output | tabla_categoria_proporcion_de_categor_a_con_segmento_constante | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_dispatches_correctly_for_data.frame | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_dispatches_correctly_for_data.frame | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_works_with_tibble | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_works_with_tibble | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_works_with_tibble | pass | pass |
| tablas_output | tabla_vars_segmentos_S3_generic_works_with_tibble | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_handles_multiple_variables | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_handles_multiple_variables | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_handles_weighted_data_correctly | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_handles_missings_with_prop_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_handles_missings_with_prop_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_reconoce_c_digos_miss_en_labelled | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_reconoce_c_digos_miss_en_labelled | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_numerica_retorna_mean_y_casos_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_numerica_retorna_mean_y_casos_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_numerica_retorna_mean_y_casos_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_numerica_retorna_mean_y_casos_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_numerica_retorna_mean_y_casos_val | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_tidyselect_en_vars_y_segmentos | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_tidyselect_en_vars_y_segmentos | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_acepta_vars_por_compatibilidad | pass | pass |
| tablas_output | tabla_vars_segmentos.data.frame_acepta_vars_por_compatibilidad | pass | pass |
| tablas_output | rec_cat_5a3_mantiene_la_etiqueta_de_la_variable | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_factor | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_mismos_resultados_entre_factor_y_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_media_de_escalar | pass | pass |
| tablas_survey | svy_tabla_var_segmento_media_de_escalar | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_factor_con_segmento | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled_con_segmento | pass | pass |
| tablas_survey | svy_tabla_var_segmento_mismos_resultados_entre_factor_y_labelled | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_labelled_con_segmento | pass | pass |
| tablas_survey | svy_tabla_var_segmento_media_escalar_con_segmento | pass | pass |
| tablas_survey | svy_tabla_var_segmento_proporcion_de_categor_a_labelled | pass | pass |
| tablas_survey | svy_tabla_vars_segmento_proporcion_de_categor_a_factor | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_proporcion_labelled_con_segmento | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_proporcion_labelled_con_segmento | pass | pass |
| tablas_survey | tabla_vars_segmentos_S3_generic_dispatches_correctly_for_tbl_svy | pass | pass |
| tablas_survey | tabla_vars_segmentos_S3_generic_dispatches_correctly_for_tbl_svy | pass | pass |
| tablas_survey | tabla_vars_segmentos_and_svy_tabla_vars_segmentos_produce_identical_results | pass | pass |
| tablas_survey | tabla_vars_segmentos_and_svy_tabla_vars_segmentos_produce_identical_results | pass | pass |
| tablas_survey | tabla_vars_segmentos_and_svy_tabla_vars_segmentos_produce_identical_results | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_handles_multiple_variables | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_handles_missings_with_prop_val | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_includes_confidence_intervals | pass | pass |
| tablas_survey | tabla_vars_segmentos.survey.design2_despacha_via_metodo_S3 | pass | pass |
| tablas_survey | tabla_vars_segmentos.survey.design2_despacha_via_metodo_S3 | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_numerica_incluye_mean_y_errores | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_numerica_incluye_mean_y_errores | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_soporta_tidyselect_en_vars_y_segmentos | pass | pass |
| tablas_survey | tabla_vars_segmentos.tbl_svy_soporta_tidyselect_en_vars_y_segmentos | pass | pass |
| tablas_survey | svy_tabla_var_segmento_entrega_error_claro_si_variable_no_existe | pass | pass |
| tablas_survey | svy_tabla_var_segmento_entrega_error_claro_si_variable_no_existe | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_permite_que_.vars_y_.segmentos_coincidan | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_permite_que_.vars_y_.segmentos_coincidan | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_permite_que_.vars_y_.segmentos_coincidan | pass | pass |
| tablas_survey | una_columna_llamada_total_no_interfiere_con_el_total_interno | pass | pass |
| tablas_survey | una_columna_llamada_total_no_interfiere_con_el_total_interno | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_acepta_survey.design2 | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_acepta_survey.design2 | pass | pass |
| tablas_survey | svy_tabla_vars_segmentos_rechaza_data.frame_sin_dise_o | pass | pass |
| tablas_survey | prop_coincide_con_survey_svymean | pass | pass |
| tablas_survey | casos_val_con_miss_es_la_suma_de_pesos_de_casos_v_lidos | pass | pass |
| tablas_survey | prop_val_es_NA_si_el_segmento_no_tiene_casos_v_lidos | pass | pass |
| tablas_survey | diff_sig_se_calcula_cuando_vartype_incluye_ci | pass | pass |
| tablas_survey | diff_sig_se_calcula_cuando_vartype_incluye_ci | pass | pass |
| varnames_to_label | varnames_to_label_pattern_and_prefix | pass | pass |
| varnames_to_label | varnames_to_label_pattern_and_prefix | pass | pass |
| varnames_to_label | varnames_to_label_pattern_and_prefix | pass | pass |
| varnames_to_label | varnames_to_label_pattern_and_prefix | pass | pass |
