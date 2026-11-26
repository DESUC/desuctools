# Fuentes de `comunas_indicadores`

- **Registro:** 2026-11-26.
- **Origen de los archivos:** se copiaron de la Biblioteca de bases de datos DESUC (`Carpeta equipo/Biblioteca/Bases de datos`), que guarda los archivos oficiales tal como los publicó cada institución. No se descargó nada en esta construcción.
- **Términos de uso:**
  - Las bases y tabulados son de uso público según cada institución. Hay que citar la fuente.
  - Los microdatos no se versionan en este repositorio.

## Cómo se reconstruye

1. **Derivados desde microdatos.** Requiere acceso a la Biblioteca. Genera `derivados/*.csv`, que sí se versionan.

   ```bash
   DESUC_BIBLIOTECA="/ruta/a/Bases de datos" LANG=en_US.UTF-8 Rscript data-raw/comunas_indicadores/derivar_microdatos.R
   ```

2. **Dataset del paquete.** No requiere red ni microdatos.

   ```bash
   LANG=en_US.UTF-8 Rscript data-raw/comunas_indicadores.R
   ```

## Tabulados versionados (`tabulados/`)

| Archivo | Institución | Publicación oficial | Ruta en la Biblioteca | SHA-256 (16) |
|---|---|---|---|---|
| `Estimaciones_Tasa_Pobreza_Ingresos_Comunas_2022.xlsx` | MDSF, Observatorio Social | <https://observatorio.ministeriodesarrollosocial.gob.cl/pobreza-comunal-2022> | `Casen/Casen 2022/Estimaciones de Pobreza Comunal 2022/` | `d84f44accb14e73b` |
| `Estimaciones_Indice_Pobreza_Multidimensional_Comunas_2022.xlsx` | MDSF | ídem | ídem | `0f1c69f1746e872e` |
| `sae_ingresos_2024.xlsx` | MDSF | <https://observatorio.ministeriodesarrollosocial.gob.cl/pobreza-comunal-2024> | `Casen/Casen 2024/Estimaciones comunales/` | `44b0f2a534ca31ec` |
| `sae_multidimensional_2024.xlsx` | MDSF | ídem | ídem | `5f5fc8bc7a236340` |
| `D4_Inmigracion-Internacional.xlsx` | INE, Censo 2024 | <https://censo2024.ine.gob.cl/estadisticas/> (publicado el 30 de abril de 2025) | `Censo/Censo 2024/tabulados/` | `087580316a008bd5` |
| `D1_Poblacion-censada-por-sexo-y-edad-en-grupos-quinquenales.xlsx` | INE, Censo 2024 | ídem | ídem | `39bea26acb0c4354` |

## Microdatos (no versionados; se leen desde `DESUC_BIBLIOTECA`)

| Base | Institución | Publicación oficial | Ruta en la Biblioteca |
|---|---|---|---|
| Casen 2024: `casen_2024.RData` y `casen_2024_provincia_comuna.RData` | MDSF | <https://observatorio.ministeriodesarrollosocial.gob.cl/encuesta-casen-2024> | `Casen/Casen 2024/Bases de datos/` |
| ENUSC 2023: `base-usuario-20-enusc-2023.sav` | INE | <https://www.ine.gob.cl/> (seguridad ciudadana) | `ENUSC/ENUSC 2023/` |
| ENUSC 2025: `base-de-datos---enusc-2025.rds` | INE | ídem | `ENUSC/ENUSC 2025/` |
| Censo 2017: `Microdato_Censo2017-Personas.rds` | INE | <https://www.ine.gob.cl/> (Censo 2017) | `Censo/Censo 2017/Censo2017_Microdatos_CSV/` |

## Pendientes

- **Casen 2017 y 2022, estimación directa.** En la Biblioteca, `Casen 2017.dta` y las bases STATA de Casen 2022 tienen 0 bytes. Están publicadas en el Observatorio Social.
- **SAE 2017.** No está en la Biblioteca. Se publica como `PLANILLA_Estimaciones_comunales_tasa_pobreza_por_ingresos_multidimensional_2017.xlsx` en <https://observatorio.ministeriodesarrollosocial.gob.cl/pobreza-comunal-2017>.

## Validación (2026-11-26)

| Fuente | Contraste | Resultado |
|---|---|---|
| SAE 2022 y 2024 | Se copian los valores publicados. Hay 345 comunas por planilla; el MDSF no publica la Antártica (12202). | Iguales por construcción |
| ENUSC 2025 | Estimación directa contra `tabulados-comunales---enusc-2025.xlsx` (hojas `VH_DV`, `VH_DC`), en todas las comunas publicadas | Diferencia máxima 1e-15 |
| ENUSC 2025, cobertura | La regla CV ≤ 30 % y n ≥ 30 publica 113 de 136 comunas en `VH_DV`. Excluye las 12 que el INE marca "poco fiable" y 11 más. | Más estricta que el INE (decisión del brief) |
| ENUSC 2023 | Victimización nacional por delitos violentos con el factor regional: 8,13 %. El INE publicó 8,1 %. | Coincide |
| Censo 2017 | Suma de inmigrantes residentes habituales: 746.465 | Igual a la cifra oficial |
| Censo 2024 | Suma de las 312 comunas publicadas: 1.607.652. Con las 34 comunas con `*` (998 personas) da el total nacional de 1.608.650. | Coincide |
| Casen 2024, `decil` | Promedio nacional con `expr`: 5,50 | Coincide (por construcción, 5,5) |
| Casen 2024, `hacinamiento` | 4,08 % (error estándar 0,12) contra 3,84 % de la tabla 78 de `Vivienda_Casen_2024.xlsx` del MDSF. "Sin dato" coincide (0,02 %). | **Difiere en 0,24 pp: sin explicar** |
| Casen 2024, `educ_sup_com`, `allegamiento_int`, `carente_ser_bas`, `carente_entorno` | El MDSF no publica una cifra nacional 2024 con la misma definición. Para allegamiento publica la tasa por núcleos, y los indicadores IPM de 2024 usan la metodología 2024. | Sin contraste posible |
