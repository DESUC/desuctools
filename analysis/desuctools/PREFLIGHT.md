# PREFLIGHT — desuctools

- **Fecha:** 2026-11-25
- **Objetivo (de INTENT.md):** understand; sin target stack.
- **`legacy/desuctools`** → symlink a `/Users/caayala/DESUC Dropbox/Cristian Ayala/Apps/GitHub/desuctools`, es decir, la raíz del propio repositorio. El enlace es circular (`legacy/desuctools/legacy/desuctools/...`). Los comandos posteriores deben excluir `legacy/`, `analysis/`, `.git/`, `.Rproj.user/` y `docs/` al recorrer el árbol, y nunca seguir symlinks (`find -L`, `grep -R`).

## Answers

1. **Alcance:** ¿desuctools es el sistema completo, o una parte de algo mayor? Si es parte, ¿qué código externo depende de él y es aceptable romperlo?
   > Paquete completo, con usuarios

2. **Build y tests locales:** ¿este entorno puede instalar dependencias, construir el paquete y correr los tests? ¿Cuánto tarda el CI completo?
   > Sí, local; CI < 10 min

3. **Infraestructura propia de build:** ¿hay maquinaria de build o dependencias específica de DESUC que un recién llegado no adivinaría?
   > Don't know

   **Ítem abierto (humano):** confirmar si las funciones de Alchemer (`R/alchemer_functions.R`, `R/sg_get.R`) y `R/rut_informacion.R` necesitan credenciales o variables de entorno (`Sys.getenv`), dónde se configuran y si `data-raw/` debe re-ejecutarse para regenerar `data/`.

4. **Intentos previos:** ¿alguien intentó antes modernizar este paquete? ¿Qué salió mal?
   > No

5. **Fuera de límites:** ¿hay algo que no debe cambiar en esta pasada?
   > API exportada

## Check 6 — Límite de alcance

`desuctools` es un repositorio independiente (raíz git propia, `origin git@github.com:caayala/desuctools.git`). No hay dependencias salientes fuera del árbol. **Consumidores entrantes:** según la respuesta 1, hay scripts y proyectos DESUC que lo usan, y no están en este árbol. Por eso la **API exportada (`NAMESPACE`) es el borde de impacto**: cualquier cambio a una función exportada (nombre, argumentos, tipo de retorno, mensajes que el usuario capture) necesita una decisión explícita en `brief`. La respuesta 5 la declara fuera de límites.

## Resultados

| # | Check | Estado | Hallazgo | Arreglo |
|---|---|---|---|---|
| 1 | Stack | ✅ | Paquete R (R >= 4.2, roxygen2, testthat 3e). 29 archivos en `R/` (~5.700 líneas R con tests), 24 tests, 59 `.Rd`, 3 datasets `.rda` con scripts en `data-raw/`. Sin código compilado (`src/` no existe). | — |
| 2 | Herramientas de análisis | ✅ | `python3` 3.15.2, `scc` 4.1.0 y `lizard` 1.26.1 (los dos últimos instalados 2026-11-25 tras el preflight). | — |
| 3a | Definición de build | ✅ | `.github/workflows/check-standard.yaml`: `r-lib/actions` v2, R `release` en macOS, Windows y Ubuntu (más una variante Ubuntu). `check-r-package` con `--no-manual`. También `test-coverage.yaml` (codecov, informativo), `pkgdown.yaml` y `pr-commands.yaml`. Dependencias desde CRAN vía `setup-r-dependencies`; nada propio detectado. | — |
| 3b | Smoke test | ⚠️ | **Nivel 1:** los 29 archivos de `R/` parsean. **Nivel 2:** `devtools::test()` con locale UTF-8 da 231 passed, 0 failed, 0 errors, en 16 s. **En el locale por defecto de este shell (`C`, `LANG` vacío) da 226 passed y 2 errors**, más 43 advertencias `unable to translate ... to native encoding` en `R/fct_educacion.R`. Falla `test-sg_date.R:35`, porque el mensaje con `mañana` no se traduce. | Correr R con `LANG=en_US.UTF-8` en este entorno. Es también un **hallazgo para `assess`**: el paquete depende del locale (strings no ASCII en código y mensajes de error). |
| 4 | Completitud de fuentes | ✅ | Todos los `pkg::` usados en `R/` están declarados en `DESCRIPTION`. Las dependencias están instaladas. No hay `library()` dentro de `R/` ni binarios sin fuente. `data/*.rda` tiene su script en `data-raw/`. Hay archivos `conflicted copy` de Dropbox, solo en `.Rproj.user/` (inofensivos). Detalle menor: `Imports` en `DESCRIPTION` termina con coma tras `tidyselect (>= 1.2.0),` (R la tolera). | — |
| 5 | Contexto opcional | ⚠️ | No hay telemetría ni APM: es una librería y no tiene runtime de producción. Git sí tiene historia real: 247 commits, de 2019-03-13 a 2026-11-09, útil para medir frecuencia de cambio. | Ninguno necesario. Para performance, `assess` necesitará cargas de ejemplo representativas (ver INTENT). |
| 6 | Límite de alcance | ⚠️ | Repo independiente, con consumidores externos de la API exportada. | `brief` debe dar decisión de transición por cada export que se toque. Por ahora, regla: no se cambia. |
| 7 | Protección de la fuente | ⚠️ | No hay reglas `Edit` en `permissions.deny` de `.claude/settings.json`, `.claude/settings.local.json` ni `~/.claude/settings.json` (lista vacía). | Ver nota abajo. |

### Nota sobre Check 7

`legacy/desuctools` apunta a la raíz del repo, y esa raíz también contiene `analysis/`. Una regla sobre el destino completo (`Edit(//Users/caayala/DESUC Dropbox/Cristian Ayala/Apps/GitHub/desuctools/**)`) también bloquearía las escrituras de los comandos en `analysis/`. La alternativa es proteger la ruta del link y las carpetas fuente, en `.claude/settings.json`:

```json
{
  "permissions": {
    "deny": [
      "Edit(/legacy/**)",
      "Edit(/R/**)",
      "Edit(/tests/**)",
      "Edit(/man/**)",
      "Edit(/data/**)",
      "Edit(/data-raw/**)",
      "Edit(/DESCRIPTION)",
      "Edit(/NAMESPACE)"
    ]
  }
}
```

Para la ruta "entender primero" esto basta. Si después se elige uplift, el trabajo ocurre en `modernized/`, no en la fuente. Las reglas no se leyeron en managed settings (organización). Una regla de permisos cubre las herramientas de archivo de Claude y los comandos de shell que reconoce (`sed`, `tee`, `> file`), no un script que abra los archivos por su cuenta. La garantía dura es el sistema operativo: un montaje de solo lectura o un sandbox que bloquee escrituras de shell.

## Veredicto por comando

| Comando | Veredicto | Motivo |
|---|---|---|
| `assess` | Ready | Checks 1–2 verdes. |
| `map` | Ready | `python3` presente, sin includes faltantes. |
| `extract-rules` | Ready | Ídem. |
| `brief` | Ready (tras discovery) | Solo necesita los artefactos de análisis. |
| `harden` | Ready-with-gaps | No hay SAST específico de R instalado (p. ej. `lintr` con reglas de seguridad, `oysteR` para CVEs). |
| `transform` / `reimagine` | n/a | Sin target stack (objetivo: understand). |
| `uplift` | n/a | Ídem. La toolchain R local funciona (R 4.6.2, tests verdes con UTF-8). |

**Arreglo más importante:** ninguno está en rojo. El más útil es correr R con `LANG=en_US.UTF-8` en este entorno, porque sin él los tests fallan por encoding.

**Siguiente paso:** `/code-modernization:modernize-assess desuctools`
