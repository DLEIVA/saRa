# Recuperación de contexto y planificación de 5D.2 y 5D.3

Auditoría del 4 de diciembre de 2026. **5D.1 está publicada y verificada en R local. Se reprodujeron las 894 aserciones y el recuento histórico de 165 coincidencias. Ocho de las 25 capturas directas coinciden por un error del script y dejan pendiente parte de la comprobación localizada.** 5D.2 y 5D.3 están pendientes de ejecución. Este informe documenta la revisión y propone sus criterios de aceptación.

## Resultado posterior de 5D.2

El plan de este informe recibió aprobación independiente en `0afdc6e`. Se ejecutó 5D.2 y se archivó su evidencia reproducible. Las ocho capturas localizadas se corrigieron y las 18 secuencias defectuosas se sustituyeron por las 21 secuencias verificadas del guion específico. En R local e integrado se obtuvieron **165 coincidencias exactas** en cada runtime. De ellas, 164 alcanzan el resultado o rechazo de dominio previsto y una conserva la condición genérica histórica ante una media Normal `NaN`. Pasaron además los oráculos de las once familias y las suites completas conservaron las incidencias históricas. El checkpoint `e7caa28` fue aprobado en revisión independiente y el mantenedor autorizó 5D.3. [Resultados, incidencias y manifiesto de Dropbox](REPORT.md#5d2--auditoría-de-equivalencia-en-r)

## Resultado posterior de 5D.3

Tras la aprobación independiente de 5D.2 en `e7caa28`, se ejecutó 5D.3 en `task/5-refactoring`. La comparación en EN/ES/CA verificó **33 estados, 165 pares de imágenes y 135 gráficos completos exactos**. Se validaron las seis familias, las cinco salidas gráficas, los oráculos numéricos, el rechazo localizado y recuperación en la instancia abierta, y el guardado y reapertura de OMV sintético. La incidencia preexistente de media Normal `NaN` se conserva. El plan de las secciones siguientes queda como antecedente. Quedan pendientes la revisión independiente del nuevo checkpoint, la aceptación manual y la decisión de cierre. [Resultados, comandos y manifiesto de 5D.3](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

## Estado de Git y antecedentes

| Referencia al inicio de la revisión | Evidencia |
| --- | --- |
| `task/5-refactoring` | HEAD, seguimiento y referencia viva de GitHub en `d4caefd23c71b5549ba23ae461c72db5d84420ba`. Divergencia `0 0`. Árbol e índice limpios, incluidos los archivos nuevos sin ignorar. Existían artefactos locales ignorados de compilación, RStudio y auditoría. |
| `maintenance/1.0.1` | Local, seguimiento y remoto vivo en `2b1d7b7bde308fbfab6b3565c09aa25b73f27fe3`, referencia de cierre de fase 4. |
| `task/gui-validation` | Local y seguimiento en `b353c63`. |
| Cadena de 5D.1 | `a34022f2c1659ef7b6e2d3c1a7ee9e270f7f8dcc` es el padre de `02520b6de0b5f7c490092a00f492523ba244c396`. El siguiente commit, `d4caefd`, cambia cinco documentos de desarrollo. |

5A y 5B se cerraron por equivalencia automatizada. En 5C se aplicó el mismo criterio al candidato funcional `8818d5a` y al checkpoint gráfico `a34022f`. El registro recoge 36 estados y 57 pares de imágenes exactos, incluidos nueve gráficos completos, en EN, ES y CA. Se comprobaron los tres códigos de salida `0` y el ZIP local de 199 archivos, cuyo SHA-256 coincide con el publicado: `768b1503cf7a4ac3f61fd080973430ffd97666933579d01a0a81b0657f8fe193`. La revisión visual humana y la aceptación manual siguen pendientes. [Estado](STATUS.md) · [Informe técnico](REPORT.md) · [Validación gráfica de 5C](GUI_VALIDATION.md#5c3--wilcoxon-en-jamovi)

Comprobaciones Git ejecutadas durante la recuperación:

```bash
git status --short --branch
git status --porcelain=v1 --untracked-files=all
git status --short --ignored
git rev-parse HEAD '@{upstream}'
git rev-list --left-right --count 'HEAD...@{upstream}'
git ls-remote --exit-code origin refs/heads/task/5-refactoring refs/heads/maintenance/1.0.1
git worktree list
git show --stat 02520b6
git show --stat d4caefd
git diff --check a34022f d4caefd
```

## Verificación independiente de 5D.1

Se verificaron los ocho archivos del manifiesto del checkpoint `sara-5d1.Kew2QIdm`. Se repitieron los scripts sobre exportaciones limpias de `a34022f` y `02520b6` en un directorio dedicado de `/tmp`. Se utilizaron los catálogos JSON compilados ES y CA del checkpoint 5C. Los cuatro RDS nuevos coinciden byte a byte con los originales. Entorno comprobado: Git 2.34.1, R 4.6.2, jmvcore 28.3, jmvtools 28.4, testthat 3.3.2, devtools 2.5.2 y yaml 2.3.12.

| Comprobación | Resultado |
| --- | --- |
| Ocho archivos de pruebas específicas | **894 PASS, 0 FAIL, 0 errores, 0 WARN, 0 SKIP.** La nueva regresión protege la supervivencia y el cuantil superior cuando redondear el complemento haría perder precisión. |
| Captura principal | **43/43** entradas de `tables` y **77/77** de `plots` con `identical(num.eq=FALSE, single.NA=FALSE)`. Los 77 casos incluyen datos, capas, etiquetas, rangos y condiciones. Hay títulos de gráficos efectivamente traducidos en ES y CA. |
| 25 entradas directas de la captura principal | 17 registran un resultado o una condición de la ruta examinada. Las otras ocho, tres tablas y un rechazo por cada idioma ES y CA, registran `attempt to apply non-function` tanto en la referencia como en el candidato. |
| 18 secuencias agrupadas restantes de la captura principal | Las 54 observaciones registran `attempt to apply non-function` en ambos commits. Estas secuencias están fuera del recuento histórico de 165. |
| Script específico de transiciones | **21 secuencias y 63 estados exactos.** Con opciones reutilizadas y una instancia nueva por estado, comprueba retención del parámetro, cálculo con la familia válida, rechazo al activar la familia inválida y recuperación al volver a la válida. |

El total histórico de **165** se obtiene de `25 + 63 + 77`. Es un recuento reproducible de coincidencias, con ocho coincidencias directas de error del instrumento. Para la equivalencia localizada de tablas y rechazos hay que recuperar esos ocho casos. El cambio de familia en una instancia abierta de jamovi sigue pendiente. [Informe de 5D.1](REPORT.md#5d1--distribuciones-continuas) · [Protocolo de validación](VALIDATION.md)

### Reproducción del checkpoint local

Los scripts originales son `capture.R`, `transitions.R`, `compare.R` y `focused.R`. El checkpoint incluye `RESUME.md`, `SHA256SUMS`, `reference.rds`, `candidate.rds`, `transitions-before.rds`, `transitions-after.rds` y sus registros. La repetición independiente quedó en `sara-5d1-replay.rHC9TGSW` bajo `/tmp`, con `focused.log` y los cuatro RDS. Estas referencias requieren los archivos locales. El código y los antecedentes versionados se consultan en GitHub.

Desde la raíz del repositorio, con `checkpoint` apuntando al checkpoint original y `catalogues` al directorio `i18n` del módulo 5C compilado que contiene `es.json` y `ca.json`:

```bash
set -eu
: "${checkpoint:?Indicar el directorio absoluto del checkpoint 5D.1}"
: "${catalogues:?Indicar el directorio absoluto de los catálogos compilados de 5C}"
audit_dir=$(mktemp -d /tmp/sara-5d1-replay.XXXXXXXX)
export TMPDIR="$audit_dir"
(cd "$checkpoint" && sha256sum -c SHA256SUMS)
mkdir "$audit_dir/base" "$audit_dir/candidate"
git archive a34022f | tar -xf - -C "$audit_dir/base"
git archive 02520b6 | tar -xf - -C "$audit_dir/candidate"
for side in base candidate; do
    Rscript --vanilla "$checkpoint/capture.R" "$audit_dir/$side" \
        "$audit_dir/$side.rds" "$catalogues" >"$audit_dir/$side.log" 2>&1
    Rscript --vanilla "$checkpoint/transitions.R" "$audit_dir/$side" \
        "$audit_dir/$side-transitions.rds" >"$audit_dir/$side-transitions.log" 2>&1
done
Rscript --vanilla "$checkpoint/compare.R" "$audit_dir/base.rds" "$audit_dir/candidate.rds"
Rscript --vanilla -e '
    files <- commandArgs(TRUE)
    base <- readRDS(files[1])
    candidate <- readRDS(files[2])
    stopifnot(identical(base, candidate, num.eq=FALSE, single.NA=FALSE))
    cat(length(base), "secuencias y", sum(lengths(base)), "estados\n")
' "$audit_dir/base-transitions.rds" "$audit_dir/candidate-transitions.rds"
(cd "$audit_dir/candidate" && Rscript --vanilla "$checkpoint/focused.R" "$audit_dir/candidate") \
    >"$audit_dir/focused.log" 2>&1
```

Los SHA-256 esperados son `24d9669d65f900b7428888f5c5198bacdf8aed5a751ce7ce2bb5b0f7bb651b1f` para cada captura principal y `dce5df6ecf368e7cf8881c286fb60fa0df371410296423eaa950be86f35c5b50` para cada captura de transiciones.

## Archivos y funciones que deben revisarse

| Área | Contrato |
| --- | --- |
| [`R/contvars.b.R`](../../R/contvars.b.R) | `contvarsClass`, `.run()` y los helpers `.saraSetContinuousInfo()`, `.saraSetContinuousProbabilities()`, `.saraSetContinuousQuantiles()`. Revisar validación activa, símbolos, etiquetas, orden y tipos en `ContInfoTab`, `Contprobstab` y `Contquantstab`. Los callbacks gráficos son `.contppdf()`, `.contpcdf()`, `.contpsurv()`, `.contpinterv()` y `.contpicdf()`. |
| [`R/distribution-plots.R`](../../R/distribution-plots.R) | `.saraContinuousDistributionSpec()` define Normal, t, χ², F, Exponencial y Uniforme. `.saraDistributionFunctions()` construye los evaluadores de `stats` y se usa también en distribuciones discretas. Revisar la validación en `.saraDistribution()`, el render en `.saraDistributionPlot()`, los límites en `.saraContinuousRange()` y `.saraContinuousDisplayRange()` y el texto de `.saraWindowCaption()`. |
| [Regresión de colas](../../tests/testthat/test-continuous-table-tails.R) | Único archivo de pruebas modificado en 5D.1. Complementarlo con las pruebas existentes de sombreado, soporte y saltos de la Uniforme, ventanas, opciones activas y traducción. |
| Esquemas, catálogo y código generado | `jamovi/contvars.{a,r,u}.yaml`, `R/contvars.h.R`, `R/discvars.b.R`, catálogos y metadatos coinciden entre ambos commits. Sirven de referencia para validar la preparación nativa y la compatibilidad. |
| [Infraestructura GUI](../../tests/gui/e2e/README.md) | Reutilizar perfiles desechables de `desktop.py`, funciones de identidad, captura y reapertura de `run_bivariate.py` y comparación de `equivalence.py`. El escenario de continuas y sus pruebas quedan para 5D.3. |

## Propuesta de ejecución por fases

La cola define 5D.2 como auditoría completa de equivalencia y 5D.3 como validación gráfica. La autorización registrada se limitó a 5D.1. El alcance operativo siguiente se propone para revisión siguiendo los precedentes de 5B y 5C. [Tareas y autorizaciones](TASKS.md) · [Hoja de ruta](ROADMAP.md) · [Decisiones](DECISIONS.md)

### 5D.2 · Equivalencia completa en R

1. Confirmar referencias y árbol, fijar `a34022f` y `02520b6`, exportarlos y registrar versiones de los dos runtimes. En la recuperación se observaron `Version 2.7.27` y `Subject Version 2.7.30` en Flatpak. Reconfirmar la versión del ejecutable, la detectada por jmvtools y las históricas R 4.5.0 y jmvcore 2.7.12 del runtime integrado.
2. Reparar las ocho capturas directas localizadas y retirar o reparar las 18 secuencias agrupadas defectuosas. Antes de comparar commits, exigir que cada caso alcance la tabla, gráfico o rechazo de dominio previsto. Afirmar textos concretos de ES y CA, códigos y clases de los rechazos, filas esperadas y al menos un resultado válido de control por familia. Registrar las advertencias originales.
3. Ejecutar la matriz corregida y la suite completa en cada commit y runtime. Comparar ambos commits dentro del mismo runtime con `identical(num.eq=FALSE, single.NA=FALSE)`. Cubrir tipos, orden, valores, `NA`/`NaN`/`Inf`, notas, visibilidad, condiciones, datos y capas de gráficos. Incluir probabilidades 0 y 1, colas extremas, entradas vacías y mal formadas, puntos fuera del soporte, intervalos invertidos y cambios de familia. Añadir comprobaciones de las cinco familias discretas por el evaluador compartido, incluido Binomial → Poisson.
4. Auditar funciones públicas, uso de `lower.tail=FALSE`, contexto de traducción `self`, identificadores, valores predeterminados y preparación nativa. Comparar claves, traducciones y placeholders con los PO versionados. El antecedente de 5C.2 es de 595 entradas por catálogo ES/CA. Si se reutiliza evidencia JS o Python, comprobar primero la identidad de pruebas e infraestructura.

Comandos previstos en copias aisladas, con `TMPDIR` y registros fuera del checkout:

```bash
Rscript --vanilla -e 'devtools::load_all(); devtools::test()'
Rscript --vanilla -e 'jmvtools::prepare()'
"$bundled_node" tests/gui/frequency-selectors.cjs
git diff --check a34022f 02520b6
git diff --name-status a34022f 02520b6
```

Repetir la primera invocación con el Rscript integrado y el mecanismo de ejecución Flatpak verificado del checkpoint 5C.2. Registrar el comando efectivo y su librería jmvcore. La preparación nativa se ejecuta en una copia de auditoría. Consultar el procedimiento del proyecto para extracción y cotejo de catálogos. [Validación](VALIDATION.md) · [Internacionalización](I18N_GUIDELINES.md) · [Antecedente 5C.2](REPORT.md#5c2--auditoría-de-equivalencia-de-wilcoxon)

**Aceptación propuesta.** Todos los resultados o rechazos previstos se alcanzan y coinciden exactamente. Las suites carecen de incidencias nuevas. El antecedente de 5C.2 fue 3487 PASS, 0 FAIL, 0 WARN y 3 skips conocidos en local, y 3485 PASS, 4 FAIL, 3 WARN y 0 SKIP en R integrado. Comparar por mensaje y ubicación los skips locales de selección vacía y caché de notas, los fallos integrados de `test-interface-dependencies.R:263` y `test-jmvcore-footnote-cache.R:45,74,75`, y las tres advertencias integradas de `test-audit-review.R:88` y `test-translation-output.R:1287` (dos). Explicar los recuentos efectivos y elevar el informe a revisión independiente antes de 5D.3. [Incidencias conocidas](KNOWN_ISSUES.md) · [Antecedente 5B.2](REPORT.md#5b2--auditoría-de-equivalencia-estadística)

### 5D.3 · Equivalencia gráfica en jamovi

1. Verificar los dos builds. Se puede reutilizar el JMO de `8818d5a` si se confirma que las diferencias hasta `a34022f` se limitan a documentación e infraestructura de pruebas y que el módulo coincide con su JMO. Compilar `02520b6` con el flujo nativo y el entorno existente. Registrar commit, versión, SHA-256 del JMO y correspondencia de los archivos instalados en cada perfil desechable.
2. Ejecutar seis sesiones aisladas, una por build e idioma EN/ES/CA. Probar las seis familias y las cinco salidas gráficas en cada idioma. Usar expectativas numéricas independientes para las tablas y una matriz fija para colas extremas, soporte de la Uniforme, ventanas largas de t y F, y masa fuera de la ventana.
3. En una instancia abierta, introducir un parámetro inválido, alternar entre la familia afectada y otra válida, regresar y corregir el valor. Verificar retención, rechazo localizado, recuperación y ausencia de resultados obsoletos. Si se autoriza el caso de persistencia propuesto, guardar y reabrir un OMV sintético en otro perfil y cotejar opciones y resultados.
4. Comparar controles, tablas, notas, títulos, errores, geometría e imágenes completas. Fijar viewport, escala, fuentes y tema, y esperar al recurso de imagen decodificado y vigente. Conservar originales, estado estructurado, manifiestos y mapas de diferencias. Repetir con el mismo build cuando haya una divergencia de captura.

Comprobaciones previstas para la infraestructura, además de la ejecución del escenario según la interfaz del runner que se apruebe:

```bash
python3 -m unittest discover -s tests/gui/e2e -p 'test_*.py'
bash -n tests/gui/e2e/launch.sh
sha256sum "$reference_jmo" "$candidate_jmo"
```

**Aceptación propuesta.** Todos los casos previstos pasan los oráculos y coinciden en estado estructurado y gráficos completos. Cualquier divergencia queda reproducida, localizada y explicada. Entregar evidencia para revisión independiente. El mantenedor decide el cierre automatizado y realiza la aceptación manual con entorno, acción, resultado esperado y PASS/FAIL/NA. [Procedimiento GUI](GUI_VALIDATION.md) · [Acuerdo de trabajo](../../AGENTS.md)

## Riesgos, dependencias y permisos

| Riesgo | Control |
| --- | --- |
| Coincidencia por un error compartido del capturador | Validar el resultado esperado por caso y registrar los errores de infraestructura. Recuperar la cobertura de las tablas y rechazos localizados. |
| Pérdida de precisión o cambio de parámetros | Comprobar el despacho de `stats` y las colas con oráculos directos. Separar el cálculo sobre la distribución completa de la ventana gráfica. |
| Regresión al cambiar familia o reabrir | Diferenciar reconstrucción en R, transición en una instancia abierta y reapertura OMV. Verificar F4E.4-05 con opciones y resultados observables. |
| Regresión gráfica histórica | Comprobar el sombreado, el marcador único de densidad y las consultas fuera del soporte uniforme. [Sombreado](../../audit/CONTINUOUS_SHADING_2026-11-17.md) · [Marcador](../../audit/DENSITY_MARKER_2026-11-17.md) · [Soporte uniforme](../../audit/UNIFORM_SUPPORT_2026-11-17.md) |
| Confundir un problema de runtime, cliente o capturas con una regresión | Comparar en el mismo entorno, verificar identidad de JMO y catálogos, y confrontar ubicaciones y mensajes de las incidencias conocidas. |

Secuencia propuesta: **5D.1 verificada localmente → 5D.2 autorizada y revisada → 5D.3 autorizada y revisada → decisión del mantenedor sobre cierre**. Ante una regresión, un cambio inesperado de Git o una decisión metodológica, de dependencias o de alcance pendiente, detener la fase y documentar el caso. F6-07 y la auditoría multiplataforma de fase 9 conservan su propio alcance. Actualizar `STATUS.md`, `TASKS.md` y `REPORT.md` al concluir cada tarea autorizada, además de `GUI_VALIDATION.md` para 5D.3. La integración en mantenimiento requiere aceptación manual y autorización explícita. [Tareas](TASKS.md) · [Hoja de ruta](ROADMAP.md)

La sesión usa Auto-review y el perfil administrado `workspace-write`. Se comprobaron la lectura de código y metadatos Git y la escritura de artefactos en `/tmp`. El perfil permite editar archivos de trabajo del checkout y reserva lectura para los directorios protegidos declarados, incluido `.git`. La consulta SSH ordinaria falló por DNS. La consulta acotada con elevación de `git ls-remote` pasó y confirmó ambas ramas vivas. Ese acceso acreditó la lectura remota durante la recuperación. Crear ramas, publicar cambios, instalar módulos, archivar evidencia en Dropbox e integrar cambios requieren autorización para cada operación. La autorización posterior para publicar este informe cubre exclusivamente el commit y push de este documento.
