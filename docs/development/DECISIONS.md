# Technical and statistical decisions

Statistical and methodological decisions require explicit maintainer approval before implementation. The maintainer performs and accepts manual jamovi validation. See [Working agreement](../../AGENTS.md).

- 1.0.1 removes inactive regression code/imports (lmtest, car, latex2exp, plyr); do not remove regression work from feature/regression.
- Native palette for pie/doughnut, normal overlays and boxplot points; shapes distinguish normal/moderate/extreme (19/17/8). Deterministic stacked geom_point offsets preserve y; no geom_dotplot dependency or jittered y for stack.
- Native addFootnote replaces private footnote manipulation. Upstream alphabetic gaps and stale cache documented; no private workaround.
- Mixed Data empty group selection returns quietly; scatter controls depend on scat; SE on scat and non-none line; ordinal Range disabled without changing value. Preserve disabled option values generally.
- Frequency helpers shared across three univariate analyses; numeric ascending observed distinct values with precision disambiguation; ordinal factor level order, nominal unused levels retained. Missing row separate from literal category Missing via positional keys. Percentages exclude missing; cumulative excludes missing; odds count/(valid-count), infinite when all valid observations in one category.
- Frequency table initialization preserves compatible existing columns; compare exact structure and row labels; update changed cells only, direct addRow on rebuild, keep identical notes. No private API, persistent cache or arbitrary cap on distinct values. F4-08 remains open. Phase 4D has no demonstrated performance gain in the jamovi GUI.
- Use native translation context and explicit owner self in helpers; avoid duplicated registry. No user-data label translation.
- Historical Spanish/Catalan branches are translation sources only, not for merging obsolete code.
- Usar [checkouts Git independientes fuera de Dropbox](CHECKOUTS.md). GitHub es la fuente del código y Dropbox conserva la evidencia. La copia Linux aislada está operativa; el flujo Windows se aplicará en la sesión de validación. Se conserva el checkout original con sus cambios locales.

## F6-03 — Formato numérico nativo en 1.0.1

El mantenedor acepta la limitación técnica de jamovi 2.7.30. Las celdas numéricas conservan el formato nativo y las preferencias de presentación del cliente. La integridad de las celdas, la precisión interna, la exportación y la compatibilidad OMV tienen prioridad sobre la eliminación de ceros finales, el límite de dos decimales y la diferenciación visual de límites muy próximos dentro de la tabla. El renderer aplica el formato a la columna y el protocolo carece de un rótulo alternativo por celda numérica. Se conservan el tipo y el valor de cada celda. La personalización del formato por celda queda fuera del alcance de 1.0.1.

Las reglas aprobadas de redondeo, ceros finales, valores pequeños y confianza inferior al 100 % siguen vigentes para los textos, títulos y etiquetas gráficas donde sean aplicables. Esta decisión autoriza publicar el avance local `76a8a1d` y su automatizador para revisión independiente, con la corrida en jamovi pendiente. [Evidencia y cobertura](REPORT.md#6b--confianza-efectiva-y-mensajes-de-lorenz)

## 9A — Criterio propuesto de equivalencia del JMO

Pendiente de revisión independiente y aprobación del mantenedor. La igualdad
binaria exige el mismo SHA-256 del JMO. La equivalencia de 9A exige el mismo
inventario de archivos extraídos. El informe conserva los SHA-256 originales
de ambos JMO y de cada archivo extraído que difiera.

- En `jamovi.yaml` y `jamovi-full.yaml`, comparar todos los bytes salvo el
  valor de una única marca válida `build-time`. En el DESCRIPTION instalado,
  aplicar el mismo criterio a la fecha de `Built`. En `Meta/package.rds`,
  verificar que `DESCRIPTION["Built"]` coincida con el DESCRIPTION instalado y
  que `Built.Date` coincida con esa fecha. Comparar estrictamente el resto.
- En `saRa.rdb` y `saRa.rdx`, verificar el inventario de objetos y referencias,
  el modo de compresión, la cobertura de los bytes indexados y la deserialización.
  Los objetos ordinarios se comparan con igualdad estricta, incluidos los
  números, valores ausentes, entornos, atributos y bytecode.
- En R6, comparar los bindings del generador y de la cápsula observada de R6,
  incluida su topología compartida. Las clausuras pueden tener distinto
  entorno únicamente cuando cada clausura apunta a su generador o cápsula
  ya emparejada. Se comparan argumentos, cuerpos, atributos y bytecode.
- Comparar los bindings de `.__NAMESPACE__.` y los de sus entornos
  `exports` y `lazydata`. Cada `path` debe coincidir con la ruta de instalación
  aislada que registró su propio build. Verificar que ambas
  `.__S3MethodsTable__.` estén vacías y tengan el mismo entorno padre de base,
  atributos y estado de bloqueo. Comprobar la correspondencia de las referencias
  a los entornos inspeccionados.

Este criterio mide el contenido de los artefactos comparados con el R local
registrado. Los resultados estadísticos y el comportamiento en jamovi siguen
pendientes de 9B y 9C.

## F4E.4-06 — Decisión del mantenedor (2026-12-08)

Se aprueba conservar el comportamiento actual de Categorical Data
respecto a las variables transformadas de nominales a ordinales.

La modificación del selector y la revisión del tratamiento de
variables ordinales se aplazan a la versión 1.1.0.

Clasificación para 1.0.1: no bloqueante.
No se autorizan cambios funcionales derivados de esta incidencia.

## 2026-12-10 — Cierre de fase 9 y apertura de fase 10

El mantenedor acepta el intercambio y el retorno de los siete OMV,
cierra F9-03, 9D y 9E para el candidato `8fd469f` y autoriza la
integración por avance rápido y la preparación 1.0.1. En el alcance
revisado, F9-01, F9-02, F4-08, F4E.4-06 y las incidencias de jmvcore
se conservan como comportamientos conocidos, y F6-08 como comportamiento
esperado. Se difiere la ejecución integral del automatizador Windows
sin que bloquee 1.0.1. Se preservan las decisiones de diseño previas.


## Maintenance 1.0.2 — M3 (2026-12-19)

# M3 — Decisiones ratificadas

Fecha: 2026-12-19.

## Diagnóstico y estrategia

- M3-D01: aceptar la corrección upstream de #1926.
- M3-D02: aceptar el helper centralizado M3.3-B.
- M3-D03: descartar la simplificación experimental D3.
- M3-D04: conservar la reconstrucción estructural ordinal.
- M3-D05: mantener compatibilidad con jamovi estable.
- M3-D06: no actualizar la biblioteca habitual de R.
- M3-D07: aplazar la retirada del workaround.
- M3-D08: conservar las evidencias experimentales.

## Aceptación final

- M3-D09: aceptar las comprobaciones GUI G01-G04.
- M3-D10: clasificar M3-OBS-01 como INFO no bloqueante.
- M3-D11: no modificar la inicialización de bivnum.
- M3-D12: conservar el workaround centralizado.
- M3-D13: aceptar M3 en R/Linux y GUI nativa Linux.
- M3-D14: autorizar el cierre documental sin commit ni push.

Ratificación del mantenedor mediante conversación
ChatGPT Módulo saRa, 2026-12-19.

Expediente: `Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M3.5-B-20261219-150919`.


## Maintenance 1.0.2 — M2 (2026-12-20)

Ratified by the maintainer on 2026-12-20.

- M2-D01: Accept all five visual validation criteria.
- M2-D02: Retain the current SVG and YAML declaration.
- M2-D03: Adopt native icon packaging without manual injection.
- M2-D04: Retain both parallel jamovi installations.
- M2-D05: Retain the isolated experimental compiler environment.
- M2-D06: Do not raise the minimum jamovi version at this stage.
- M2-D07: Defer backward and cross-platform qualification to M9.
- M2-D08: Authorize documentary closure only; no commit or push.
- M2-D09: Require explicit Flatpak --system or --user selection
  in subsequent validation procedures.
- M2-D10: Retain the experimental JMO as evidence, not as a
  publication artifact.

## Maintenance 1.0.2 — M4 (2026-12-20)

# Maintenance 1.0.2 — M4 decisions

Date: 2026-12-20

The following decisions were previously ratified
by the maintainer for the scope of M4.

| ID | Ratified decision |
|---|---|
| M4-D01 | Generalize the R source package exclusion rules. |
| M4-D02 | Exclude development documentation and scripts from the distributed R source package while retaining them in Git. |
| M4-D03 | Exclude GUI validation assets while retaining all testthat files. |
| M4-D04 | Remove both redundant legacy SVG files while retaining the README PNG and native jamovi SVG. |
| M4-D05 | Anonymize the personal Windows path without changing historical validation results. |
| M4-D06 | Defer physical separation of development materials from the repository. |
| M4-D07 | Validate the cleanup in an isolated experimental source tree before transferring changes. |
| M4-D08 | Require functional equivalence and regression protection before accepting the transfer. |

## Validation interpretation

The compiled R package is assessed using exact
object comparison where applicable and structural
comparison for independently reconstructed
environment objects.

The namespace installation path and explicitly
verified generated build timestamps and hashes
are treated as build metadata.

These comparison rules do not authorize changes
to statistical algorithms, analysis options,
translations, or result structures.

The acceptance scope is R/Linux and native Linux
module construction. Final interactive and
cross-platform qualification remains in M9.

No commit or push is authorized by this record.

## Maintenance 1.0.2 — M7 (2026-12-20)

# Maintenance 1.0.2 — M7 decisions

Date: 2026-12-20

- M7-D01: Remove the 12 identified obsolete
  commented code blocks.
- M7-D02: Remove associated commented statements
  and closing braces.
- M7-D03: Preserve executable indic references.
- M7-D04: Preserve the .treatAsFactor definition.
- M7-D05: Relocate all five paired HL NEWS entries
  to VERSION 1.0.0.
- M7-D06: Preserve the literal NEWS entry content.
- M7-D07: Require exact parsed R equivalence.
- M7-D08: Apply changes experimentally first.

Historical implementation and NEWS commit:
cc15a0dcbad46671f8d8f1a74197252d1ba0de3f

No candidate transfer, commit or push is
performed by this experimental task.


## Maintenance 1.0.2 - M5 closure (2026-12-20)

M5 consolidates the previously ratified refactoring
decisions without changing statistical methodology.

The accepted scope consists of three production files
and two test files. The 19 new private helpers preserve
the original algorithms and observable behavior.

Historical mock adaptations bind actual private methods
without changing assertion expressions.

M1 distribution rejection behavior and M3 compatibility
mechanisms remain protected.

The accumulated M5.4-R3 measurements are adopted for
consolidated reporting: 394 to 85 deparsed lines across
the three main methods, with 23 non-target methods exact.

Earlier individual line counts are retained as historical
measurements and must not be mixed with the accumulated
measurement convention.

Independent regression development is permitted.
Isolation is checked against the regression state captured
at the beginning of each maintenance operation.

No statistical change, dependency change, version change,
commit, push or publication is authorized by this closure.

## M6 definitive closure (2026-12-21)

# M6 consolidated decisions

## Ratified terminology decisions

M6-D01: Alternative hypothesis terminology.
M6-D02: Explicit Somers' d dependent dimension.
M6-D03: Box plot terminology.
M6-D04: Counts and Percentages terminology.
M6-D05: Lollipop plot terminology.
M6-D06: Doughnut plot terminology.
M6-D07: Fewer than 20 observations wording.
M6-D08: Visible eponym typography.
M6-D09: Native translation workflow.
M6-D10: Experimental isolation and equivalence.

## Ratified historical test adaptations

M6-B-D01 through M6-B-D06:
Four textual expectation adaptations only,
with unchanged statistical assertions,
fixtures, tolerances and skip policies.

## Ratified native translation qualification

M6-C-D01 through M6-C-D06:
Causal pkgload diagnosis, isolated installation,
native resource qualification and reuse of
the isolated installed packages.

## Ratified final qualification and integration

M6-R2-D01 through M6-R2-D06:
Instrumental recovery, 48 complete analyses,
numerical and structural equivalence,
912 static translation checks,
M9 GUI/graphical deferral,
and authorized transfer of 35 files
with documentary closure.

## Technical reconciliation

The seven formatting successor hashes
were qualified before final reconciliation.

M6-OBS-02 is a technical traceability
observation, not a new maintainer-ratified
design decision.

The integrated source matches the qualified
manifest exactly.

The remaining GUI and release obligations
are not waived.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M6.4-D-20261221-110307

## M8 definitive closure (2026-12-21)

M8-D01: RATIFIED — Option C.

Preserve current categorical variable admission in maintenance/1.0.2.

Defer ordinal admission to future functional development, consistent with F4E.4-06.

No functional implementation authorized.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M8-CLOSURE-20261221-111234


## M11 closure and COD-PUB-01 (2026-12-27)

FINAL-D01–FINAL-D10 ratified. LOW-01 and LOW-02 CLOSED_R_LINUX; C3-OBS-01 CLOSED_CONDITIONAL_R_LINUX. Publication preparation dated 2026-12-27, external release pending separate qualification. Analysis schema versions retained for compatibility; module and package versions prepared as 1.0.2.

Proposed publication-only declaration: add yaml to Suggests because existing and M11 source tests call yaml::read_yaml directly. No minimum version or runtime dependency change. Transfer requires explicit maintainer ratification. Preserve generated native translation resources when present during a native build.
