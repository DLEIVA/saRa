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
