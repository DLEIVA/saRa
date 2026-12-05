# Próximas tareas · aceptación manual de fase 5 y planificación de fase 6

## Fase 6 — Terminología y presentación

Plan general aprobado por ChatGPT Módulo saRa sobre `8f6ac573`. Quedan para aprobación las propuestas específicas del [inventario de F6-01–07](PHASE_6_INVENTORY.md), incluidas terminología EN/ES/CA, formato numérico y estados iniciales. La fase 5 está cerrada técnicamente. Se puede revisar el plan de fase 6 mientras se prepara la [validación visual y manual conjunta](GUI_VALIDATION.md#validación-visual-y-manual-conjunta-de-5a5e). Antes de implementar, el mantenedor debe aprobar los criterios de presentación, el alcance y la rama y el SHA de partida. La referencia de fase 5 incluye la aceptación manual que sigue pendiente y la integración requiere autorización expresa. Las incidencias F4-08, F4E.4-06, las de jmvcore y la auditoría multiplataforma de fase 9 conservan su propio seguimiento.

| Prioridad propuesta | Trabajo | Dependencia y criterio verificable |
| --- | --- | --- |
| Primera · inventario y reglas de F6-01–04 | Inventariar títulos de resultados y secciones, controles, columnas y cadenas dinámicas EN/ES/CA. Proponer un glosario para Goodman–Kruskal, Somers d, Theil U, diagrama de caja, binomial negativa y desviación estándar geométrica. Revisar la redacción de f, SP50/SP80, rho de Spearman, erratas y la descripción de pares de Wilcoxon que aún menciona una prueba t. | Fijar diferencias aprobadas por ID, contexto y cadena. Usar title case en títulos de resultados/secciones y sentence case en controles/columnas conforme al criterio EN. Para ES/CA aprobar el estilo por idioma. Preservar etiquetas literales y reglas de i18n. La nomenclatura y las fórmulas estadísticas existentes son entradas de la revisión. |
| Segunda · formato y mensajes de F6-01–04 | Preparar cambios coherentes de formato para la mediana efectiva e IC en Mann–Whitney/Wilcoxon, hasta dos decimales sin ceros redundantes, y revisar cabeceras, notas y rótulos de gráficos. Preservar el salto de línea en el motivo de Lorenz no disponible. Definir qué presentación corresponde a NaN, NA e infinito en los contextos revisados. | Aprobación previa de las reglas de formato, incluidas cifras pequeñas, redondeo y separador decimal. Comparar los valores subyacentes a precisión completa, el contenido guardado y las cifras formateadas en EN/ES/CA. Preservar el significado de estados indefinidos. |
| Tercera · F6-05 | Unificar estados iniciales, con el título primero y resultados pertinentes al tener selección o parámetros útiles. Inventariar estados iniciales de los 12 análisis, incluyendo selección parcial, retirada y recuperación. | Acordar qué resultados son pertinentes por análisis. Comprobar orden, visibilidad, identificadores, preservación de la selección y reapertura de OMV. |
| Tercera · F6-06 | Omitir notas de normalidad sin variables o sin resultados pertinentes. | Aplicar la regla común de F6-05. Comprobar inicio, selección parcial, casos sin observaciones válidas, retirada y recuperación de notas cuando vuelvan a aplicar. |
| Tercera · F6-07 | Revisar espacios vacíos, títulos y mensajes traducidos en errores de distribuciones continuas y discretas. | Usar los casos inválidos de 5D y las reglas de F6-05. Acordar el tratamiento visual del caso histórico Normal `NaN`. Verificar ausencia de tablas, valores y gráficos obsoletos y recuperación al volver a parámetros válidos. Cualquier cambio en validación o definición requiere aprobación específica. |

La agrupación de F6-01–04 sigue los temas de la hoja de ruta. El inventario debe confirmar la correspondencia detallada antes de asignar cambios. Priorizar lotes pequeños de texto y formato después de aprobar sus reglas, y tratar después los estados de presentación que comparten lógica. Registrar por lote las cadenas, pantallas y fuentes afectadas, los oráculos y los casos que requieren inspección visual. Mantener el alcance de las revisiones lingüísticas globales de fases 7 y 8.

### Validación y ejecución híbrida

1. **Codex.** Inspeccionar código y catálogos, preparar los diffs aprobados y los oráculos focalizados. Verificar API pública, estabilidad de opciones e identificadores, valores exactos y mensajes esperados. En las comparaciones de interfaz, enumerar por adelantado el cambio visual esperado y verificar también las rutas vecinas.
2. **Terminal Linux.** Reutilizar los fixtures, comparadores y el patrón de ejecución por unidades de 5F. Parametrizar los SHA de fase 6 en una futura adaptación autorizada. Ejecutar localmente la preparación nativa, extracción de catálogos, suites completas en los dos runtimes y capturas limitadas a casos afectados, con logs, hashes y resumen en Dropbox. Reutilizar evidencias previas de casos y builds verificables. Las matrices gráficas amplias requieren autorización separada. [Protocolo híbrido](VALIDATION.md#ejecución-híbrida-local-de-5f)
3. **Criterio para revisión por lote.** Validar el diff esperado de textos, formatos y estados en EN/ES/CA, las firmas históricas de incidencias y la preservación de resultados, esquemas e interoperabilidad con OMV. Atribuir variaciones en aserciones. Entregar un resumen con baseline, candidato, checks y diferencias. Si aparece una regresión funcional o una decisión metodológica o de interfaz sin resolver, detener el lote. El mantenedor realiza y acepta la validación visual y manual.

## 5F — Auditoría integrada de la fase 5

El mantenedor aprobó el plan técnico y autorizó preparar la infraestructura y los controles estáticos con Codex. Las verificaciones costosas se completaron desde Linux y se aprobaron técnicamente. Se mantienen la inspección visual humana y la aceptación manual de 5A–5E como pendientes. [Comandos, checkpoints y reanudación](VALIDATION.md#ejecución-híbrida-local-de-5f)

### 5F.1 · Fijar entradas y conciliar evidencias

- Verificar rama, HEAD, seguimiento, remoto y árbol. Exportar `2b1d7b7` como referencia previa a fase 5 y fijar `b2cc623` como candidato funcional acumulado. Para las suites del candidato incluir `5bd42c5` y cualquier cambio de pruebas autorizado en 5F, identificando por separado el árbol que ejecuta cada suite. Registrar commits, árboles, versiones y hashes. Confirmar el alcance con un diff de rutas y el diff de código antes de ejecutar.
- Verificar manifiestos, scripts, entradas, logs y correspondencia con los candidatos de 5A–5E. Reutilizar las evidencias parciales verificables para localizar discrepancias y cubrir las comparaciones intermedias. Ejecutar una comparación directa de extremo a extremo entre la referencia y el candidato acumulado. Conservar las matrices gráficas originales y sus diferencias. Si se autoriza una repetición gráfica focalizada, fijar ambos JMO, verificar los perfiles y repetir únicamente los casos sin evidencia reutilizable o con una discrepancia reproducible. [Evidencia gráfica](GUI_VALIDATION.md) · [Informe de auditorías](REPORT.md)

### 5F.2 · Equivalencia funcional y contratos

| Ruta | Casos mínimos del escenario integrado |
| --- | --- |
| 5A · Tablas bivariantes | Nominal y ordinal con cero, una y dos variables, niveles vacíos, medidas activadas y desactivadas, totales y esperadas sólo donde corresponda. Comparar tipos, claves, orden, valores, visibilidad y notas. |
| 5B · Asociación ordinal | Orientación, empates, márgenes vacíos, denominadores nulos, recuentos de pares e índices. Contrastar tablas, notas y los estados de barras, heatmap y alluvial. |
| 5C · Wilcoxon | Pares completos, incompletos y retirados, eliminación por pares y listwise, empates, alternativas, intervalos y opciones exactas y bootstrap. Verificar tablas reconstruidas, notas, orden de llamadas aleatorias y callbacks. |
| 5D · Distribuciones | Seis familias continuas y comprobación colateral de las cinco discretas. Comparar densidad, CDF, supervivencia, intervalos, cuantiles, colas, límites y transiciones con parámetros inválidos y recuperación. |
| 5E · Datos categóricos | Selección vacía, dos variables válidas, otra sin datos útiles, niveles no observados, ausentes, empates y etiquetas Unicode y literales. Comprobar registro, orden, dimensiones, invalidación, callbacks, dos modos de frecuencia y los cinco tipos de gráfico. |

Por caso y runtime, comparar resultados estructurados con `identical(num.eq=FALSE, single.NA=FALSE)` y aplicar oráculos independientes sobre la referencia y el candidato. Comprobar explícitamente los valores, clases, atributos, NA/NaN, precisión, notas, condiciones y recursos esperados. Rechazar con controles negativos estados ausentes, resultados erróneos compartidos, cambios de orden y errores de denominador. Controlar la aleatoriedad en el banco de pruebas y conservar el protocolo de repeticiones de Pie en GUI. Para persistencia, contrastar las opciones, los identificadores y los resultados guardados en los OMV ya validados. Conservar las excepciones instrumentales documentadas, como el índice transitorio del análisis.

### 5F.3 · API pública y pruebas acumuladas

- Comparar `NAMESPACE`, firmas y valores por defecto de las funciones exportadas, y la interfaz declarada por `jamovi/*.a.yaml`, `*.r.yaml` y `*.u.yaml`. Revisar identificadores, tipos, orden, opciones, dependencias de interfaz y de resultados, callbacks, `clearWith`, dimensiones y API de tablas, imágenes, notas y traducción. Verificar preparación nativa y diffs generados en copias aisladas.
- Ampliar `tests/testthat/test-categorical-plot-theme.R` manteniendo las raíces actuales (`.paretoPlot` y Wilcoxon `.run()`). Inventariar contra el diff cada helper extraído en los siete archivos R afectados y los métodos privados nuevos alcanzables desde las rutas modificadas. El inventario incluye `.saraInitContingencyTable()`, los helpers ordinales, los siete helpers Wilcoxon, el evaluador continuo y sus tres escritores de tablas y los cuatro helpers categóricos. Recorrer cuerpos R mediante el AST, incluidas funciones anidadas y ramas sin cobertura dinámica. Registrar archivo, función y llamada. Exigir que cada `pkg::nombre` resuelva a una exportación invocable en ambos runtimes y señalar `:::`, accesos a internals y despacho dinámico que impidan acreditar la API pública en producción. Verificar manualmente llamadas de métodos de jmvcore y el contexto de traducción. El acceso de prueba al cuerpo privado se limita al instrumento de inspección. Añadir controles negativos para una exportación mal escrita, una llamada interna y un helper omitido.
- Ejecutar focalizadas por ruta y las suites completas de la referencia y del candidato en R local 4.6.2/jmvcore 28.3 y en R integrado 4.5.0/jmvcore 2.7.12. Contrastar la referencia histórica (3403 PASS local, 3401 integrado) y el candidato con la prueba corregida (3621 local, 3619 integrado). Atribuir cualquier delta de PASS a aserciones concretas. Exigir coincidencia por ubicación, mensaje y naturaleza de los tres SKIP locales y los cuatro FAIL y tres WARN integrados conocidos. Ejecutar las 34 aserciones de selectores con Node 16.14.2 de jmvtools, las pruebas Python del banco GUI y la comprobación de sintaxis de su lanzador. Guardar logs y artefactos fuera del checkout. [Protocolo de validación](VALIDATION.md) · [Incidencias conocidas](KNOWN_ISSUES.md)

### 5F.4 · Traducciones y criterios de entrega

- Contrastar extracción nativa y catálogos ES/CA contra la referencia, incluidos claves, contexto, placeholders, HTML, símbolos y literales de usuario. Revisar llamadas `.` y `jmvcore::format` en los helpers, con el propietario correcto. Verificar EN, ES y CA en resultados, títulos, ejes, leyendas, notas, errores y estados reconstruidos. Comprobar la salida generada y los catálogos compilados si se autoriza un build. Mantener el alcance de las fases lingüísticas 7 y 8. [Guía de internacionalización](I18N_GUIDELINES.md)
- Criterios para presentar 5F a revisión independiente: contratos y resultados equivalentes, inventario de helpers completo, APIs públicas acreditadas, catálogos y salida EN/ES/CA coherentes, ninguna incidencia nueva y deltas de pruebas explicados. Conservar los dos árboles, comandos, manifiestos, comparaciones y evidencias reproducibles en Dropbox. Cualquier diferencia funcional reproducible, incompatibilidad de API, clave perdida o nueva incidencia detiene el trabajo para revisión antes de corregir. Mantener identificadas las diferencias de Pie y las incidencias preexistentes, incluida la condición genérica ante una media Normal `NaN`. La revisión independiente y la autorización del mantenedor preceden a cualquier integración, que también requiere la aceptación manual.

## Cierre de 5D

El mantenedor aprobó documentalmente 5D.3 en `68a6c461f160d0020088c8365e5b66a9541113d9` y cerró 5D por equivalencia automatizada para el candidato funcional `02520b6de0b5f7c490092a00f492523ba244c396`. Se mantienen la inspección visual humana y la aceptación manual en jamovi como pendientes. Los 33 estados, 165 pares de imágenes y 135 gráficos completos de 5D.3, el archivo de evidencias de Dropbox y las incidencias previas de R, incluida la condición genérica de media Normal `NaN`, permanecen documentados. [Informe](REPORT.md#5d--aceptación-automatizada) · [Evidencias de 5D.3](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

## 5E — Inicialización y preparación de gráficos de Categorical Data

**Estado y autorización.** El mantenedor aprobó independientemente el plan `6c5e44e` y autorizó exclusivamente implementar, verificar y publicar 5E.1. El candidato funcional es `b2cc623`. La captura validada de referencia precedió a la edición. Se obtuvieron 24 escenarios, 45 resultados de callbacks y nueve estados reconstruidos exactos, con 1156 PASS y un skip conocido en las pruebas focalizadas. El mantenedor aprobó la revisión independiente de 5E.1 y autorizó 5E.2. 5E.3 fue ejecutada y aprobada técnicamente. La aceptación manual sigue pendiente. La planificación original se conserva a continuación como referencia de alcance. [Resultados, incidencias y evidencia reproducible](REPORT.md#5e1--equivalencia-inicial-de-gráficos-categóricos)

**Alcance.** El análisis univariante `catSummary` inicializa y prepara cinco imágenes por variable. Las responsabilidades de las tablas de frecuencias, odds e índices se conservan y se comprobarán como controles de regresión. El Bivariate Categorical Data (`bivcat`) pertenece al trabajo de 5A y queda fuera de esta refactorización. [Inventario de fase 5](REPORT.md) · [Acuerdo de trabajo](../../AGENTS.md)

### Resultado de 5E.2

Tras la aprobación independiente de 5E.1 en `86dd04c`, se auditó el candidato intacto `b2cc623` frente a `6c5e44e`. En cada runtime coincidieron 24 escenarios, 45 resultados de callbacks, nueve transiciones, 15 configuraciones de tablas y 90 configuraciones de capas. El candidato publicado obtuvo 3621 PASS en R local y 3492 PASS en integrado. En la suite integrada, además de las cuatro incidencias históricas, aparecieron dos errores de prueba porque jmvcore 2.7.12 carece de `Image$mode`. La adaptación documentada y aislada verificó los restantes campos de imagen y dio 3619 PASS con las cuatro incidencias históricas. La revisión independiente aprobó la equivalencia condicionada a corregir la prueba. `5bd42c5` satisfizo la condición con 3621 PASS en local y 3619 PASS en integrado. Quedó autorizada 5E.3. [Verificación de compatibilidad](REPORT.md#5e2--cierre-de-la-incidencia-de-portabilidad-de-pruebas) [Informe, incidencias y archivo de evidencia](REPORT.md#5e2--auditoría-de-equivalencia-de-gráficos-categóricos)

### Mapa de archivos y contratos

| Código y evidencia | Responsabilidad para 5E |
| --- | --- |
| [`R/catsummary.b.R`](../../R/catsummary.b.R#L110) | `.init()` configura tablas y llama a `.initPlots()`, que recorre `vars` y añade imágenes de 600 × 600 al grupo de la variable. Mantener el orden de registro `pie`, `dough`, `lolli`, `pareto`, `bar`, los nombres, los callbacks, el propietario de opciones y `clearWith`. Solo Lollipop y barras añaden sus opciones `f2p.lolli` y `f2p.bar` al invalidar. |
| [`.preparePlots()`](../../R/catsummary.b.R#L239) y [callbacks](../../R/catsummary.b.R#L383) | `.run()` calcula y puebla las tablas antes de preparar gráficos. `.preparePlots()` omite las columnas sin observaciones válidas y escribe el estado de cada imagen seleccionada. Mantener el orden actual de escritura, los campos `data`, `names`, `labels`, `type` y los campos específicos `freqtype` y `scaleRight`. Los callbacks `.piePlot()`, `.doughnutPlot()`, `.lolliPlot()`, `.paretoPlot()` y `.barPlot()` retornan `FALSE` si falta el estado y constituyen la referencia de renderizado. |
| [Esquema de análisis](../../jamovi/catsummary.a.yaml), [resultados](../../jamovi/catsummary.r.yaml), [interfaz](../../jamovi/catsummary.u.yaml) y [cabecera generada](../../R/catsummary.h.R) | Preservar la API pública `catSummary()`, los predeterminados y los identificadores de opciones y resultados, incluidos `vars`, `plots`, `frequencies` e `indices`. Los arrays de gráficos y frecuencias están vinculados a `vars`. El título de grupo usa el nombre de la variable y las frecuencias conservan `visible: (levels($key))`. |
| [Proveedor nominal](../../jamovi/js/catsummary.js) y [frecuencias](../../R/frequency-tables.R) | El proveedor JS filtra por medida nominal. La selección ya guardada y la llamada R con factor ordenado siguen el comportamiento registrado en F4E.4-06. Las frecuencias compartidas ya tienen su propia construcción, claves, ausentes y odds. El recuento para gráficos excluye NA y mantiene niveles declarados aun con cero casos. La tabla de resultados y el gráfico tienen reglas propias para ausentes. |
| [Temas y paletas](../../R/utils.R#L540), [pruebas de tema](../../tests/testthat/test-categorical-plot-theme.R) y [orden](../../tests/testthat/test-categorical-plot-order.R) | Mantener `ggtheme`, `theme`, `.saraPlotTextStyle()` y `jmvcore::colorPalette()`, el fallback `jmv`, tipografía, fondo, colores, escalas y geometrías. `ggrepel` es un consumidor gráfico existente que requiere control de repetibilidad durante la comparación. Los catálogos EN/ES/CA y los literales, incluidas las traducciones de ejes y `Cumulative percent (%)`, son referencias de equivalencia. |

Auditorías a conservar durante la revisión: [tema categórico](../../audit/CATEGORICAL_THEME_STEP3_2026-11-27.md), [despacho nominal](../../audit/NOMINAL_REFACTOR_STEP4_2026-11-27.md), [disposición polar](../../audit/POLAR_LAYOUT_STEP6_2026-11-27.md), [porcentajes polares](../../audit/POLAR_PERCENTAGES_STEP7_2026-11-27.md) y [paleta polar nativa](../../audit/JMV_POLAR_PALETTE_STEP8_2026-11-27.md).

### 5E.1 · Refactorización propuesta

1. **Capturar la referencia primero.** Por variable y opción, registrar la secuencia de imágenes creadas, identificadores, dimensiones, invalidaciones, presencia de estado y representación de cada campo. Guardar un caso nominal observado, otro con niveles no observados, datos sin válidos, un factor ordenado aceptado por R y las selecciones vacía y parcial. En este análisis univariante, una selección parcial significa que hay variables añadidas y otras aún ausentes o que parte de la selección carece de observaciones válidas. Las selecciones de fila/columna son del análisis bivariante.
2. **Factorizar el registro de imágenes.** Las cinco ramas llaman a `jmvcore::Image$new()` y `group$add()` con la misma estructura. Evaluar una especificación local y ordenada de opción, nombre, callback y dependencias, o un constructor privado pequeño que reciba esos datos. Mantener la creación condicional por variable, la misma posición en el grupo y los mismos `clearWith`. No introducir un registro global compartido con otros análisis.
3. **Separar recuento y construcción de estados.** Sectores, anillos, Lollipop y Pareto repiten `table(column)`. Preparar una sola vez ese recuento por variable válida y únicamente cuando algún gráfico lo necesita, si el cotejo confirma la equivalencia. Barras pasa por `as.data.frame(table(data[var]))`. Mantener inicialmente esa ruta y compartirla solo si se demuestra identidad de tipos, clases, atributos, nombres de fila, niveles y orden para la API R y jamovi. Mantener la exclusión de ausentes, el orden declarado y los ceros, sin reutilizar el recuento de tabla con `useNA='always'`.
4. **Mantener transformaciones específicas.** En sectores, preservar posiciones del acumulado inverso y el texto de recuento y porcentaje redondeado. En anillos, preservar intervalos acumulados, punto medio y texto, incluida la supresión de etiquetas de sectores de tamaño cero en el render. Lollipop y barras tienen opciones independientes y porcentajes sin redondear en el estado. Pareto ordena por frecuencia decreciente, conserva el orden de los empates que produce la referencia, acumula recuentos y mantiene `100/N` en la escala secundaria. Conservar también el orden de escritura de los estados.
5. **Escribir regresiones dedicadas y limitar el diff.** Basar los cambios funcionales en `R/catsummary.b.R` y añadir las pruebas necesarias para el registro y ciclo de vida de imágenes. Mantener `.compute()`, las tablas, las capas de los cinco callbacks, los esquemas, la interfaz y los catálogos como referencias. Las similitudes entre los temas polares, las lecturas repetidas de `image$state` y las diferencias de precedencia de `ggtheme` quedan fuera de la extracción inicial: compartirlas tendría riesgo gráfico sin ser necesario para la tarea.

**Criterio propuesto.** Coincidencia exacta de estados completos con `identical(num.eq=FALSE, single.NA=FALSE)` por caso, más controles afirmativos de estructura y valores. Conservar el comportamiento con selección vacía, gráficos desactivados o columnas sin observaciones válidas. Distinguir la creación de la imagen de la asignación de su estado. Una columna seleccionada sin observaciones válidas puede tener imágenes registradas cuyos callbacks retornan `FALSE` al carecer de estado. Anotar por separado el caso upstream de `select()` vacío y validar la ruta del cliente en 5E.3. Cualquier diferencia funcional reproducible detiene la tarea antes de cambiar el contrato.

### 5E.2 · Auditoría de equivalencia

Tras la revisión de 5E.1, ejecutar sobre exportaciones limpias de referencia y candidato, con el R local y el integrado instalados. Comparar dentro de cada runtime. Registrar versiones, advertencias, rechazos, notas, tipos de celdas, esquemas, estado de imagen, datos de capas, escalas y propiedades de tema. Correr las suites completas, contrastar las incidencias de la referencia por mensaje y ubicación y explicar todo cambio de recuento. El último antecedente completo es 5D.2 con 3492 PASS y tres SKIP locales, y 3490 PASS, cuatro FAIL y tres WARN históricos en integrado. Los gráficos automáticos de 5D.3 son otra capa de evidencia. [Resultados de 5D.2](REPORT.md#5d2--auditoría-de-equivalencia-en-r)

**Oráculos independientes propuestos.**

- Fijar niveles no alfabéticos `Zeta, Vacío, Alfa, Missing, Beta` y recuentos `3, 0, 3, 1, 1`, con dos NA adicionales. Codificar la expectativa por enumeración de observaciones o literalmente en el fixture, sin usar el helper extraído. Distinguir `Missing` como etiqueta de datos de los NA. Para ocho observaciones válidas, esperar porcentajes `37.5, 0, 37.5, 12.5, 12.5`. El Pareto espera `Zeta, Alfa, Missing, Beta, Vacío` y acumulados `3, 6, 7, 8, 8`, con escala secundaria `12.5`. Añadir un reparto en tercios para distinguir redondeo de etiquetas polares y porcentajes de barras/Lollipop.
- Derivar las posiciones geométricas de los sectores mediante las sumas de categorías posteriores y la mitad de la frecuencia, y las de los anillos mediante los extremos anterior y posterior del acumulado. Verificar empates, ceros, orden de la leyenda, índices de color, etiquetas de usuario literales y la ausencia de estado donde corresponda. En tablas e índices, usar una muestra con expectativas publicadas o calculadas por separado para comprobar que la refactorización preserva sus resultados.
- Probar cada gráfico solo, todos juntos y ninguno. Alternar `f2p.bar` y `f2p.lolli` por separado y comprobar que el otro gráfico conserva su configuración. Cubrir una categoría observada, más de nueve niveles, vacíos declarados, todos NA, filas cero por la entrada compatible, dos variables de las que una carece de observaciones y retirada/reincorporación de una variable. En temas, comprobar el nativo predeterminado y una alternativa, tipografía, fondo y paleta, incluido el fallback sin paleta.

**Controles contra falsos positivos.** Exigir por caso la condición esperada y cobertura distinta de cero de imágenes, capas o celdas. Inyectar error común, gráfico vacío, orden permutado y denominador que incluya NA en el oráculo negativo. La comparación debe detectarlos aunque ambos lados devolvieran el mismo resultado. Normalizar solo campos transitorios identificados, con justificación y evidencia. Verificar un caso válido positivo en los dos runtimes y casos de ausencia prevista con aserciones de estado, no con la mera coincidencia de errores.

Comandos previstos en copias aisladas y con `TMPDIR` fuera del checkout:

```bash
Rscript --vanilla -e 'devtools::load_all(); devtools::test()'
Rscript --vanilla -e 'stopifnot(jmvtools::prepare()==0L); stopifnot(jmvtools::i18nUpdate()==0L)'
"$bundled_node" tests/gui/frequency-selectors.cjs
git diff --check "$reference_sha" "$candidate_sha"
```

Repetir la suite completa en R integrado con el mecanismo usado en 5D.2. Contrastar la preparación nativa de esquemas y los catálogos semánticos ES/CA, incluidos placeholders. Confirmar llamadas a API pública en los helpers tocados sin ampliar la comprobación estática global de fase 5 durante esta fase. **Aceptación propuesta:** comparaciones exactas con oráculos válidos, ninguna incidencia nueva, esquemas e idiomas coherentes con el contrato y revisión independiente antes de la GUI. [Validación](VALIDATION.md) · [Internacionalización](I18N_GUIDELINES.md)

### 5E.3 · Validación gráfica en jamovi

La matriz fue ejecutada tras satisfacer la condición de aprobación de 5E.2. Los resultados y diferencias quedan disponibles para revisión independiente. El mantenedor decide el cierre y realiza y acepta la validación manual. [Validación gráfica](GUI_VALIDATION.md#5e3--gráficos-categóricos-en-jamovi)

Con aprobación posterior, verificar los JMO por commit, SHA-256 y hashes del módulo instalado en los perfiles. Usar ambos builds en EN, ES y CA. Reutilizar la infraestructura GUI y documentar viewport, escala, fuentes y tema. Usar un OMV o fixture sintético con niveles fijados y datos ausentes distinguibles. Cuando se autorice persistencia, guardar y reabrir en un perfil nuevo para verificar opciones, niveles y resultados.

El escenario debe arrancar sin variables, activar gráficos antes de seleccionar, añadir una variable válida y otra sin datos útiles, probar los cinco gráficos, alternar modos de frecuencia, retirar y reponer la selección y comprobar ausencia de estados o recursos obsoletos. Incluir orden de niveles, empates, nivel vacío, tema nativo predeterminado y alternativo, títulos, leyendas y notas EN/ES/CA. La conversión nominal ↔ ordinal puede documentarse como comprobación del contrato existente si se incluye en el escenario aprobado, manteniendo pendiente F4E.4-06.

Exigir por estado valores y tipo de gráfico previstos. Para cada imagen esperada, comprobar recurso actual, decodificación, dimensiones, contenido y vigencia después de la pintura. Para estados sin gráfico, comprobar la ausencia del recurso, además de la vista. Comparar primero el estado estructurado y después los PNG completos y viewports. Repetir con el mismo build para separar inestabilidad de fuentes, pintura o colocación de etiquetas `ggrepel`. Fijar un entorno reproducible y, para pruebas en R, controlar la semilla desde el banco de pruebas. Si el mismo build no reproduce las etiquetas en la GUI, conservar originales y mapas, localizar las diferencias y elevarlas a revisión. **Aceptación propuesta:** oráculos satisfechos, estado estructurado exacto, recursos completos equivalentes dentro del criterio revisado y divergencias explicadas. La decisión de cierre automatizado y la aceptación manual corresponden al mantenedor. [Infraestructura GUI](../../tests/gui/e2e/README.md) · [Precedente de control de capturas](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

### Límites, riesgos y dependencias

- **5F** recibe las evidencias de 5E tras su validación. Allí se hará la auditoría integrada y se ampliará `test-categorical-plot-theme.R` para recorrer los helpers extraídos en fase 5 y comprobar sus llamadas públicas. En 5E corresponde solo verificar las rutas afectadas y registrar los cambios de cobertura.
- **Fase 6:** F6-05 conserva la decisión sobre unificar estados iniciales. En 5E se prueba el estado existente, incluido el comportamiento al retirar la última selección. Los cambios terminológicos y de presentación de etiquetas, títulos o cifras quedan en fase 6. F6-06 trata notas de normalidad y F6-07 presentación de errores de distribuciones. Se mantiene la incidencia de media Normal `NaN`. F4E.4-06, F4-08, incidencias de jmvcore y fase 9 mantienen su seguimiento.
- **Riesgos principales:** pérdida de ceros o reordenación de factores al simplificar recuentos, coerción entre barras y los otros gráficos, ruptura de invalidación al conservar una imagen demasiado tiempo, cambios de precisión al compartir porcentajes, y divergencias de render por temas o etiquetas. El diagnóstico debe conservar la referencia y detenerse ante una regresión funcional o una decisión de comportamiento pendiente.
- **Secuencia:** plan aprobado → 5E.1 aprobada → 5E.2 ejecutada → revisión independiente y decisión sobre la compatibilidad de las pruebas → autorización de 5E.3 → decisión posterior del mantenedor. 5E.3 ya se ejecutó. La revisión técnica fue aprobada y 5E quedó cerrada por equivalencia automatizada. 5F se completó después mediante la estrategia híbrida y la fase 5 quedó cerrada técnicamente. La integración en `maintenance/1.0.1` requiere aceptación manual y autorización expresa. [Tareas](TASKS.md) · [Hoja de ruta](ROADMAP.md) · [Incidencias conocidas](KNOWN_ISSUES.md)

# Antecedente · recuperación de contexto y planificación de 5D.2 y 5D.3

Auditoría del 4 de diciembre de 2026. **5D.1 está publicada y verificada en R local. Se reprodujeron las 894 aserciones y el recuento histórico de 165 coincidencias. Ocho de las 25 capturas directas coinciden por un error del script y dejan pendiente parte de la comprobación localizada.** 5D.2 y 5D.3 están pendientes de ejecución. Este informe documenta la revisión y propone sus criterios de aceptación.

## Resultado posterior de 5D.2

El plan de este informe recibió aprobación independiente en `0afdc6e`. Se ejecutó 5D.2 y se archivó su evidencia reproducible. Las ocho capturas localizadas se corrigieron y las 18 secuencias defectuosas se sustituyeron por las 21 secuencias verificadas del guion específico. En R local e integrado se obtuvieron **165 coincidencias exactas** en cada runtime. De ellas, 164 alcanzan el resultado o rechazo de dominio previsto y una conserva la condición genérica histórica ante una media Normal `NaN`. Pasaron además los oráculos de las once familias y las suites completas conservaron las incidencias históricas. El checkpoint `e7caa28` fue aprobado en revisión independiente y el mantenedor autorizó 5D.3. [Resultados, incidencias y manifiesto de Dropbox](REPORT.md#5d2--auditoría-de-equivalencia-en-r)

## Resultado posterior de 5D.3

Tras la aprobación independiente de 5D.2 en `e7caa28`, se ejecutó 5D.3 en `task/5-refactoring`. La comparación en EN/ES/CA verificó **33 estados, 165 pares de imágenes y 135 gráficos completos exactos**. Se validaron las seis familias, las cinco salidas gráficas, los oráculos numéricos, el rechazo localizado y recuperación en la instancia abierta, y el guardado y reapertura de OMV sintético. La incidencia preexistente de media Normal `NaN` se conserva. El mantenedor aprobó esa revisión independiente y autorizó el cierre automatizado de 5D. Siguen pendientes la inspección visual humana y la aceptación manual. [Resultados, comandos y manifiesto de 5D.3](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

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
