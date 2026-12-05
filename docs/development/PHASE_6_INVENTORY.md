# Fase 6 · Inventario aprobado

Fuente verificada en `8f6ac573`, con árbol funcional `b2cc623`. ChatGPT Módulo saRa aprobó el inventario de `940dec6` y el mantenedor confirmó estos criterios. El mantenedor autorizó 6A después del cierre condicionado de fase 5.

- En inglés se mantienen **Somers’ d** y **Theil’s U**, con posesivo. Los calificadores de dirección y las traducciones siguen la convención del idioma.
- La capitalización se decide por idioma y contexto: títulos de resultados y secciones, controles y columnas. Conservar nombres propios, siglas y etiquetas de usuario.
- Las reglas numéricas quedan aprobadas. Priorizar el formato nativo de jamovi y preservar cifras pequeñas, distinción entre límites del IC y confianza efectiva, sin alterar los valores.
- En los estados iniciales se muestran sólo resultados pertinentes. Las distribuciones conservan sus salidas iniciales cuando los parámetros son válidos. La numeración F6-01–04 organiza el alcance de la hoja de ruta, que los recogía en un solo bloque. F6-05–07 conservan sus identificadores y alcance. Los estados de partida se han inventariado mediante los valores por defecto, esquemas, guardas de R y evidencias existentes. La visibilidad exacta del cliente en los estados que carecen de captura queda por confirmar en el lote correspondiente.

## Localización y propuesta por hallazgo

| Hallazgo | Archivos, funciones e identificadores | Estado actual y propuesta |
| --- | --- | --- |
| F6-01 · Capitalización y nomenclatura | `jamovi/*.a.yaml`, `*.r.yaml`, `*.u.yaml`, `jamovi/i18n/{es,ca}.po`; `bivcat.a.yaml` (`lambdaGKab`, `lambdaGKba`, `lambdaGKsym`, `tauGKab`, `tauGKba`, `theilab`, `theilba`, `theilsym`); `bivord.a.yaml` (`gammaGK`, `dSommerR/C/S`); `bivnum.r.yaml` (`asocind`, título de Spearman); `numsummary/ordsummary/bivmix.a.yaml` (`box` y `geomsd` donde aplica); `discvars.a.yaml` (`distros/negbinom`) y `.saraDistribution()` en `R/distribution-plots.R`. | «Variable descriptives», «Median confidence intervals» y «Box plot» aparecen en contextos distintos. Clasificar primero cada texto como título de resultado/sección, control o columna. Aplicar title case en títulos EN y sentence case en controles/columnas; mantener mayúsculas propias de ES/CA y los nombres literales de datos. Alinear términos sin renombrar IDs ni claves de almacenamiento. |
| F6-02 · Claridad de etiquetas y descripciones | `jamovi/umw.a.yaml` (`fstat`), `jamovi/umw.r.yaml` (`name[fstat]`, `stat[fstat]`), `.saraMWEffects()` y el despacho de resultados en `R/utils.R`; `h1/h3` de `numsummary`, `ordsummary` y `bivmix`, y cálculo de SP50/SP80 en `R/numeric-statistics.R`; `bivnum.a/r.yaml` (`spearmanR`, `spearmanR2`); `jamovi/wilcoxt.a.yaml` (`pairs`). | «f statistic» carece de contexto; aclarar el estadístico de Mann–Whitney preservando el símbolo f y su definición. Expandir SP50/SP80 como asimetrías percentílicas centrales al 50 % y 80 % en la descripción; conservar siglas y cuantiles tipo 7. Alinear Spearman con ρ para la correlación y confirmar la etiqueta de su cuadrado por separado. En `pairs`, sustituir «a separate t-test is performed» por «A paired Wilcoxon signed-rank test is performed for each pair». |
| F6-03 · Formato de mediana e IC | `jamovi/umw.r.yaml` (`cisMed`), `jamovi/wilcoxt.r.yaml` (`cisMedps`); `R/umw.b.R` y `R/wilcoxt.b.R` (`.saraSetWilcoxonDetails()`, `.saraSetWilcoxonPlot()`); `.saraMedianIntervals()`, `.saraMedianConfidenceHeading()`, `.saraMedianPlotData()`, `.saraMedianPlotLabel()` y `.saraMedianPlot()` en `R/utils.R`. | Celdas numéricas, títulos de confianza efectiva y leyendas se construyen por rutas distintas. Fijar una regla de presentación compartida según el contexto, conservando las celdas/datos numéricos y el cálculo exacto o bootstrap. Ver ejemplos y límites abajo. |
| F6-04 · Mensajes de resultados no disponibles | `R/numsummary.b.R` (`.lorenz()`, opción `lorenz`, grupo `plots`), `.saraLorenzPlot()` y helpers de Gini/Lorenz en `R/inequality.R`; `.saraWriteRankResult()` en `R/utils.R`, y esquemas de columnas de las tablas afectadas. | Lorenz distingue valores negativos, ausencia de observaciones y suma no positiva. Conservar motivo localizado y salto de línea explícito al mostrarlo con el encabezado. Inventariar NaN, NA, vacíos e infinitos por origen antes de decidir texto visible. Procurar una nota localizada al resultado indefinido y conservar el valor interno y los motivos diferenciados. |
| F6-05 · Arranque uniforme | Los doce `jamovi/*.r.yaml` y las rutas `.init()`/`.run()` de `R/*.b.R`; matriz detallada abajo. | Los predicados dependen de opciones, selección y guardas dispares. Proponer un encabezado inicial común y mostrar después sólo salidas activas pertinentes. Mantener el comportamiento de selección y los identificadores. Incluir la retirada de una variable de `bivord`, observada en EN/ES/CA al revisar 5B. |
| F6-06 · Notas de normalidad | `R/testnorm.b.R` (`.run()`, `.initPlots()`, `normtests`, `plots`, `kstest`); `jamovi/testnorm.r.yaml`; otras notas de distribución normal en `numsummary`/ `bivmix` cuando estén activas. | La nota «Normal parameters are estimated from these data; this p-value is uncorrected. Use the Lilliefors test for corrected inference.» se añade en la ruta KS para cada fila, también después de un error. Proponer mostrarla si hay un p-valor KS calculado; conservar notas de diagnóstico cuando no hay resultado válido. Verificar retirada y recuperación de filas. |
| F6-07 · Errores de distribuciones | `R/contvars.b.R` y `R/discvars.b.R` (`.run()`, callbacks `.contppdf()`/`.ppmf()` y demás); `.saraDistribution()` y `.saraDistributionPlot()`; `jamovi/{contvars,discvars}.r.yaml`; catálogos ES/CA. | Ejemplos «Scale, rate and degrees of freedom must be positive» y «Uniform minimum must be smaller than maximum». Proponer título y mensaje traducidos visibles sin huecos residuales ni recursos obsoletos. Conservar códigos de rechazo, límites, precisión y parámetros guardados. La condición histórica de media Normal NaN requiere decisión explícita antes de cambiar su comportamiento. |

## Terminología comparada aprobada

Las celdas usan **actual → propuesta** donde se plantean cambios. Los términos sin flecha se conservan. Se muestran variantes representativas; la misma regla se aplicaría a direcciones, controles y resultados relacionados.

| Contexto | EN | ES | CA |
| --- | --- | --- | --- |
| Gamma ordinal | Goodman-Kruskal's γ → Goodman–Kruskal γ | γ de Goodman-Kruskal → γ de Goodman–Kruskal | γ de Goodman-Kruskal → γ de Goodman–Kruskal |
| Somers, filas | Somers’ d (rows) | d de Somers (filas) | d de Somers (files) |
| Theil, simétrico | Theil's index (symmetric) / Theil's U (symmetric) → Theil’s U (symmetric) | Índice de Theil (simétrico) / U de Theil (simétrica) → U de Theil (simétrica) | Índex de Theil (simètric) / U de Theil (simètrica) → U de Theil (simètrica) |
| Spearman, resultado | Spearman's r → Spearman's ρ | r de Spearman → ρ de Spearman | r de Spearman → ρ de Spearman |
| Box plot, control | Box plot | Diagrama de caja | Diagrama de caixa |
| Box plot, título de grupo si corresponde | Box plot → Box Plot | Diagrama de caja | Diagrama de caixa |
| Familia discreta | Negative binomial | Binomial negativa | Binomial negativa |
| Dispersión geométrica | Geometric standard deviation | Desviación típica geométrica → Desviación estándar geométrica | Desviació típica geomètrica → Desviació estàndard geomètrica |
| Cabecera de resultados | Variable descriptives → Variable Descriptives | Estadísticos descriptivos de las variables | Estadístics descriptius de les variables |
| Siglas | SP50 / SP80 | SP50 / SP80 | SP50 / SP80 |
| Términos ya acordados | odds / Lollipop | odds / Lollipop | odds / Lollipop |

## Reglas numéricas aprobadas

Para 1.0.1, las reglas siguientes se aplican a la presentación textual donde el resultado admita un rótulo independiente. En las celdas numéricas rige el formato nativo de jamovi. Se mantiene la precisión y el tipo de la celda para exportación y OMV. [Decisión F6-03](DECISIONS.md#f6-03--formato-numérico-nativo-en-101)

- Aplicar el formato sólo a los textos y celdas destinados a mediana, límites del IC de mediana o nivel de confianza efectivo, según el contexto aprobado. Los estimadores, extremos, ejes, datos de gráficos, p-valores y OMV conservan su precisión. Usar el formato nativo de presentación donde exista una opción equivalente. Evitar redondear al calcular o al guardar.
- Mostrar hasta dos decimales en el formato ordinario y retirar los ceros fraccionarios finales y el separador sobrante. Ejemplos EN: `2.00 → 2`, `2.50 → 2.5`, `2.346 → 2.35`. Probar los puntos medios con la regla de redondeo nativa aprobada. Aplicar separador coherente con el idioma del resultado, por ejemplo `2,5` en ES/CA si ésa es la convención del runtime.
- Mostrar cero exacto como `0`, incluido cero con signo. Si un valor finito distinto de cero se mostraría como cero, usar notación científica con hasta dos decimales en la mantisa y conservar el signo, por ejemplo `0.00034 → 3.4 × 10⁻⁴`. Si dos límites distintos se vieran iguales o un nivel inferior a 100 % se mostrara como 100 %, usar el formato nativo de mayor precisión para esa cifra, verificando que se distinguen. Usar el formateador nativo cuando permita aplicar estas reglas sin perder la distinción entre cifras.
- Diferenciar ausencia, resultado indefinido e infinito. Proponer conservar el marcador nativo de ausente, una nota localizada para el NaN con causa conocida y `∞`/signo para valores no acotados donde el motor ya los representa como tales. Validar valores extremos, negativos, IC unilateral/no acotado y confianza no disponible. Mantener el espacio reservado por el motor para notas y el salto de línea explícito de Lorenz.

## F6-08 — Adaptación de los mensajes gráficos al ancho

El mensaje inferior de probabilidad fuera de la ventana representada se corta por el margen izquierdo en los cinco gráficos de t(1) en ES. El recorte se observa en los PNG archivados de referencia y candidato, y en el candidato acumulado. Adaptar los mensajes gráficos al ancho útil con saltos de línea en límites de palabras y reservar altura para que cada línea quede dentro del gráfico. Conservar el texto localizado, sus valores interpolados y la precisión.

Validar EN, ES y CA en los PNG completos y en jamovi, al ancho habitual y en una vista más estrecha. Incluir la ventana finita de t(1) y los demás mensajes gráficos afectados. Comprobar que todas las líneas se leen completas, que no se superponen con ejes o panel y que la probabilidad mostrada y los resultados calculados se conservan. [Evidencia de 5D](GUI_VALIDATION.md#resultado-final-comunicado-por-el-mantenedor)

## Estados iniciales de los doce análisis

En cada fila, el archivo base corresponde a `jamovi/<archivo>.a.yaml`, `.r.yaml` y `R/<archivo>.b.R`. «Habilitado» describe el predicado de esquema o la ruta de inicialización, no acredita pintura de un resultado vacío en jamovi.

| Análisis / archivo | Estado actual según esquema y fuente | Presentación propuesta |
| --- | --- | --- |
| `numSummary` / numsummary | `vars` vacío, `freq` y varios descriptivos activos; `.initIndicesTableNum()` prepara `indicesnum` y `frequencies` depende de selección. | Encabezado; al seleccionar, sólo frecuencias, descriptivos y gráficos activos aplicables. |
| `ordSummary` / ordsummary | `vars` vacío; `freq` y descriptivos activos; `.initIndicesTableOrd()` distingue ruta numérica; `indicesord` se habilita por estadísticas. | Encabezado; al seleccionar, resultados ordinales o numéricos aplicables al tipo admitido, preservando niveles. |
| `catSummary` / catsummary | `vars` vacío, `freq` activo e imágenes por variable. 5E.3 observó Descriptives inicial vacío y cero recursos con estadísticas activadas. | Encabezado inicial y al retirar última selección; tras seleccionar, salidas activas con notas sólo pertinentes. |
| `bivnum` / bivnum | `xvar/yvar` vacíos; `asocind` habilitado por correlaciones por defecto. `.run()` retorna sin ambos. | Encabezado con selección vacía o parcial; asociación y dispersión activas cuando existan ambos. |
| `bivcat` / bivcat | `rows/cols` vacíos. `.setTableVisibility()` oculta `freqs/asocind/errorind` sin ambas variables. | Conservar encabezado en vacío/parcial y mostrar salidas activas al completar la selección. |
| `bivord` / bivord | `freqs/desc` sin predicado de selección; `asocind` depende de índices activos. `.run()` retorna si falta una variable. | Encabezado vacío/parcial, tabla e índices pertinentes con ambos ordinales y gráficos sólo si activos. |
| `bivmix` / bivmix | `vars/groupBy` vacíos. `indicesnum/esindices/plots` y las guardas necesitan ambas selecciones. | Encabezado, conservar dependencia y distinguir grupos vacíos cuando la selección ya es válida. |
| `testnorm` / testnorm | `vars` vacío, KS y Shapiro activos; `.run()` borra filas y sólo rellena por variable y grupo. | Encabezado, pruebas y gráficos sólo tras selección aplicable. Notas según F6-06. |
| `umw` / umw | `vars/group` vacíos; `mwutest` se habilita por opción. `.run()` retorna sin selección y limpia notas de dirección según el caso. | Encabezado hasta variable y grupo; aplicar las validaciones de dos niveles y mostrar sólo resultados activos. |
| `wilcoxT` / wilcoxt | `pairs` vacío; `wilcoxttest` depende de opciones; inicialización/reconstrucción lo oculta si no hay pares completos. | Encabezado con pares vacíos/incompletos, salidas de pares completos al agregarlos. Preservar retención de opciones. |
| `contvars` / contvars | `cdistros=norm`; `ContInfoTab` y tablas de densidad/cuantil habilitadas por defecto con parámetros válidos. | Encabezado seguido de esas salidas pertinentes con parámetros válidos; ante rechazo, F6-07. |
| `discvars` / discvars | `distros=binom`; `InfoTab` y tablas de masa/cuantil activas por defecto, con convención de recuento en `.run()`. | Encabezado y salidas válidas por defecto; conservar la nota de convención si aplica. Ante rechazo, F6-07. |

Para cada fila comprobar inicio, selección parcial donde exista, selección/parámetros válidos, retirada o rechazo y recuperación. En F6-05–07 guardar una copia OMV representativa y reabrirla para comparar opciones, títulos y resultados pertinentes. F4E.4-06, desplazamiento F4-08 y las incidencias de jmvcore siguen su propio alcance.

## Reutilización de la infraestructura 5F

| Reutilizar | Adaptación propuesta |
| --- | --- |
| `ejecutar_5F.sh` y `scripts/5f/run.py` | Reusar la arquitectura de checkpoints, integridad, logs y resumen en una futura adaptación autorizada con SHA y escenarios de fase 6. Preservar los valores fijados de la auditoría histórica de 5F. |
| `scripts/5f/capture.R`, `compare.R` y los fixtures y oráculos R archivados de 5D/5E | Conservar comparaciones estrictas de números y contratos. Para texto y visibilidad, cotejar un listado de deltas aprobados por idioma e ID. Los casos con parámetros inválidos, empate y reapertura se reutilizan sin recrear matrices completas. |
| `tests/testthat/test-categorical-plot-theme.R` y herramientas GUI | Mantener cobertura estática y controles negativos. Para F6-03 usar pruebas focalizadas de medianas/IC y traducción, y para F6-05–07 el selector y los escenarios de estados de resultados. Reutilizar carga OMV y capturas ya archivadas. |
| Preparación nativa, catálogos y suites de ambos runtimes | Ejecutar desde Linux con el entorno existente. Comparar catálogo semántico por idioma y los cambios esperados; preservar las firmas históricas. Codex prepara el diff y los oráculos y diagnostica discrepancias a partir del resumen y los logs de Dropbox. |

Inventario y criterios revisados y aprobados. [Lotes y autorización vigente](NEXT_TASK_REVIEW.md#fase-6--terminología-y-presentación).
