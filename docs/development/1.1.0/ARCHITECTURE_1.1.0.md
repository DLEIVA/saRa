# Arquitectura de saRa 1.1.0

## Actualización vigente · 15 de diciembre de 2026

Arquitectura revisada R1-R6: identidad semántica, transporte hexadecimal v2, edición declarativa y procedencia.

Véase el [cierre R de F2-B.1 y contrato revisado](PHASE_F2B1_R_CLOSURE_1.1.0.md).

Las decisiones tecnológicas revisadas allí documentadas
prevalecen sobre las formulaciones anteriores incompatibles.
Se conservan los requisitos metodológicos y las obligaciones
de aceptación no modificados expresamente.

Las secciones siguientes conservan la trazabilidad del
diseño anterior y deben interpretarse conforme a esta
actualización.

F0-D fue ratificada con **PASS condicionado**. El prototipo de [F1-A](PHASE_F1A_CLOSURE_1.1.0.md) acreditó la composición nativa y la persistencia en su alcance Linux. F2-A1 acredita la viabilidad del piloto estructural en Linux; la arquitectura productiva queda sujeta a las condiciones de transferencia del [cierre ratificado](PHASE_F2A1_CLOSURE_1.1.0.md). El núcleo recibe datos y especificaciones tipadas y devuelve resultados comprobables en R puro. El adaptador R6 integra las APIs públicas de jamovi. JavaScript gestiona la interacción y R valida todas las entradas, incluidas las restauradas de OMV.

## Contratos

| Componente | Entrada y salida |
|---|---|
| Preparación | Datos activos e IDs originales y requisito de columnas → muestra común, y, predictores tipados, índices y motivos de exclusión. Selección incompleta se distingue de datos inválidos. Un dominio inválido de transformación se trata antes de fijar la muestra, con política explícita y sin descartes por bloque. |
| Términos y bloques | Predictores, referencias y opciones → términos con ID estable y bloques ordenados. La especificación conserva el ID propio de la transformación, la covariable, el tipo y los parámetros solicitados. La base ajustada pertenece al estado derivado. Una interacción referencia IDs de componentes, incluida cualquier transformación. Cambiar etiquetas o idioma deja intacta la identidad. Reordenar bloques recalcula la acumulación y valida jerarquía. |
| Diseño | Muestra y términos → X por bloque, mapa término–columnas y parametrización. Conservar niveles, referencias, contrastes, grado, coeficientes ortogonales, nudos y fronteras. Usar símbolos mapeados y operaciones autorizadas con stats y splines. La fórmula mostrada describe el ajuste. Los textos del usuario se interpretan exclusivamente como datos. |
| Ajuste y estimabilidad | X, y y tolerancia → QR, pivotes, rango r, alias, coeficientes, ajustados, residuos, RSS y n−r. Usar resoluciones triangulares y comprobar contrastes y filas por su pertenencia al espacio fila. Un diseño singular puede producir ajustados únicos y coeficientes individuales no estimables. |
| Resultados y comparaciones | Ajuste → resultados clásicos, covarianza clásica, varianza residual clásica, covarianza HC solicitada y contrastes identificados por método y df. Proporcionar los grados de libertad aplicables a cada intervalo. Verificar identidad de filas y anidamiento por espacios, incluso si los términos son acumulativos. Mantener el ajuste cuando un diagnóstico o una covarianza resulte indefinido. |
| Diagnósticos y simulación | Ajuste, orden y opciones → estadísticos, p, df, pares, retardos efectivos y metadatos de réplicas. DW y ACF usan su propio índice de orden sin alterar la identidad de fila. HMC y DW se ejecutan a demanda con restauración del RNG incluso ante error. |
| Influencia | QR y residuos → métricas por fila y, cuando se pida, DFBETAS por coeficiente. Conservar disponibilidad individual; señalar casos cuyo borrado cambia el rango. Usar cálculo por coeficiente o lotes para salidas extensas. |
| Predicción y efectos | Bloque ajustado, inferencia y casos → estimaciones, intervalos y métodos por fila según el [contrato de predicción](#predicción-e-intervalos). Evaluar la especificación guardada y devolver estados de nivel nuevo, dato inválido, extrapolación o fila no estimable. Los perfiles modifican covariables y factores de una rejilla, sin reajustar el modelo. |
| Presentación, guardado e idioma | Resultados con IDs, códigos de estado y parámetros → tablas, gráficos, notas y columnas. Distinguir vacío, inválido y no estimable. Mantener celdas numéricas, notas localizadas y estados gráficos compactos. Validar limpieza y regeneración de resultados al cambiar datos u opciones. |

### Predicción e intervalos

Del bloque seleccionado, el componente recibe o recupera los coeficientes OLS y su representación estimable, la covarianza clásica V clásica, la covarianza V HC del método HC0–HC4 seleccionado cuando proceda, la estimación clásica de la varianza residual σ̂² y los grados de libertad aplicables a cada intervalo. La solicitud indica el nivel de confianza, el método de inferencia seleccionado y los intervalos solicitados. Todas las salidas puntuales usan los mismos coeficientes OLS sobre filas de diseño estimables.

| Intervalo | Varianza para la fila de diseño x₀ |
|---|---|
| IC clásico de la respuesta media | x₀′ V clásica x₀ |
| IC robusto de la respuesta media | x₀′ V HC x₀, con el método HC0–HC4 seleccionado |
| Intervalo de predicción individual clásico | x₀′ V clásica x₀ + σ̂², con referencia y grados de libertad clásicos aunque se solicite un IC HC de la media |

Cada intervalo usa su referencia y grados de libertad aprobados al nivel solicitado. El contrato permite presentar el IC HC de la media y el intervalo individual clásico en la misma salida. El intervalo individual conserva la identificación clásica y sus supuestos, incluida la homoscedasticidad.

## Contrato F1-B

- **Entrada.** Datos y roles explícitos para respuesta, covariables y factores.
  El llamador entrega la unión de las variables originales exigidas por los
  bloques efectivos, incluidas las dependencias automáticas. Aporta mapa de
  IDs originales únicos y no ausentes, máscara de actividad alineada y
  opcionalmente universo original, etiquetas y orden auxiliar. Validar
  tipos, roles, columnas, longitudes y alineación. Las etiquetas y
  `row.names` quedan fuera de la definición de identidad. Mantener los datos
  de entrada intactos y conservar una fila por observación, sin ponderar ni
  replicar.
- **Identificadores y factores.** Los IDs son números finitos o texto no
  vacío. La preparación y la expansión rechazan el texto marcado como
  `bytes` antes de cotejar identidades. Se conserva la equivalencia
  UTF-8/Latin-1 y se detectan duplicados según esa equivalencia. El núcleo
  admite factores base y factores ordenados base en los roles de entrada
  y en la expansión de vectores tipados. Las subclases se rechazan con un
  estado estructurado. Cualquier normalización necesaria para jamovi
  corresponde al adaptador.
- **Salida.** Estado estructurado, recuentos, máscaras, mapa, motivos múltiples,
  datos analíticos, candidatos, niveles declarados y observados y orden
  diagnóstico. Separar ausencia de observaciones, selección incompleta y
  error de contrato. Si el runtime omite filas y el universo falta, conservar
  explícitamente como desconocidos sus recuentos y posiciones inaccesibles.
  Cuando declara un universo completo, el adaptador debe acreditar su
  procedencia, completitud y alineación con el runtime en F6/F8 (INFO-01).
- **Muestras.** Original, activa, válida según respuesta y predictores,
  analítica como intersección de activa y válida, y potencialmente predecible
  como activa con predictores válidos. Numéricas finitas y factor con nivel
  presente. Una fila con Y ausente puede ser candidata. El dominio de
  transformaciones se valida en F2 para la muestra común y la estimabilidad
  efectiva se resuelve en fases posteriores.
- **Correspondencia.** Distinguir ID y posición original, posición runtime,
  posición analítica y etiqueta. El orden auxiliar conserva empates, ausencias
  y huecos sin modificar el ajuste. Los valores mapeados llevan sus IDs y, con
  universo conocido, la expansión deja ausencias fuera de destino. Un
  resumen excluyente acompaña los motivos múltiples. D61 fija la
  precedencia filtrada > predictor requerido no válido > transformación
  requerida no válida (reservada para F2) > respuesta no válida >
  observación válida. La tabla de muestra de Model Fit es opcional.
  Separar duplicidad conceptual y deficiencia de rango.

## Política numérica de F1-C

Entrada finita de diseño X, respuesta e IDs alineados. El motor conserva las
filas y el intercepto recibido. Aplicar QR revelador de rango con pivoteo,
con tolerancia interna `1e-7` ensayada en F1-C sin control de usuario. Normalizar cada
columna por máximo absoluto seguido de norma L2 del vector escalado, con
factores separados para evitar desbordamiento y factor uno para columnas
nulas. Conservar el centrado del diseño original. Evitar la inversión
directa de X′X y comprobar el rango de forma explícita.

Para el diseño normalizado X D⁻¹, derivar el espacio estimable del mismo
QR efectivo. Evaluar contrastes y filas L en coordenadas L D⁻¹ con norma
relativa segura y caso cero explícito. Usar SVD normalizada como oráculo
independiente. Recuperar coeficientes y covarianzas clásicas y robustas
con D⁻¹ y comprobar representabilidad al desescalar y al transformar
nuevos perfiles. Esta normalización interna es independiente de la
estandarización de coeficientes ofrecida por la interfaz.

Devolver rango, pivote, alias, identificabilidad individual, solución QR,
ajustados, residuos, RSS, grados de libertad n−r, varianza residual cuando
proceda, representación del espacio fila, diagnósticos e IDs. Conservar
ajuste y residuos válidos en deficiencia de rango. Distinguir solución
particular, parámetros identificables y disponibilidad de inferencia.
Con n = 0 indicar ausencia de ajuste. Con ajuste saturado conservar el
ajuste e indicar que la inferencia residual no está disponible. Con ajuste
perfecto y grados de libertad positivos, distinguir varianza residual cero
de ausencia de grados de libertad. Para bloques, comprobar respuesta,
filas, orden y anidamiento efectivo. Usar diferencia de rangos y expresar
explícitamente casos sin F o p por contraste o denominador degenerado.
[F1-C y su aceptación productiva](VALIDATION_1.1.0.md#aceptación-productiva-de-f1-c).
El [contrato F1-C](F1C_OLS_CONTRACT_1.1.0.md) documenta la interfaz
implementada de ajuste, la representación efectiva y el traspaso a F2–F5.
D62–D65 completan la política. F1-C.1 implementa D62 y D64. F1-C.2
entrega la evaluación D63 y las comparaciones efectivas de D65.
[Ratificación](F1C_RATIFICATION_1.1.0.md)

F1-C.5a añade certificación local tras el QR. Se comprueba la factorización
de las columnas retenidas y la resolución de efectos, coeficientes,
ajustados, residuos y energía residual. Cuando los soportes retenidos son
disjuntos, una proyección directa sobre esas mismas columnas recupera
cantidades afectadas mediante expansiones. D66–D75 delimitan la resolución, la comparación y el consumo. [Contrato de resolución](F1C_OLS_CONTRACT_1.1.0.md#11-resolución-por-componente-d72-y-d74)

F1-C.5b extiende las expansiones a los productos de proyección y
evaluación puntual. El diseño original determina los bloques que
pueden verse afectados por una pérdida. Las interfaces validan el
esquema por llamada antes de procesar un lote. F3–F5 conservan la
distinción entre estimabilidad, disponibilidad y representabilidad.
[Productos y estados](F1C_OLS_CONTRACT_1.1.0.md#12-productos-y-propagación-d72d75)

F1-C.5c conserva el diseño original retenido y la cota del proyector
en la base interna de comparación. Verifica la amplitud incremental y
expone la ganancia proyectada, la corrección geométrica y la diferencia
efectiva con recintos separados. F3 consulta por separado la
elegibilidad del numerador y la disponibilidad de varianza residual.
[Contrato de comparación](F1C_OLS_CONTRACT_1.1.0.md#9-comparación-efectiva-d65d70)

### Motor aceptado en F1-C.6

El ajuste conserva J y las filas efectivas del QR, los factores de escala
y las partes corregidas. La consulta proyecta en ese mismo espacio fila.
D75 valida la estructura al entrar en la consulta o comparación. Los
certificados diádicos y racionales son acotados. El motor puede acreditar
una ganancia aun cuando la pendiente o una RSS no estén disponibles.

La comparación conserva numeradores y divisores hasta resolver la celda
subnormal. Calcula la diferencia efectiva antes del redondeo de sus
sumandos. El adaptador debe distinguir resolución interna, disponibilidad
del valor y permisos técnicos. No sustituir ausencias por cero ni habilitar
jerarquía en anidamientos aproximados. F3 fija su precisión por procedimiento.
[Acta y transferencia](PHASE_F1C_CLOSURE_1.1.0.md#transferencia-a-f2f8)

## Contrato de diseño de F2

El [constructor](F2_BUILDER_CONTRACT_1.1.0.md) reconstruye los prefijos
desde las solicitudes. Conserva IDs, dependencias, procedencias y el mapa
posicional predictor–concepto–componente–columna. D125 exige comprobar el
coste antes de expandir o reservar. D118–D122 separan identidad algebraica,
dominio de las bases y nivel de referencia de la evaluación del rango.

F1-B aporta las filas provisionales y los motivos D61. F2 estabiliza una
única muestra para los ajustes (D123), reutiliza la parametrización y evalúa
candidatos por bloque (D124). F1-C recibe X finita, y e IDs alineados
y evalúa las filas de diseño en las mismas coordenadas. El adaptador
invalida el estado derivado al cambiar datos, filtro, orden, especificación
o referencia. Se conservan las [obligaciones de transferencia](PHASE_F1C_CLOSURE_1.1.0.md#transferencia-a-f2f8).

D114 exige separar especificación persistente y estado calculado.
P01–P18 y la representación experimental fueron ratificados; el piloto
cerró con 18/18 PASS. Las opciones técnicas productivas requieren fijar
identidad física, API y vigencia conforme al contrato F2.

## Archivos previstos

- `R/regression-design.R` para muestra, especificación y diseño. `R/regression-ols.R` contiene el ajuste QR, las escalas y la geometría efectiva. `R/regression-estimability.R` evalúa funciones lineales y `R/regression-compare.R` verifica la inclusión de espacios y el incremento de ajuste. F3 entrega la inferencia.
- `R/regression-diagnostics.R` y `R/regression-simulation.R` para diagnósticos, influencia numérica y simulación.
- `R/regression-prediction.R` y `R/regression-plots.R` para predicciones, efectos y gráficos.
- `R/linregression.b.R` para el adaptador y `R/linregression.h.R` para la cabecera generada. `jamovi/linregression.a.yaml`, `jamovi/linregression.r.yaml`, `jamovi/linregression.u.yaml` y `jamovi/js/linregression.js` para opciones, resultados, interfaz y eventos.
- Registro futuro en `jamovi/0000.yaml`, catálogos ES/CA existentes, pruebas `tests/testthat/test-regression-*.R` y extensión de `tests/gui/e2e/`.

## Contrato jamovi propuesto

Identidad **saRa::linRegression**, pendiente de implementación y compatibilidad. Registro propio en el manifiesto con título EN «Linear Regression». Propuesta de `jas: '1.2'`, `jrs: '1.1'`, `jus: '3.0'`, modo `tame` y `weightsSupport: 'none'`. El caso [A6](VALIDATION_1.1.0.md#pesos-activos-y-correspondencia-de-filas) debe demostrar en jamovi que los pesos activos preservan una fila por observación activa, las exclusiones de la muestra, la identidad de fila, el mapeo de Output y el estimando OLS sin ponderación. Si el entorno nativo impide garantizar el contrato, registrar el bloqueo y las alternativas públicas antes de implementar una solución.

| Opciones e IDs | Tipo y comportamiento inicial |
|---|---|
| `data`, `dep`, `covs`, `factors`, `caseId`, `orderBy` | Data, Variable o Variables. ID y orden opcionales. |
| `blocks`, `transforms`, `refLevels`, `intercept`, `hierarchy` | Efectos principales iniciales en el primer bloque según D95, respetando bloques personalizados. Transformaciones tipadas y referencias Variable/Level como propuesta. Intercepto y jerarquía activos. `Array<Terms>` es precedente para términos ordinarios. Probar representación de términos transformados con ID propio mediante opciones persistentes Array/Group y controles nativos. |
| `confidenceLevel`, `inference`, `hcMethod` | Número inicialmente 95 %, inferencia clásica, HC3 preseleccionado para modo robusto. Controles de comparaciones, estandarización y contribuciones. |
| `reps`, `seed`, `dwLags`, `dwHolm`, `varianceOrder`, `varianceSplit`, `gqOmit`, `gqAlternative`, `hmcReps`, `hmcSeed` | Réplicas DW 5.000, semilla 123456, cinco retardos, Holm inicialmente desactivado como propuesta. Orden de GQ/HMC por ajustados como propuesta, corte 50 %, parámetros GQ propios y simulaciones HMC inicialmente 5.000. Cada prueba y gráfico cuenta con selección independiente. |
| `influenceMode`, umbrales C6 | Todos, destacados o por umbrales. |
| `predictionModel`, `predictionSource`, `newCases`, `predictionGrid`, `predictionTable`, `predictionPlot`, `predictionIntervals` | Bloque seleccionado, propuesta inicial último bloque. Filas, casos nuevos o rejilla; IC medio, intervalo individual o ambos. Probar editor tabular Array/Group. Alternativas públicas si falla la tabla dinámica incluyen filas en formato largo caso–variable–valor o entrada tabular tipada y validada. |
| `savePrediction`, `saveMeanLimits`, `saveIndividualLimits`, `saveResiduals`, `saveInfluence` | Output inicialmente desmarcadas, con claves estables para límites y métricas. |

El adaptador habilita opciones de simulación, orden, HC, gráfico y salida según la selección activa y conserva preferencias al desactivar controles. Las tablas e imágenes usan visibilidad y `clearWith` coherentes con las dependencias de datos, modelo y método.

| Resultados | IDs propuestos de elementos y columnas |
|---|---|
| Datos y resumen | `dataSummary` con `nActive, nUsed, nMissing, nNonFinite`. `modelFit` con `block, n, rank, r, r2, r2Adj, rmse, aic, bic, f, df1, df2, p`. `modelComparisons` con `fromBlock, toBlock, deltaR2, partialF, df1, df2, p`. |
| Por bloque | `models` como Array de Group con `formula`, `coefficients` con `term, coefficient, estimate, se, t, df, p, ciLower, ciUpper, betaStd, status` y `termTests` con `term, method, statistic, df1, df2, p, partialR2, semiPartialR2, status`. |
| Diagnóstico | `specification, normality, heteroskedasticity` con identificador de prueba, estadístico, df, p y estado. `autocorrelation` con `lag, pairs, dw, residualCorrelation, p, pHolm`. `collinearity` con `term, df, vif, gvif, gvifAdjusted, tolerance`. Imágenes `residualFitted, scaleLocation, normalQQ, residualACF`. |
| Influencia | `influence` con `row, caseId, leverage, cook, residual, standardized, studentized, dffits, maxAbsDfbetas, status`. `dfbetas` con `row, caseId, coefficient, value, status` e imagen `influencePlot`. |
| Predicción | `predictions` con `case, source, estimate, meanLower, meanUpper, individualLower, individualUpper, meanMethod, status`. Imágenes `predictionPlot, effectPlots`. Salidas Output con los IDs de las opciones de guardado y claves distintas para cada límite. |

Usar `setRowNums` con posiciones originales obtenidas del mapa explícito y verificado y `setValues` para las columnas. Los casos manuales y rejillas sin una fila de destino se muestran en tabla y gráfico. Identificar explícitamente la predicción puntual OLS, el IC de la media clásico o el HC concreto y el intervalo individual clásico en tablas, gráficos y etiquetas de las variables guardadas mediante Output, con claves estables. Las opciones se guardan en OMV y se reconstruye el ajuste al recalcular. Usar `ggtheme`, `addFootnote`, contexto nativo con `self`, `.` y `jmvcore::format`. Conservar texto fuente EN y PO ES/CA, sin traducir valores ni rótulos del usuario.

## Recuperación histórica

| Origen | Destino y adaptación | Prueba futura |
|---|---|---|
| `c94720b:R/regression-diagnostics.R` y `tests/testthat/test-audit-statistics.R` | ACF, patrones de residuos, influencia y restauración RNG. RESET, BP, GQ, HMC y DW sirven de referencia cuando coinciden las definiciones. | Oráculos por método, exclusiones, alias, casos degenerados y RNG. |
| `18a1434:R/regression-diagnostics.R`, `R/linreg.b.R`, `jamovi/i18n/{catalog.pot,es.po,ca.po}` | Geometrías, textos y pautas de presentación hacia YAML, callbacks propios y catálogos vigentes. El acceso privado a recursos y el transporte del idioma desde el padre quedan descartados. | Datos y capas, escala Cook, mensajes EN/ES/CA, catálogos, dibujo y OMV. |
| `7a19230:R/utils.R`, `R/normality-plot-messages.R`, `R/plot-message-width.R`, `tests/gui/e2e/`, `scripts/5f/`, `scripts/9/` | Normalidad compartida, mensajes, patrones de paleta y validación híbrida. | Comparación con 1.0.1, controles nativos y OMV. |

Véanse [hallazgos de F0-B](PHASE_0_CLOSURE_1.1.0.md#evidencia-histórica-de-f0-b), [guía i18n](../I18N_GUIDELINES.md) y [decisiones pendientes](DECISIONS_1.1.0.md).

## Condiciones tecnológicas ratificadas · 14 de diciembre de 2026

- Separar ID conceptual persistente de identidad física de columna. El
  nombre es una etiqueta, el rol una restricción. Solo mantener el enlace
  automático si se acredita continuidad física; ante identidad distinta o
  incierta conservar la referencia pendiente, bloquear el cálculo afectado
  y exigir revinculación explícita. A-02 permanece alta y obligatoria en F2-B.
- Priorizar API nativas y documentadas de jamovi. Documentar mecanismo,
  versiones, persistencia, confirmación y recuperación antes de implementar
  edición. El override protobuf experimental no se autoriza para producción.
  Cualquier alternativa no pública requiere justificación y aprobación propia.
- Mantener opciones tipadas, esquema versionado, migración, rechazo de
  versiones desconocidas, validación R, confirmación única, recuperación,
  IDs no reutilizables, dependencias, procedencias y bloques vacíos.
- Vincular cada vista previa al estado de partida. Invalidarla ante cambios
  de operandos, destino, parámetros, datos, filtros, muestra u otras opciones
  que alteren sus consecuencias. Exigir nueva vista y revalidación R antes
  de confirmar una propuesta obsoleta. Rechazo o cancelación conserva el
  estado confirmado.
- Mantener D-04/D125 para F2-C/D/E; E-01/E-02 se implementarán en F6 y
  verificarán en F8 (EN/ES/CA, entidad, causa, consecuencias y recuperación).
  Conservar A6, D18, T01–T56 y no regresión F1-B/F1-C.

Estas condiciones no autorizan iniciar F2-B.1 ni sustituyen D11–D125.
[Cierre y expediente](PHASE_F2A1_CLOSURE_1.1.0.md).
