# Validación de saRa 1.1.0

Pruebas planificadas para F1–F9. F0-E se limita a verificar documentación. Usar versiones registradas de R, paquetes, jamovi, Flatpak y JMO, sin inferir equivalencias entre sus números. Aplicar el [protocolo temporal e híbrido](../VALIDATION.md) y guardar evidencia en Dropbox fuera del checkout. Mantener SHA, huellas, escenarios, versiones y logs por unidad, con reanudación tras verificar checkpoints. Codex ejecuta pruebas focalizadas autorizadas; el mantenedor ejecuta las tandas amplias y realiza la aceptación manual.

## Prueba nativa F1-A

El prototipo Linux superó los seis casos automatizados y los seis manuales.
El [cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md) registra el alcance e identifica
F1A-01 y F1A-02 para seguimiento obligatorio en F6 y F8. En el candidato, comprobar el
sello y las columnas al alternar W con confianza fija, y revisar el editor
reabierto antes de F9.

| Caso sintético | Acción y resultado esperado |
|---|---|
| A1 · Constructor | En dos o más bloques, añadir X, X² y una transformación adicional de X; incluir una interacción de un término transformado con factor y cambiar referencia. Reordenar y editar bloques. Verificar opciones, identidad de términos, fórmula y referencia tras reapertura. |
| A2 · Casos nuevos | Introducir dos perfiles con valores distintos y editar uno. Verificar que se mantienen tipos, valores e identidad al guardar y reabrir el OMV y que el recálculo refleja la edición. |
| A3 · Mapeo Output | Usar filas identificables con filtro activo, predictores perdidos, respuesta ausente y etiquetas duplicadas o ausentes. Guardar predicción y cuatro límites mediante Output. Cotejar cada fila con un oráculo explícito. Filas activas predecibles con respuesta ausente reciben predicción; filas filtradas o no predecibles permanecen vacías en la salida. |
| A4 · Invalidación | Cambiar filtro, referencia, bloque y nivel de confianza. Desactivar y reactivar las salidas. Comprobar regeneración, ausencia de valores obsoletos y duplicados y correspondencia con filas originales. |
| A5 · Persistencia e independencia | Reabrir en perfil aislado y distinguir restauración visual de recálculo. Comparar opciones, tablas y columnas. Ejecutar jmv::linReg en el mismo documento y cotejar controles y resultados con el precedente sin prototipo. |
| A6 · Pesos activos | Ejecutar el [contraste de filas y OLS con pesos activos](#pesos-activos-y-correspondencia-de-filas) con `weightsSupport: 'none'`. Caso obligatorio en F1-A, F6 y F8. |

Registrar PASS, FAIL o PENDING por caso con evidencia; la disponibilidad de un método público o la lectura de un manifiesto no acredita un caso GUI. Los fallos de editor, guardado o reapertura deben quedar resueltos mediante una representación pública o remitidos al mantenedor con una alternativa documentada.

### Pesos activos y correspondencia de filas

En jamovi, usar datos sintéticos con identificadores de fila inequívocos, filtro activo, predictores perdidos o no finitos y alguna respuesta ausente. Con el prototipo declarado como `weightsSupport: 'none'`, ejecutar primero con pesos desactivados y después con pesos enteros positivos no uniformes, incluidos valores mayores que uno. Elegir pesos y datos que permitan detectar un cambio del ajuste por replicación o ponderación.

1. Registrar el comportamiento observado de `weightsSupport: 'none'` al activar los pesos, incluidos avisos o restricciones de jamovi. Contar e identificar las filas en la entrada del análisis antes de las exclusiones propias. Cotejarlas con las filas activas del fixture y verificar una sola entrega por fila original y la ausencia de filas filtradas.
2. Cotejar las exclusiones del ajuste con una máscara independiente y los coeficientes y ajustados con un OLS sin pesos sobre esas mismas filas. Activar los pesos debe preservar las filas utilizadas y el estimando. Registrar cualquier cambio, aunque el entorno carezca de aviso.
3. Cotejar los resultados por fila y las columnas Output con el oráculo de A3. Las filas filtradas o no predecibles quedan vacías. Las filas activas predecibles con respuesta ausente reciben predicción. Verificar que la alineación con las filas originales se conserva al activar y desactivar los pesos.

Si el entorno nativo impide completar el caso o garantizar el contrato, registrar el bloqueo, la evidencia y las alternativas con APIs públicas. Elevar la decisión al mantenedor antes de implementar una solución. La regresión ponderada queda fuera del alcance.

## Aceptación productiva de F1-B

Conectar B01–B24 del expediente mediante un adaptador de prueba independiente.
Contrastar los IDs esperados en orden, máscaras, recuentos, motivos múltiples,
precedencia del resumen excluyente, niveles declarados y observados, mapeo
por ID con centinelas, orden auxiliar, empates, inmutabilidad y repetibilidad.
B23 exige mapa original explícito. Cubrir también entradas malformadas,
universo original desconocido, posiciones de runtime filtradas, IDs ausentes
o duplicados, longitudes erróneas y predictores requeridos ausentes. Distinguir
ausencia de observaciones de error de contrato. B14 comprueba la preparación
sin ponderar en R. La validación nativa del mapeo, Output y pesos se realiza en
F6/F8. [Contrato de muestra](ARCHITECTURE_1.1.0.md#contrato-f1-b).

## Aceptación productiva de F1-C

Repetir C01–C32 con oráculo SVD normalizado independiente y los experimentos
D59 como regresiones. Contrastar rango, ajuste, residuos, RSS, grados de
libertad, estimabilidad de contrastes y perfiles, e identificabilidad.
Incluir n = 0, p = 0, n ≤ r, columnas nulas, respuesta constante, ajuste
perfecto, extremos, permutación, reescalado y parametrizaciones equivalentes.
Exigir invariancia lejos del umbral y documentar discrepancias próximas al
umbral, con casos explícitos de desacuerdo QR/SVD. Verificar covarianza clásica
y el contrato de transformación para HC0–HC4 de F3. Verificar anidamiento,
misma respuesta e IDs y estados degenerados al comparar bloques. Mantener
separados el intervalo robusto de la media y el individual clásico en F5.
[Política D51–D60](ARCHITECTURE_1.1.0.md#política-numérica-de-f1-c).

## Evidencia experimental del 11 de diciembre de 2026

Fuente externa `saRa_expediente_20261211/EVIDENCIAS_Y_CRITERIOS.md`, con
contratos, fixtures, scripts y CSV. Se verificaron los 15 archivos declarados
en `SHA256SUMS`, cuyo SHA-256 es
`4ccf63151526d6db4f2815305a884b4ded3223cc697010f15cab923172e208ee`.
F1-B.0 revisó archivos y resultados existentes. Las pruebas sobre componentes
productivos quedan pendientes de sus respectivos lotes.

- **F1-B.** Dos ejecuciones locales comunicadas generaron los mismos 24
  juegos de datos. Los recuentos impresos son expectativas literales, sin
  contraste ejecutado con una implementación productiva.
- **F1-C.** El registro histórico conserva v1 16/32 PASS y v2 32/32 PASS.
  v2 excluyó la función ejecutable de la comparación de serialización. El
  patrón es compatible con cambios internos por JIT y la causa queda abierta.
  Hubo 27 comparaciones QR/SVD obligatorias. C13 y cuatro casos de política
  quedaron excluidos de esa comparación. C11, C12, C29 y C30 registraron
  SKIP de rango y ajuste QR. C29 obtuvo rangos SVD/QR 1/3 y diferencia
  máxima de ajustados 5,38245460032. Algunos checks de detalle carecen de
  una función específica. v2 conserva SVD sin normalizar y un piso absoluto
  en estimabilidad, que se deberán actualizar según D51–D60.
- **Escalado.** Exponentes 0, 3, 6, 9, 12 y 15. QR con y sin normalización
  y SVD normalizada conservaron rango 3, gl 5 y RSS 3,525. Máximos errores
  de QR y SVD normalizada de 2,66 × 10⁻¹⁵ y 6,44 × 10⁻¹⁵. Con exponentes
  6–15, SVD sin normalizar obtuvo rango 1, gl 7, RSS 16,25 y error 2,225.
  Este fixture es distinto de C29.
- **Estimabilidad.** En los mismos exponentes, 66/66 aserciones. Rango 2,
  gl 6, RSS 13,8214285714 y predicción compatible 5,82142857143. Máximos
  errores de ajustados y predicción de 1,78 × 10⁻¹⁵ y 3,55 × 10⁻¹⁵.
  El contraste combinado fue estimable. Los coeficientes individuales y
  el perfil incompatible quedaron fuera del espacio estimable.

## Matriz de pruebas focalizadas

| Fase | Casos y referencias |
|---|---|
| F1–F2 | OLS simple y múltiple frente a lm, máscara independiente para filas, QR y rango. Alias y reducción de rango, intercepto opcional y degeneración. Factores ordinales, referencias, jerarquía, interacciones superiores, polinomios, splines y acumulación. model.matrix, poly, ns y bs sobre una muestra ya fijada. |
| F3 | summary.lm, confint, anova, AIC/BIC y modelos reducidos explícitos. Contrastes, contribuciones, reglas de estandarización y convenio sin intercepto. HC0–HC4 frente a sandwich y cálculo directo. |
| F4 | stats, nortest, lmtest y car cuando coincida la definición. RESET, niveles de corte y orden, HMC histórico y evaluación separada de variante, GVIF y modelos degenerados. DW con estadísticos reproducibles y recuento explícito de colas, límite de retardos, Holm, huecos, filtros y restauración RNG con y sin estado previo y ante error. Diseñar simulaciones de tamaño y potencia con modelos nulos y alternativas, incertidumbre Monte Carlo y criterios aprobados antes de ejecutarlas. Revisar la [documentación metodológica](#documentación-metodológica-de-f4) de F4-A y F4-B. |
| F5 | rstandard, rstudent, hatvalues, cooks.distance, dffits y dfbetas, más borrado explícito. Umbrales, tabla extensa bajo demanda y capas. Aplicar los [casos de predicción F5-B](#predicción-f5-b). |
| F6 | Repetir los contratos nativos de F1-A sobre el candidato, incluido A6 obligatorio. Añadir residuos e influencia, EN/ES/CA con catálogos compilados, leyendas y notas, estados inválidos, cambio de tipo de medida, filtros y exportación HTML/PDF. Verificar en jamovi los métodos de predicción en tablas, gráficos y etiquetas de las variables Output según F5-B. |

### Documentación metodológica de F4

Para aceptar F4-A y F4-B, revisar la documentación de cada contraste frente al método aprobado y su oráculo. Debe especificar hipótesis nula y alternativa, definición del estadístico, distribución de referencia o procedimiento de simulación, supuestos de aplicación, parámetros configurables, restricciones muestrales, casos degenerados, interpretación de resultados, limitaciones metodológicas y referencias estadísticas utilizadas. En diagnósticos descriptivos, indicar qué elementos de contraste carecen de aplicación.

Breusch–Pagan y Koenker son los procedimientos generales. Goldfeld–Quandt y Harrison–McCabe son opciones adicionales. Identificar el HMC histórico y documentar por separado cualquier calibración alternativa evaluada.

### Predicción F5-B

1. Cotejar ambos intervalos clásicos con `predict.lm` (`interval = "confidence"` y `interval = "prediction"`) para filas existentes, casos nuevos y rejillas. Incluir respuesta ausente, factores, interacciones y bases entrenadas. Comprobar los estados de extrapolación, nivel nuevo, alias y ajuste degenerado.
2. Solicitar simultáneamente el IC HC de la media y el intervalo individual clásico sobre el mismo bloque, filas y nivel de confianza. Cotejar cada IC HC con una forma cuadrática independiente. Alternar entre HC0, HC1, HC2, HC3 y HC4 y verificar que las estimaciones puntuales y ambos límites individuales clásicos conservan los valores del caso clásico.
3. Comprobar que los resultados de F5-B identifican la estimación puntual OLS, el método del IC medio y el intervalo individual clásico. Cotejar esa identificación en los datos y rótulos destinados a tablas, gráficos y variables guardadas. En F6 verificar las tablas y gráficos renderizados y las etiquetas de las columnas Output, también al cambiar el método HC.

## Cualificación integral de release

Ejecutar pruebas R en entorno local e integrado y JMO nativo por plataforma. Comparar contra 1.0.1 en opciones, resultados, UI, filtros, pesos y reapertura de sus OMV. Verificar convivencia con jmv::linReg. Cubrir intercambio OMV Linux↔Windows, incluidos datos, opciones, referencias, bloques, nuevas filas de predicción introducidas en el análisis, columnas, resultados y recálculo. Contrastar bibliotecas nativas, catálogos y huellas de artefactos. Preservar criterios y skips históricos estrechos y distinguir fallos conocidos de regresiones. El mantenedor acepta manualmente GUI, exportación y OMV y aprueba publicación por separado.

F8 exige repetir A6 sobre el candidato en los JMO nativos de Linux y Windows, con evidencia de entrada, exclusiones, OLS y Output por plataforma.

## Riesgos y condiciones de aceptación

| Riesgo trasladado de F0-D | Fase que obtiene evidencia |
|---|---|
| Composición de editor, términos transformados, casos nuevos, referencias y OMV. | F1-A A1–A2 y A5, repetidos en F6 y F8. |
| Correspondencia por fila, invalidación, pesos activos y columnas obsoletas. | F1-A A3–A6. Repetir A6 obligatoriamente en F6 y F8. |
| Alias, dominios y cambios de espacio entre bloques. | F1–F3 y F5. Oráculos y estados explícitos antes de validar tablas. |
| Métodos de simulación y coste de tablas/DFBETAS. | F4/F5. Contrastar reproducibilidad, medir coste en fixtures de tamaños documentados y revisar estados indefinidos. |
| Caché de notas, formato numérico, desplazamiento y automatización Windows. | F6–F8. Probar transiciones y exportación con APIs públicas. El recorrido Windows integra las limitaciones registradas del automatizador y requiere evidencia nativa. |

[Incidencias de 1.0.1](../KNOWN_ISSUES.md) · [Automatizador Windows](../WINDOWS_AUTOMATIZADOR.md) · [Cualificación previa](../RELEASE_VALIDATION.md)
