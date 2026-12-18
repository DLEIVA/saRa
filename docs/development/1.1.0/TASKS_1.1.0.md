# Tareas de saRa 1.1.0

## F3-A.1 — cierre y obligaciones · 18 de diciembre de 2026

<!-- F3-A.1-R9-CLOSURE -->

F3-A.1: **PASS condicionado en R/Linux**, ratificado
expresamente por el mantenedor.

- I01–I10 y extensión N11 aceptados en el alcance evaluado.
- 21.145 controles superados sin duplicar reejecuciones.
- Cero fallos, errores o advertencias de test.
- Tres omisiones históricas de jmvcore 28.3 conciliadas.
- F3-A1-OBS-03 y OBS-04: MEDIUM, OPEN, bloqueantes de F3-C.
- F3-A1-OBS-05: seguimiento de recursos D125.
- F3-A.2 autorizada.
- Commit local autorizado; push no autorizado.
- Se mantienen todas las obligaciones de aceptación nativa.

[Acta de aceptación](F3_A1_ACCEPTANCE.md).


## Actualización · 18 de diciembre de 2026

| Lote | Estado |
|---|---|
| F3.0 | Expedientes de preparación y referencias cotejados con sus manifiestos |
| F3-A.1 | Autorizado sobre `e2d42d4`. PASS focal I01–I10. Revisión PENDING |
| F3-A.2 y posteriores | PENDING de autorización específica |

[Informe F3-A.1](../REPORT.md#f3-a1--medidas-globales-de-ajuste).

## Estado vigente · 17 de diciembre de 2026

| Lote | Estado técnico |
|---|---|
| F2-A0 | PASS de preparación |
| F2-A1 | PASS del piloto estructural Linux |
| F2-B | PASS-R |
| F2-C | PASS-R |
| F2-D | PASS-R |
| F2-E | 56/56 PASS-R |
| F2-F | PASS-R/Linux, ratificación 86/86 |
| F2-G | Cierre técnico aceptado; consolidación autorizada |

El mantenedor ratificó el cierre de F2 y autorizó
la consolidación Git el 17 de diciembre de 2026.

### Preparación de F3.0 prevista al cierre de F2

- Revisar los contratos de F1-C y F2.
- Precisar elegibilidad inferencial y márgenes.
- Definir referencias independientes y aceptación.
- Ratificar el alcance antes de implementar F3-A/B.

No iniciar implementación productiva de F3 sin
autorización específica.

### Transferencias pendientes

- F5: OBS-01, recuperación certificada de predicciones.
- F6/F8: persistencia, identidad, confirmación y Output.
- F6/F8: A6, D18, T38/T39/T54, D117 y traducciones.
- D120/T45: simple coding permanece bloqueado.
- D125: límites técnicos y cualificación definitiva.

Las tablas y estados históricos siguientes se
interpretan conforme a la actualización vigente.

[Acta F2](PHASE_F2_CLOSURE_1.1.0.md) ·
[Traspaso F3](F2_TO_F3_HANDOFF_1.1.0.md)

**Estado histórico del 15 de diciembre de 2026 — RC2.**

F2-B.1: componente R aceptado y consolidado localmente
en `0ca6d61`. 8233/8233 aserciones permanentes.

El mantenedor ratificó R1-R6 revisadas de F2-B.1-D
y autorizó F2-B.2 y F2-B.3 en R puro.

- F2-B.2: expansión, dependencias y jerarquía.
- F2-B.3: bloques y transiciones estructurales.
- Integración nativa: pendiente de cualificación.

[Cierre R y contrato vigente](PHASE_F2B1_R_CLOSURE_1.1.0.md).

**Estado histórico del 15 de diciembre de 2026 — F2-B.1-B.** El mantenedor ratificó
R1–R6 del expediente F2-B.1-A y autorizó exclusivamente F2-B.1-B.
Implementación estructural y pruebas R completadas localmente sobre
`f9e8a71`, con PASS focal y entrega para revisión. El encargo cubre
representación, esquema, validación e historial y prepara persistencia
tipada. F2-B.1-C requiere autorización propia. A-02, D-01 y D-02 en
runtime siguen abiertas.
[Informe](../REPORT.md#f2-b1-b--núcleo-estructural-en-r).

**Estado histórico del 14 de diciembre de 2026.** F2-A1.5 cerrada y ratificada
con P01–P18, 18/18 PASS. F2-B.1 queda pendiente de autorización específica
para el primer incremento y de fijar las garantías de identidad, API y
vigencia. Véase [cierre F2-A1](PHASE_F2A1_CLOSURE_1.1.0.md).

**Estado histórico del 12 de diciembre de 2026.** F1-C cerrada y publicada
en `feature/regression` (`b4fb46e`). F2-A0 ratificada. GIT-F2A0 se limita
a incorporación documental local, referencias reproducibles y expediente
de revisión. Sin autorización para preparar el índice, confirmar, publicar,
integrar ni iniciar F2-A1.

F0-A a F0-C cerradas. F0-D ratificada con condiciones. F0-E entregó este expediente. F0-R identificó cuatro incidencias documentales, corregidas en [F0-RF](PHASE_0_CLOSURE_1.1.0.md#revisión-y-corrección-documental). F1–F9 están planificadas. La autorización E10 y la de F0-RF se limitan a documentación. Registrar autorización específica y estado en [Estado](STATUS_1.1.0.md) antes de ejecutar la tarea correspondiente.

## F1-A. Viabilidad nativa temprana

**Cerrada en F1-A.5 con PASS técnico y manual en Linux.** El mantenedor autorizó el prototipo y su instalación aislada, y confirmó los seis casos. [Matriz e inventario](PHASE_F1A_CLOSURE_1.1.0.md). El alcance autorizado fue preparar un módulo mínimo con identidad de prueba y datos sintéticos en un árbol desechable fuera del checkout, a partir de la línea base verificada. Usar un perfil jamovi aislado y un JMO de prueba por plataforma cuando proceda. No instalar en el perfil habitual ni modificar los artefactos publicados. Registrar SHA base, huellas del prototipo y fixture, versiones, perfil, JMO, OMV y resultados por acción. Cualquier instalación requiere autorización específica.

**Precedentes de F0-D:** el jmv 2.7.7 incluido usa Array de Terms, TermLabel, transferencia de interacciones y selección de referencias con Variable/Level. jmvcore integrado 2.7.12 ofrece Output, set, setRowNums, setValues e isNotFilled. Estos precedentes prueban disponibilidad de piezas. La composición y el ciclo de vida de la propuesta se prueban mediante [casos F1-A](VALIDATION_1.1.0.md#prueba-nativa-f1-a).

**Entregable:** prototipo aislado, matriz de resultados y recomendación de representación de términos y de casos nuevos. Aceptación técnica si los casos reproducen los resultados esperados con APIs públicas. Registrar cualquier fallo con evidencia y probar una alternativa pública autorizada. Si afecta a un requisito aprobado, elevar la decisión de alcance al mantenedor. La aceptación manual corresponde al mantenedor. El prototipo no obliga a trasladar su código al módulo.

La matriz incluye obligatoriamente el [caso A6 con pesos activos](VALIDATION_1.1.0.md#pesos-activos-y-correspondencia-de-filas). Debe acreditar el comportamiento de `weightsSupport: 'none'`, la entrega sin replicación, el respeto a filtros y exclusiones, la correspondencia de resultados y Output por fila y la conservación del OLS sin ponderación. Si el entorno nativo no garantiza el contrato, documentar el bloqueo y las alternativas públicas antes de implementar una solución. F6 y F8 deben repetir A6 para aceptar el candidato.

## Traspaso de F1-B.0

El primer lote de implementación F1-B.1 requiere autorización propia.
Implementar funciones puras internas en `R/regression-design.R` para el
[contrato de muestra](ARCHITECTURE_1.1.0.md#contrato-f1-b) y pruebas de humo
focalizadas en `tests/testthat/test-regression-design.R`, con testthat
edición 3 según DESCRIPTION. Usar helpers internos en archivos `R/*.R`
como los existentes, sin añadir dependencias ni cambiar análisis activos.
El adaptador R6 de jamovi quedará en integración. Su entrada al núcleo deberá
suministrar el mapa original y el universo conocido de forma explícita.
Reservar el cotejo completo de B01–B24 con un adaptador de prueba
independiente para el lote de aceptación posterior. Quedan fuera QR,
fórmulas, expansión jerárquica, bases, predicción efectiva, YAML y GUI.

## F1-B.1–F1-B.5

F1-B.1 fue autorizada el 12 de diciembre de 2026 para `feature/regression`
sobre `ad4824d`. Implementación y pruebas focalizadas completadas en el
árbol local. [Contrato y evidencia](../REPORT.md#f1-b1--preparación-productiva-de-datos)

F1-B.2 fue autorizada tras la reproducción de las pruebas focalizadas por
el mantenedor. Aceptación local en R completada con 24/24 PASS.
F1-B.3 completó la revisión con PASS condicionado. El mantenedor autorizó
F1-B.4 para resolver MED-01 y MED-02. En F1-B.5 aceptó el PASS en R puro
y autorizó el cierre y la consolidación en `feature/regression`.
INFO-01, F1A-01 y F1A-02, y la cualificación nativa de mapeo, Output y
pesos quedan en F6/F8. F1A-03 y D17 siguen en el diseño posterior.
[Cierre](PHASE_F1B_CLOSURE_1.1.0.md)

## Traspaso de F1-C

F1-C.0 fue autorizada el 12 de diciembre de 2026 para especificación y diseño.
La entrega incluye [contrato productivo e interfaces](F1C_OLS_CONTRACT_1.1.0.md),
[matriz C01–C32](F1C_ACCEPTANCE_1.1.0.md) y
[ratificación D62–D65](F1C_RATIFICATION_1.1.0.md).

F1-C.1 fue autorizada el 12 de diciembre de 2026 tras ratificar D62–D65.
Motor en `R/regression-ols.R` y pruebas en `test-regression-ols.R`
entregados para revisión. R puro, 373/373 nuevas y 157/157 de F1-B.
[Evidencia](../REPORT.md#f1-c1--motor-ols-con-qr)

F1-C.2 fue autorizada el 12 de diciembre de 2026 sobre el candidato aceptado
de F1-C.1. Entrega identificabilidad, estimabilidad, evaluación de perfiles
y comparaciones geométricas D63/D65. Validación focalizada 132/132,
373/373 de F1-C.1 y 157/157 de F1-B. [Evidencia](../REPORT.md#f1-c2--estimabilidad-y-comparación-efectiva)
F1-C.3 fue autorizada el 12 de diciembre de 2026 para validar C01–C32,
D59, complementos y revisiones adicionales. Veredicto FAIL por pérdida
de mejora resoluble en D65 y discrepancia de ajuste QR/SVD por encima
del presupuesto en un caso limítrofe. F1-C.4 confirmó ambos FAIL y detectó
F1C4-02, crítico para la disponibilidad de magnitudes por componente.
[Resultados](../REPORT.md#f1-c3--aceptación-estadística-del-motor-ols)

## Plan de F1-C.5 y F1-C.6

| Lote | Alcance | Estado y requisito |
|---|---|---|
| F1-C.5a | D72 y D74 aplicables a OLS. Recuperar A1/A2 y proteger magnitudes no resueltas. | PASS focalizado aceptado por el mantenedor. |
| F1-C.5b | F1C4-03, propagación de F1C4-04 y validación estructural de F1C3-04 conforme a D72–D75. | PASS focalizado aceptado por el mantenedor. |
| F1-C.5c | F1C3-01, F1C4-01 y F1C4-05. Mejora geométrica resuelta en amplitud y anidamiento aproximado D66–D70. | PASS focalizado de 3984 aserciones en 51 grupos aceptado por el mantenedor. |
| F1-C.5d | D71, C01–C32, D59 y aceptación híbrida completa. | Autorizada y ejecutada. FAIL por disponibilidad en C17/C18/C28 y consultas nulas cerca del corte. D71 explica F1C3-02 y D59 pasa. Toda corrección productiva requiere autorización. |
| F1-C.5d-R | Recuperar disponibilidad ordinaria en C17, C18 y C28, y consultas nulas D71 con prueba exacta. | Autorizada y ejecutada. PASS focalizado. Se recuperaron los 40 incumplimientos objetivo y el complemento de C28. |
| F1-C.5d-RV | Revalidación exhaustiva del candidato corregido con C01–C32, D59, D71, complementos y adendas. | Autorizada y ejecutada tras la aceptación focal de F1-C.5d-R. PASS estadístico en dos corridas, 2142/2142 y 32/32. Revisada en 5e. |
| F1-C.5e | Auditar los márgenes locales, su propagación y su aptitud para los consumidores F3–F5. | Ejecutada con FAIL independiente sobre F1-C.5d-RV. Dos HIGH y tres MEDIUM. |
| F1-C.5f-A | Resolver solo F1C5E-01 y 02. | PASS focalizado aceptado por el mantenedor para los dos HIGH. |
| F1-C.5f-B | Solo F1C5E-03 a 05. | Candidato de la revalidación ratificada. |
| F1-C.5f-RV | Aceptación exhaustiva de B. | PASS ratificado por el mantenedor. |
| F1-C.5g | Auditoría independiente de B. | FAIL ratificado. F1C5G-01 fue el único bloqueo. |
| F1-C.5h | Solo F1C5G-01 y pruebas permanentes. | PASS focalizado ratificado. |
| F1-C.5h-RV | Revalidación exhaustiva del candidato final. | PASS ratificado. Dos corridas y 43 checkpoints completos. |
| F1-C.5i | Confirmación independiente focalizada. | PASS ratificado. INFO-01 aceptada y trasladada a seguimiento. |
| F1-C.6 | Cierre formal y documental autorizado. | PASS técnico definitivo. [Acta](PHASE_F1C_CLOSURE_1.1.0.md). Consolidada y publicada en `b4fb46e`. |

## Traspaso de F2-A0

El mantenedor ratificó el diseño y autorizó GIT-F2A0. Se entregan
[contrato](F2_BUILDER_CONTRACT_1.1.0.md), [cierre](PHASE_F2A0_CLOSURE_1.1.0.md),
[matriz y referencias](VALIDATION_1.1.0.md#referencias-de-f2-a0).
Revisar el expediente de incorporación local antes de autorizar operaciones Git.

La planificación previa denominaba F2-A a la representación y F2-B a
las matrices. `PLAN_TRASPASO.md` propone desglosarlas tras el piloto
en F2-B (representación, expansión y edición), F2-C (bases, muestra,
matrices y recursos) y F2-D (perfiles, máscaras y metadatos), seguidas
de F2-E (aceptación y no regresión), F2-F (auditoría y correcciones)
y F2-G (cierre). La numeración de esos lotes es una propuesta.
Cada ejecución requiere revisión y autorización propias.

## Cola de desarrollo

| Tarea y dependencia | Entregable y archivos previstos | Criterio y pruebas focalizadas |
|---|---|---|
| F1-B · Tras F1-A. Cerrada en F1-B.5 | Preparación de muestra e identidad de fila en `R/regression-design.R`. | 627/627 aserciones y 36/36 grupos en R, aceptados por el mantenedor. |
| F1-C · Cerrada técnicamente en F1-C.6 | Motor OLS, estimabilidad y comparación en R puro. | [Aceptación técnica](F1C_ACCEPTANCE_1.1.0.md#aceptación-final-de-f1-c6). Publicada en `b4fb46e`. |
| F2-A0 · Cerrada | Diseño de C2, D11–D25 y D76–D125. | PASS de preparación funcional y metodológica. 42 referencias parciales para 56 escenarios. |
| F2-A1 · Cerrada en F2-A1.5 | Piloto estructural Linux saraF2A1 0.0.2; P01–P18 ratificados, 18/18 PASS. | Viabilidad dentro del alcance experimental. A-02, D-01 y D-02 se trasladan a F2-B; no se acredita aún una API productiva ni la aceptación integrada. |
| F2-B.1-B · Consolidada localmente y ampliada en RC2 | Esquema v1, grafo solicitado en R, historial e IDs locales, códec candidato Array/Group. | PASS focal en R. Transporte, persistencia OMV y edición protegida pendientes. |
| F2-B.1-C · Transporte experimental evaluado; v2 nativo pendiente | Traspaso preparado para cualificar identidad, edición y vigencia en el alcance que ratifique el mantenedor. | A-02, D-01 y D-02 en runtime siguen abiertas. |
| Constructor · Tras F1-A/B/C, cualificación de F2-A1 y autorización | Representación, opciones, referencias, jerarquía, bases, matrices y perfiles en el núcleo de diseño. | Completar referencias pendientes antes del comportamiento correspondiente. Verificar edición, interacciones, intercepto opcional, parametrización, muestra y anidamiento por espacios. |
| Aceptación y cierre de F2 · Tras implementación | Matriz completa, comparación D18, no regresión F1-B/F1-C, auditoría y revisión de calendario. | T01–T56 con adaptador independiente. Distinguir resultados de R y validación nativa F6/F8. |
| F3-A · F2 | Ajuste, IC clásico, contribuciones y contrastes, `R/regression-fit.R` y pruebas del núcleo. | lm, ajustes reducidos explícitos, anova, confint, AIC/BIC. Comparar únicamente sobre filas y espacios compatibles. |
| F3-B · F3-A | HC0–HC4, contrastes robustos y [contrato de predicción C9](ARCHITECTURE_1.1.0.md#predicción-e-intervalos). | sandwich y cálculo independiente con diseños de referencia, leverage extremo y singularidad. Aproximaciones t y F identificadas. Verificar que la inferencia conserva la covarianza clásica, la varianza residual clásica y los df aplicables cuando se solicita HC. |
| F4-A · F2 | RESET, normalidad, BP y Koenker como procedimientos generales de homoscedasticidad, GQ como opción adicional y colinealidad, `R/regression-diagnostics.R`. | Oráculos por método, orden y corte explícitos. Verificar límites de muestra, grados de libertad y ajuste degenerado. Entregar la [documentación metodológica de F4](VALIDATION_1.1.0.md#documentación-metodológica-de-f4) para los contrastes de F4-A. |
| F4-B · F4-A | HMC histórico como opción adicional junto a GQ, evaluación de su variante, DW y ACF, `R/regression-simulation.R` y diagnósticos. | Oráculos de residuos y retardos, tamaño/potencia definidos en el protocolo, recuento bilateral, Holm y RNG. Entregar la [documentación metodológica de F4](VALIDATION_1.1.0.md#documentación-metodológica-de-f4) para los contrastes de F4-B, identificando HMC histórico y cualquier variante por separado. |
| F5-A · F2 | Influencia, selección y gráficos diagnósticos, `R/regression-diagnostics.R` y `R/regression-plots.R`. | stats, borrado explícito, umbrales, identidad, capas gráficas y DFBETAS extenso bajo demanda. |
| F5-B · F2 y F3-B | Predicciones C9, perfiles y gráficos, `R/regression-prediction.R` y `R/regression-plots.R`. | [Casos F5-B](VALIDATION_1.1.0.md#predicción-f5-b). Ambos intervalos clásicos frente a predict.lm e IC HC frente a cálculo independiente. Presentar juntos IC HC e intervalo individual clásico, verificar invariancia de estimaciones puntuales y límites individuales bajo HC0–HC4 e identificar los métodos en datos y rótulos para tablas, gráficos y variables guardadas. |
| F6-A · F1-A y contratos F2–F5 | Adaptador, YAML, manifiesto, eventos y cabecera generada. | Transiciones GUI, estados vacíos, inválidos y no estimables; no interferencia con jmv::linReg. |
| F6-B · F6-A y F5 | Output y catálogos EN/ES/CA. | Guardar predicciones y límites, residuos e influencia, invalidarlos y recalcular OMV. Verificar métodos en tablas, gráficos y etiquetas de columnas Output. Repetir A6 con el candidato como criterio obligatorio de aceptación de F6. Revisar catálogos y exportación. |
| F7-A · F6 | Correcciones del candidato y revisión de incidencias heredadas. | Pruebas focalizadas de los defectos reproducidos y equivalencia con 1.0.1. Cualquier mantenimiento funcional adicional sigue su propia autorización. |
| F8-A · F7 | Cualificación acumulada en runtimes local e integrado y JMO Linux/Windows, con los ejecutores existentes adaptados al candidato. | Matriz completa con A6 obligatorio en los JMO de Linux y Windows, evidencias por plataforma, intercambio OMV, exportación y aceptación manual registrada. |
| F9-A · F8 | Expediente y artefactos de publicación identificados por SHA. | Auditoría, aprobación expresa y operaciones Git/publicación autorizadas por separado. |

[Archivos y contratos](ARCHITECTURE_1.1.0.md) · [Plan y recursos](ROADMAP_1.1.0.md) · [Validación](VALIDATION_1.1.0.md)
