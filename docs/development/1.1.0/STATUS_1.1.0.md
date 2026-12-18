# Estado de saRa 1.1.0

## Estado vigente — F3-A.1 · 18 de diciembre de 2026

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


## Estado vigente · 18 de diciembre de 2026

F3-A.1, medidas globales de ajuste, tiene PASS focal I01–I10 en
R/Linux. Base `e2d42d456ab5f674b7dc72c90d123245166d6684`, entrega
local y revisión pendiente.
[Informe](../REPORT.md#f3-a1--medidas-globales-de-ajuste).

## Estado vigente · 17 de diciembre de 2026

**F2 · Cerrada y ratificada. PASS-R/Linux definitivo.**

Candidato productivo: `0f8ab5caaa91aafd85da5cbc50e037a3c85d8bd1`.

F2-E registra 56/56 escenarios PASS-R y 4915/4915
controles contractuales. F2-F aporta 17/17 baterías
independientes y 24083/24083 controles.

Revalidación permanente: 52/52 archivos,
722 casos y 12452/12452 aserciones, sin fallos,
errores, advertencias ni omisiones.

Ratificación F2-F.7: 86/86 controles PASS.

No se han confirmado nuevos defectos HIGH o MEDIUM
en la auditoría independiente.

F2-G completa el cierre técnico y el traspaso a F3.
El mantenedor acepta formalmente F2 y autoriza
el commit documental y el push de feature/regression.

OBS-01: disponibilidad numérica de predicción,
seguimiento propuesto en F5.

D125: PASS técnico provisional. Los umbrales
productivos y la cualificación nativa permanecen
pendientes.

Se conservan A6, A-02, D18, D-01/D-02/D-04,
D117, D120, E-01/E-02, C-I01/C-I02 y las
obligaciones F6/F8.

F3 requiere autorización propia.

[Acta F2](PHASE_F2_CLOSURE_1.1.0.md) ·
[Auditoría F2-F](PHASE_F2F_AUDIT_RATIFICATION_1.1.0.md) ·
[Traspaso F3](F2_TO_F3_HANDOFF_1.1.0.md)

## Estado histórico · 15 de diciembre de 2026 — RC2

**F2-B.1 · PASS técnico productivo del componente R.**

Commit local `0ca6d6135c0bca79a846196edda4a1325e4b3b57`
en `feature/regression`.

8233/8233 aserciones permanentes, en 184 grupos.
Dos corridas aisladas y una productiva: 24699 PASS.

Ratificadas las decisiones revisadas de F2-B.1-D.
Autorizadas F2-B.2 y F2-B.3 en R puro.

La cualificación nativa continúa pendiente.
A-02, D-01, D-02, C-I01 y C-I02 permanecen abiertas
en su alcance nativo. A6 es obligatorio en F6/F8.

[Cierre R y contrato vigente](PHASE_F2B1_R_CLOSURE_1.1.0.md).

## Estado histórico · 15 de diciembre de 2026 — F2-B.1-B

**F2-B.1-B · PASS técnico focal en R.** El mantenedor ratificó R1–R6 y
autorizó exclusivamente el primer incremento estructural. El árbol
local de `feature/regression` sobre `f9e8a71` incorpora esquema v1,
grafo solicitado, identificadores locales e historial y el códec del
sobre tipado en R. Cada una de las dos corridas pasó 202 aserciones
del núcleo y 6427 de F1-B/F1-C.

El transporte de opciones, la persistencia OMV, la confirmación
protegida y la aceptación manual siguen pendientes. A-02, D-01 y
D-02 en runtime siguen abiertas. Se conservan D-04, E-01/E-02,
T01–T56, A6, D18 y las obligaciones F6/F8. El traspaso de F2-B.1-C
está documentado para una autorización posterior.
[Evidencia](../REPORT.md#f2-b1-b--núcleo-estructural-en-r).

## Estado histórico · 14 de diciembre de 2026

**F2-A1.5 · PASS y cierre tecnológico ratificado.** El piloto estructural
saraF2A1 0.0.2 supera P01–P18 (18/18) en Linux. P15 acredita el borrado
físico de X, la conservación de las demás columnas y de la especificación,
y la invalidación nativa del análisis. B-05 queda resuelta. La base
productiva no se modifica con el piloto.

F2-B.1 queda pendiente de autorización expresa y de concretar el diseño
productivo de identidad física, API de edición y vigencia de vistas.
A-02 permanece abierta, alta y obligatoria en F2-B. Se conservan D-01,
D-02, D-04, E-01, E-02 y las obligaciones de validación F2-E/F6/F8.
Hay 54/56 referencias preparatorias estructurales, matemáticas o parciales;
T38/T45 requieren completar sus referencias. No son 54 escenarios de
aceptación productiva superados.

[Cierre F2-A1](PHASE_F2A1_CLOSURE_1.1.0.md) ·
[Contrato](F2_BUILDER_CONTRACT_1.1.0.md)

## Estado histórico · 12 de diciembre de 2026

**F2-A0 · PASS de preparación funcional y metodológica.** El mantenedor
ratificó D76–D125. GIT-F2A0 incorpora localmente el contrato, la matriz
T01–T56 y las referencias reproducibles. Pendientes de revisión y
autorización para consolidar y publicar estos cambios.

F1-C está definitivamente cerrada en R puro, consolidada y publicada en
`feature/regression`. HEAD, seguimiento y remoto coinciden en
`b4fb46ed95996f8f6bbd42851b57d78360a58c07`. El [acta anterior](PHASE_F1C_CLOSURE_1.1.0.md)
documenta el candidato sobre `4f1983c` y la aceptación de INFO-01 de 5i.
Se conservan el código y las diez suites del commit publicado.

Hay 42/42 referencias parciales verificadas para 56 escenarios (75 %).
Siguen pendientes la viabilidad tecnológica, la implementación de F2,
la aceptación T01–T56 y la validación integrada en jamovi. F2-A1 dispone
de inventario preliminar. El piloto no se ha ejecutado ni autorizado.
P01–P18 y la representación persistente propuesta requieren ratificación
específica.

[Cierre F2-A0](PHASE_F2A0_CLOSURE_1.1.0.md) ·
[Contrato](F2_BUILDER_CONTRACT_1.1.0.md) ·
[Informe](../REPORT.md#git-f2a0--preparación-del-constructor)

## Historial hasta F1-C.5h

Los estados y autorizaciones siguientes corresponden a cada entrega en su fecha.

**11 de diciembre de 2026.** Rama `feature/regression`, línea base funcional
`7a19230cc6533e07d1911bd227f31f29b16dbe9a` y base de F1-A
`77c3dbe445464a7a40e3aaefdccfd993659b6cc5`. Fase 0 cerrada documentalmente.
**F1-A cerrada con PASS técnico y manual en Linux**, 6/6 en cada recorrido.
El mantenedor autorizó la preparación, la instalación aislada y la validación
del prototipo, y confirmó la aceptación manual. El cierre F1-A.5 reúne el
inventario, las incidencias y la evidencia. [Cierre de F1-A](PHASE_F1A_CLOSURE_1.1.0.md)

F1-B.0 consolida D11–D60 sobre `f29038a8715e051ec94a4cbf6c009dd254ce77a8`.
D61 fue ratificada y está incorporada al contrato de arquitectura.

**12 de diciembre de 2026.** El mantenedor autorizó F1-B.1 sobre
`ad4824ddd381c469352d5c66457298685433ed85` en `feature/regression`.
Implementación local y pruebas focalizadas completas (138 PASS en 7 pruebas).
El mantenedor reprodujo el resultado de F1-B.1 y autorizó F1-B.2 sobre el
mismo candidato en el árbol de trabajo. F1-B.2 obtuvo 24/24 PASS, 434
aserciones de escenarios, 36 complementarias y 138 focalizadas. F1-B
siguió abierta para revisión independiente. F1-B.3 emitió PASS condicionado
por MED-01 y MED-02. El mantenedor autorizó corregir ambos en F1-B.4.
El candidato corregido obtuvo A01–A09 9/9, B01–B24 24/24 y 627
aserciones de testthat PASS en 36 grupos. El mantenedor aceptó el
resultado en R puro y autorizó el cierre formal de F1-B y su
consolidación en `feature/regression`. INFO-01, F1A-01 y F1A-02
quedan en F6/F8. F1A-03 y D17 quedan en el diseño posterior.
[Cierre F1-B](PHASE_F1B_CLOSURE_1.1.0.md)

**12 de diciembre de 2026 · F1-C.0 entregada.** El mantenedor autorizó
especificación y diseño sobre `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
El contrato, la matriz C01–C32 y el sondeo focalizado quedan para revisión.
[Contrato](F1C_OLS_CONTRACT_1.1.0.md)

**12 de diciembre de 2026 · F1-C.1 implementada y verificada.** El
mantenedor ratificó las propuestas de F1-C.0 como D62–D65 y autorizó el
ajuste OLS en R puro sobre la misma base, con las modificaciones
documentales de F1-C.0 en el árbol. El motor y la comprobación de F1-B
pasaron 373/373 y 157/157 aserciones focalizadas, respectivamente.
[Ratificación](F1C_RATIFICATION_1.1.0.md) · [Informe](../REPORT.md#f1-c1--motor-ols-con-qr)

**12 de diciembre de 2026 · F1-C.2 implementada y verificada.** El
mantenedor aceptó F1-C.0 y F1-C.1 y autorizó F1-C.2 sobre el mismo HEAD.
La evaluación D63 y la comparación D65 pasan 132/132 aserciones
focalizadas. Los filtros de no regresión pasan 373/373 para el motor
OLS y 157/157 para F1-B.
[Informe](../REPORT.md#f1-c2--estimabilidad-y-comparación-efectiva)

**12 de diciembre de 2026 · F1-C.3 ejecutada, veredicto FAIL.**
F1-C.0–F1-C.2 fueron revisadas por el mantenedor, que autorizó F1-C.3
sobre el candidato local identificado. C01–C32, D59 y los tres filtros
de no regresión pasan. Se conservan un incumplimiento del presupuesto
QR/SVD en el barrido limítrofe y la pérdida de una mejora geométrica
positiva en D65. El motor y las pruebas aceptadas se conservan con sus
huellas. F1-C sigue abierta.
[Informe](../REPORT.md#f1-c3--aceptación-estadística-del-motor-ols)

**12 de diciembre de 2026 · F1-C.4 auditada y F1-C.5a entregada.** La
auditoría independiente mantuvo el FAIL y clasificó F1C4-02 como
crítico. El mantenedor ratificó D66–D75 y autorizó F1-C.5a. La
corrección recupera A1 y A2, y bloquea selectivamente magnitudes
sin resolución acreditada. Pasaron 1613 aserciones nuevas y 662
históricas, sin cambios de expectativas. El mantenedor aceptó el PASS
focalizado de F1-C.5a. [Informe
F1-C.5a](../REPORT.md#f1-c5a--resolución-numérica-por-componente)

**12 de diciembre de 2026 · F1-C.5b entregada para revisión.** Se
compensaron los residuos de producto en la evaluación, se propagaron
pérdidas del diseño original y se validaron las estructuras internas.
Pasaron 2275 aserciones previas y 252 nuevas. Los cambios siguen
locales en `feature/regression`. F1-C.5c requiere autorización
específica. [Informe F1-C.5b](../REPORT.md#f1-c5b--productos-y-estados-numéricos)

**12 de diciembre de 2026 · F1-C.5c entregada con PASS focalizado.**
El mantenedor aceptó F1-C.5b y autorizó este lote. En el árbol local
basado en `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b` se recuperaron las
139 ganancias de 0,5 de ambos barridos, se certificaron los ceros
espurios de la auditoría y se separaron la ganancia y la diferencia
efectiva de RSS en el anidamiento aproximado. Pasaron 2527 aserciones
históricas y 1457 nuevas. F1-C sigue abierta y F1-C.5d requiere
autorización expresa.
[Informe](../REPORT.md#f1-c5c--resolución-de-comparaciones-entre-modelos)

**12 de diciembre de 2026 · F1-C.5d ejecutada, veredicto FAIL.**
El mantenedor aceptó F1-C.5c y autorizó la revalidación exhaustiva del
mismo candidato. D71 valida la geometría propia de F1C3-02 y D59 pasa
96/96 y 66/66. C01–C32 dan 29/32 escenarios aprobados. C17, C18 y C28
concentran 34 incumplimientos por pérdida de disponibilidad. Seis
consultas estimables de valor cero del barrido de corte quedan además
sin resultado puntual. Las dos corridas deterministas coinciden byte a
byte y las seis suites focalizadas pasan 3984/3984. El candidato conserva
sus huellas y F1-C sigue abierta. Se recomienda resolver la disponibilidad
ordinaria y repetir la aceptación antes de autorizar F1-C.5e.
[Informe](../REPORT.md#f1-c5d--revalidación-estadística-exhaustiva)

**12 de diciembre de 2026 · F1-C.5d-R entregada con PASS focalizado.**
Se recuperaron los 34 incumplimientos de C17, C18 y C28 y las seis
consultas estimables nulas de D71. C28 conserva disponibilidad del cero
incremental con varianza residual 16,8. Pasaron 3984/3984 aserciones
históricas, 331/331 nuevas, 420/420 del subconjunto de aceptación y
226/226 controles de recintos. F1-C.5d conserva su veredicto histórico,
F1-C sigue abierta y F1-C.5d-RV requiere autorización expresa.
[Informe](../REPORT.md#f1-c5d-r--certificación-de-ceros-en-diseños-ordinarios)

**12 de diciembre de 2026 · F1-C.5d-RV ejecutada con PASS estadístico.**
Tras aceptar el PASS focalizado de F1-C.5d-R, el mantenedor autorizó
la revalidación exhaustiva. Las dos corridas del candidato sobre
`4f1983c` coinciden en los 55 archivos. Pasan 32/32 escenarios y
2142/2142 aserciones ratificadas, con 2139/2142 bajo el criterio
histórico. Se confirman las 40 recuperaciones, 226/226 controles de
recintos y 4315/4315 aserciones permanentes. F1-C sigue abierta.
Quedan pendientes la revisión del mantenedor y la autorización
específica de F1-C.5e.
[Informe](../REPORT.md#f1-c5d-rv--aceptación-exhaustiva-del-candidato-corregido)

**12 de diciembre de 2026 · PASS exclusivo de F1-C.5f-A.** La auditoría
independiente F1-C.5e obtuvo FAIL sobre el candidato local de F1-C.5d-RV.
El mantenedor autorizó únicamente F1C5E-01 y 02. La corrección sobre
`4f1983c` resuelve los 25 predicados HIGH y conserva las 40 recuperaciones
de RV. Pasan 4315 aserciones históricas y 1143 nuevas. Persisten los nueve
incumplimientos de F1C5E-03 a 05. F1-C sigue abierta y el candidato
permanece sin consolidar. Pendiente de revisión expresa antes de otro lote.
[Informe](../REPORT.md#f1-c5f-a--certificación-de-proyecciones-y-ceros-ordinarios)

**12 de diciembre de 2026 · PASS exclusivo de F1-C.5f-B.** El mantenedor
aceptó A para los dos HIGH y autorizó solo F1C5E-03 a 05. Se verificaron
las 352 huellas de A sobre `4f1983c` y se reprodujeron los nueve fallos.
El candidato local resuelve los nueve y conserva los 982 aciertos previos.
Pasan 5458 aserciones históricas y 631 nuevas. F1-C sigue abierta.
Pendiente de revisión expresa del mantenedor. Sin consolidar ni iniciar
F1-C.5f-RV, F1-C.5g, F1-C.6 o F2.
[Informe](../REPORT.md#f1-c5f-b--representación-residual-respuestas-subnormales-y-qr)

**12 de diciembre de 2026 · PASS exclusivo de F1-C.5h.** El mantenedor
ratificó F1-C.5f-RV y el hallazgo HIGH de F1-C.5g. Autorizó solo
F1C5G-01 y sus pruebas. Los siete casos se reprodujeron sobre B.
Seis publican ahora la celda correcta y uno queda protegido en QR.
Se conservan los recintos y la resolución geométrica. El candidato local
sigue sin consolidar sobre `4f1983c`. F1-C sigue abierta y pendiente de
revisión. Sin iniciar F1-C.5h-RV, F1-C.5i, F1-C.6 ni F2.
[Informe](../REPORT.md#f1-c5h--representación-subnormal-en-comparaciones)

## Revalidación y cierre

El PASS de 5h-RV conserva 2139/2142 literales y 2142/2142 ratificadas,
6427/6427 aserciones permanentes y 991/991 predicados de 5e. Las dos
corridas coinciden en los 162 archivos. El PASS de 5i confirma los siete
testigos y las dos protecciones QR adicionales. La revisión final registra
una INFO aceptada y ningún otro hallazgo pendiente. F1-C.6 verificó las
huellas y la documentación sin repetir la estadística.

## Retomar desde otra sesión

1. Leer [instrucciones](../../../AGENTS.md), el [cierre F0](PHASE_0_CLOSURE_1.1.0.md)
   y el [cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md). Verificar rama, referencias,
   HEAD y árbol frente al traspaso.
2. Consultar [especificación](SPECIFICATION_1.1.0.md), [decisiones](DECISIONS_1.1.0.md),
   [arquitectura](ARCHITECTURE_1.1.0.md) y [plan](ROADMAP_1.1.0.md).
3. Consultar el [acta de F1-C](PHASE_F1C_CLOSURE_1.1.0.md) y el
   [cierre F2-A0](PHASE_F2A0_CLOSURE_1.1.0.md). Comparar el árbol
   con el inventario externo `GIT-F2A0-20261212-b4fb46e` y el código
   y las pruebas con `b4fb46e`.
4. Consultar [Tareas](TASKS_1.1.0.md#traspaso-de-f2-a0). La consolidación
   Git de F2-A0, su publicación y cualquier lote posterior necesitan
   autorización expresa por operación. Revisar la fecha al cerrar F2.

[Expediente cerrado de 1.0.1](../PHASE_10_CLOSURE.md)
