# Development status — handoff, 2026-12-07

## F3 · cierre técnico condicionado en R/Linux

`F3_CLOSED_R_LINUX_CONDITIONAL` para M4 congelado en `feature/regression`
sobre `07a3b00c93241579b704f97f7a18d9808fb9d1e3`. El mantenedor
ratificó F3-E-R01–R06 sin observaciones. Los 80 criterios conservan
7 PASS_R, 70 PASS_R_CONDITIONAL y 3 PASS_R_ACCEPTED_LIMITATION.

El expediente definitivo `F3-E-CLOSURE-20261220-001106` conserva las 16
obligaciones y las seis limitaciones LOW. Se completó la integración
documental y se registró el cierre en sara-log. El commit firmado
y el push siguen pendientes de autorización.
La aceptación nativa y la cualificación multiplataforma siguen pendientes.
Véase el [informe de cierre](REPORT.md#f3--cierre-técnico-ratificado-en-rlinux).
Las secciones siguientes conservan el estado registrado en cada hito.

## Candidato M4 de F3-C.2-E · 19 de diciembre de 2026

`E_M4_CANDIDATE_PASS` en R/Linux para el árbol de trabajo de
`feature/regression` sobre `07a3b00c93241579b704f97f7a18d9808fb9d1e3`.
El candidato incorpora los cambios locales ratificados de M3.

El expediente registra 17.978 aserciones focales, 12.452 históricas y
7.289 controles dirigidos y de conciliación. Se verificaron 1.395
recuperaciones y 21 reparaciones de certificados, sin pérdidas de
resultados acreditados en las baterías comparadas.

OBS-03 y OBS-04 cuentan con evidencia favorable para M4 en R/Linux.
Quedan pendientes la revisión independiente, la ratificación del
mantenedor y la aceptación nativa correspondiente. El expediente se
identifica en el [informe técnico](REPORT.md#f3-c2-e--candidato-m4).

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

[Acta de aceptación](1.1.0/F3_A1_ACCEPTANCE.md).


## Estado vigente · 18 de diciembre de 2026

F3-A.1 queda como candidato local sobre `e2d42d456ab5f674b7dc72c90d123245166d6684`
en `feature/regression`. I01–I10 superan la aceptación focal en R/Linux.
La revisión del candidato y la autorización del siguiente incremento quedan
pendientes. [Informe](REPORT.md#f3-a1--medidas-globales-de-ajuste).

## Estado vigente · 17 de diciembre de 2026

F2: PASS técnico R/Linux.
F2-F: auditoría independiente ratificada técnicamente.
F2-G: cierre aceptado formalmente por el mantenedor.
Commit documental y push autorizados.

Las obligaciones de aceptación nativa permanecen.
Al cerrar F2, la implementación de F3, la publicación y el cambio
de versión requerían autorización separada.

[Estado de saRa 1.1.0](1.1.0/STATUS_1.1.0.md).

## Cierre R03-D y R03-E · 17 de diciembre de 2026

R03-D superó la auditoría técnica en R/Linux sobre `0f8ab5c`. Se verificó la identidad del candidato con las 12.452 aserciones de R1 y los 144/144 controles experimentales de G1. Se revisaron la prioridad ordinaria, D65 y las comprobaciones del presupuesto de R02 y C.3. Las estimaciones de recursos son provisionales y el pico real de memoria queda pendiente de medición.

R03-E registró T50 como `PASS-R`, con 46/46 controles y métricas idénticas. F2-E alcanza 56/56 escenarios y 4.915 controles registrados. F2-F queda pendiente.

**T50-R1 · PASS experimental, 17 de diciembre de 2026.**

El adaptador experimental distingue componentes estructurales
y columnas numéricas. G1 supera 144/144 controles, incluidos
46/46 de T50, con identidad de las métricas anteriores.
R03-C.3 R1 conserva sus 12.452 aserciones satisfactorias.
T50 permanece OPEN-R03-C3. Próximo paso R03-D.

**F1-C-R03-C.3 R1 · PASS técnico local en R/Linux.**
D65 devuelve `invalid_fit` para procedencia de RSS o sigma²
malformada y conserva la salida de los ajustes válidos. Pasan 12.027
aserciones del candidato anterior y 425 nuevas, incluida la cobertura
permanente de las 79 consultas T50 con C.3 activa. El diff queda sobre
`5b45bc0`. T50 sigue `OPEN-R03-C3`, F2-E abierta y R03-D en espera.
[Evidencia](REPORT.md#f1-c-r03-c3-r1--validación-de-la-procedencia-en-d65).

**F1-C-R03-C.3 · PASS técnico local en R/Linux, 17 de diciembre de 2026.**
El contexto de ajuste del constructor recupera los 11 residuos pendientes
de T50-A0, además de RSS y sigma². Pasan 11.925 aserciones históricas,
102 nuevas y los 4.869 controles registrados de F2-E. El recorrido original
de T50 conserva cuatro fallos previos de expansión fuera de C.3.
El candidato queda como diff local sobre `5b45bc0`, pendiente de autorización
específica para el commit. T50 sigue `OPEN-R03-C3` y F2-E sigue abierta.
[Evidencia](REPORT.md#f1-c-r03-c3--integración-productiva-de-certificados).

**F1-C-R03-C.2 · PASS técnico local en R, pendiente de revisión independiente.**
Núcleo aislado sobre `0942015`. En A0 se certifican candidatos para RSS
y sigma²; en C0 se conserva la prioridad de ambos valores ordinarios.
Los resultados públicos mantienen la paridad con la base. C.3 requiere
autorización separada. [Especificación](1.1.0/F1C_R03_RESIDUAL_ENERGY_1.1.0.md) ·
[Evidencia](REPORT.md#f1-c-r03-c2--certificación-aislada-de-energía-residual).

**F1-C-R03-C.1 · PASS técnico local en R, pendiente de revisión independiente.**
Núcleo aislado sobre `2c6e1de`. El oráculo racional verifica 57 candidatos
de T50 y acredita los 11 residuos no disponibles de A0 como propuestas de
recuperación. El ajuste productivo conserva sus resultados. C.2 y C.3
quedan pendientes. [Especificación](1.1.0/F1C_R03_RESIDUAL_CERTIFICATE_1.1.0.md) ·
[Evidencia](REPORT.md#f1-c-r03-c1--certificado-aislado-de-residuos).

**F1-C-R03-B · PASS técnico local en R, pendiente de aceptación independiente.**
Candidato sin commit sobre `cec2f88` en `feature/regression`. Se certifican
las 57 predicciones observadas y 22 nuevas de T50. Residuos y RSS de T50
siguen abiertos. [Contrato](1.1.0/F1C_R03_CERTIFIED_PREDICTION_1.1.0.md) ·
[Evidencia](REPORT.md#f1-c-r03-b--predicción-certificada).

El estado vigente del desarrollo de 1.1.0 en `feature/regression` se encuentra en [Estado de saRa 1.1.0](1.1.0/STATUS_1.1.0.md).

El 2026-12-15 se implementó F2-B.1-B en el árbol local sobre `f9e8a71`.
El núcleo estructural y el round-trip en R pasaron su validación focal.
[Traspaso técnico](REPORT.md#f2-b1-b--núcleo-estructural-en-r).

## Traspaso histórico del 7 de diciembre de 2026

Repository DLEIVA/saRa. Base release v1.0.0, c94720b9640e21bed63f0f031fe55c97c4a37393, accepted for the jamovi library (publication not independently checked). The approved baseline audit covered `maintenance/1.0.1` at commit `5f91c10087d5e5557f39a9a83c555442ca6213c1`. Metadata still 1.0.0 intentionally until release preparation. `feature/regression` remains at the release base; do not merge obsolete historical translations branches.

Completed maintenance checkpoints: f2c832f cleanup; e8394a9 palettes; cdb2db5 native footnotes; d61fa50 LF policy; abfd8e6 native translation API; 7fe87a6 message registry removal; 24d8e65 dynamic templates; 86dcf33 catalogues; e32dc13 historical translation recovery; 53badbf i18n audit; b6c7584 UI setup; 1580ed8 multilingual layout; 5f91c10 frequency updates. Approved R baseline across 31 tracked testthat files: 2985 PASS, 0 FAIL, 0 WARN and 3 documented SKIP. The frequency-selector test passed 22 JavaScript assertions with Node 16.14.2 bundled with jmvtools. System Node 12.22.9 cannot load the test’s `node:assert/strict` import. See [Validation](VALIDATION.md) and [Known issues](KNOWN_ISSUES.md). Phase 4D verified filtering/weights (10/10) and OMV/EN/ES/CA (6/6); scroll problem remains. No demonstrated real-GUI performance gain. Experimental checks 1183/1183 in same-instance frequency helpers. Do not conflate these with GUI tests.

## Coordination handoff

Phase 0C establishes the shared workflow in [AGENTS.md](../../AGENTS.md). ChatGPT Módulo saRa can consult the development documents published directly on GitHub. See [Tasks](TASKS.md) for authorization and priority, and [Report](REPORT.md) for the latest technical evidence.

## Estado vigente — fase 10

El 2026-12-10 el mantenedor cerró F9-03, 9D, 9E y fase 9 para
`8fd469f`, autorizó publicar el cierre e integrarlo por avance rápido en
`maintenance/1.0.1`, y abrió fase 10. Pendientes los JMO 1.0.1 y su
aceptación manual. La ejecución integral del automatizador Windows queda
diferida sin bloquear la versión. [Informe](REPORT.md#cierre-definitivo-de-fase-9)

Cierre publicado en ambas ramas en `6abac21`. Metadatos de 1.0.1 preparados
localmente, con las doce cabeceras R verificadas mediante regeneración aislada.
[Comandos de cualificación](RELEASE_1.0.1_VALIDATION.md).

## Handoff histórico — fase 9

Preparada la [auditoría documental de cierre y release](CIERRE_9D_9E_Y_RELEASE_1.0.1.md) desde `5f0cab7`. Las verificaciones Windows están agrupadas en una sesión. Los [checkouts independientes](CHECKOUTS.md) usan GitHub para código y Dropbox para evidencias. Continúan pendientes 9D, 9E y fase 10.

El automatizador permanente Windows está preparado desde `82992c9`.
El candidato funcional sigue fijado en `8fd469f`. Compilación, auditoría
nativa y UI siguen PENDING en Windows. F9-03, 9D y 9E permanecen abiertas.
[Instrucciones](WINDOWS_AUTOMATIZADOR.md).

**Intercambio 9D (2026-12-10).** Desde `b7e4990`, el piloto
`Nuevo_EN_Windows.omv` pasó en jamovi Linux. La tanda se detuvo en
`Filtros_Pesos_ES_Windows.omv`. Sus resultados guardados en Windows
contienen la incidencia `lmom` en cuatro límites de Wilcoxon. Quedan
cinco OMV por ejecutar y la comprobación de retorno a Windows.
[Resultados](REPORT.md#9d--piloto-del-intercambio-omv).

La continuación autorizada conserva esa evidencia y ejecuta los casos
independientemente. F9-03 queda clasificada provisionalmente como
posible persistencia de resultados previos al recálculo nativo.
La tanda Linux terminó con cinco PASS y dos FAIL (`Integral_CA` y
`Filtros_Pesos_ES`). Superioridad X e Y pasó en los siete. La comprobación
de los límites Wilcoxon de ambos documentos y el retorno siguen abiertos
en Windows. [Resultados](REPORT.md#9d--continuación-del-intercambio-omv).

9A aprobada con 6/6 PASS en `9-local-r3`. La suite local de 9B registró
14 fallos compartidos. Se corrigieron los fixtures y las expectativas
justificadas. La siguiente corrida integral queda pendiente en `9-local-r4`.
[Diagnóstico y pruebas focales](REPORT.md#9b--diagnóstico-de-la-suite-integral)

Las fases 7 y 8 están cerradas y aceptadas. El candidato funcional de fase 9
es `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`. En `task/9-final-audit` queda
preparada la infraestructura de validación. Los bloques 9B–9E y la
aceptación final siguen pendientes. [Plan](PHASE_9_PLAN.md)

## 4E.2B integrated and 4E.2D accepted

On 2026-12-02 the maintainer accepted manual Linux jamovi validation of `191a961` (23/23 PASS, no incidents) and the independent ChatGPT audit, and authorized integration. `maintenance/1.0.1` advanced from `05f04b2` to the approved candidate. `task/4e-ui-dependencies` retains `191a961` as a historical reference. F4E-01 through F4E-04 are resolved. F4-08 and the upstream issues remain open as documented in [Known issues](KNOWN_ISSUES.md).

## 4E.3 accepted and 4E.4 audited on Linux

On 2026-12-02 the maintainer accepted 4E.3 on `ff82ebe` with 36/36 PASS across all 12 analyses in EN, ES and CA. No visual corrections are required.

4E.4B was completed on Linux on 2026-12-03 at `1c64713`. The record comprises 14 checks explicitly graded by the maintainer and five subsequent checks evidenced by screenshots and assessed technically. See [Report](REPORT.md).

On 2026-12-03 the maintainer reported 18 PASS, 3 FAIL and 0 NA for Linux manual validation 4E.5F of `dd271ad`. Wilcoxon, Mixed Data, Mann–Whitney and distributions passed their scored checks. Ordinal Data failed all three checks because statistic labels were blank. The maintainer also reported blank Mixed Data plots when no valid grouped observations were available.

The maintainer validated F4E.5-01 and F4E.5-02 on Linux in 4E.5H with candidate `9731cee`. The five checks gave 4 PASS, 1 FAIL and 0 NA. OR-G1 failed solely because the Ordinal Data statistics table title remained in English in ES and CA (F4E.5-03).

On 2026-12-03 the maintainer accepted `b8f0774` on Linux with 6/6 PASS and no incidents, and approved the independent ChatGPT Módulo saRa review. `maintenance/1.0.1` integrated `task/4e-edge-cases` by fast-forward from `3b1e0bf` to `510b792`. The integrated code matches the installed and accepted `b8f0774`.

Phase 4 is closed at 4E.6. F4E.4-01–05, F4E.4-07 and F4E.5-01–03 are resolved. F4-08, the F4E.4-06 design decision, F6-01–07 including initial analysis states, upstream jmvcore issues and the phase 9 cross-platform audit remain open. The phase 5 read-only inventory is in [Report](REPORT.md). The independent ChatGPT Módulo saRa review of closure commit `2b1d7b7` was approved.

## Fase 5 — Cierre técnico por equivalencia automatizada

El mantenedor aprobó la revisión de ChatGPT Módulo saRa sobre la auditoría local del checkpoint `68984e9` y autorizó cerrar 5F y la fase 5 para el candidato funcional `b2cc623`. Las 15 unidades quedaron verificadas, tres reutilizadas y doce ejecutadas durante la corrida principal de 6 min 2 s. El candidato dio 3620 PASS locales y 3618 integrados, con las incidencias históricas. [Informe](REPORT.md#5f--cierre-técnico-y-equivalencia-acumulada)

ChatGPT Módulo saRa aprobó `8f6ac573`, el protocolo conjunto y el plan general de fase 6. El kit de aceptación está preparado en Dropbox y se completó el [inventario detallado de fase 6](PHASE_6_INVENTORY.md). La revisión de `940dec6` aprobó los materiales y el inventario con las precisiones registradas. El candidato acumulado `b2cc623` está instalado y verificado en jamovi Linux, con respaldo local de `b8f0774`. La validación acumulada obtuvo 5 PASS interactivos y 11 PASS visuales. Los cuatro FAIL visuales fueron 5B en EN/ES/CA y 5D en ES. Las comparaciones archivadas confirman que ambos problemas de presentación preceden a la refactorización. El mantenedor aprobó el dictamen independiente sobre `a4120f9` y cerró condicionadamente la fase 5 por equivalencia funcional y gráfica, con seguimiento en F6-05 y F6-08. `maintenance/1.0.1` integró `task/5-refactoring` por avance rápido desde `2b1d7b7` hasta `a4120f9` con autorización expresa. El árbol funcional coincide con `b2cc623`. Se mantiene la estrategia híbrida para las fases siguientes y `feature/regression`. [Protocolo manual](GUI_VALIDATION.md#validación-visual-y-manual-conjunta-de-5a5e) · [Plan de fase 6](NEXT_TASK_REVIEW.md#fase-6--terminología-y-presentación)

## Fase 6 — cierre técnico de 6A–6C, candidato 6D

La revisión independiente de 6A confirmó **33 PASS, 0 FAIL, 0 pendientes** en 3 min 28 s. Se verificaron los manifiestos de los 33 checkpoints y sus 373 artefactos. La aceptación visual pasa a la revisión acumulada de fase 6. Se corrigió la traducción de desviación estándar geométrica en ES y CA con un oráculo explícito.

La revisión independiente de 6B confirmó **12 PASS, 0 FAIL, 0 pendientes** en `6B-local-r2` para `1cfb823699e6b7fc8c8d0be00aeaaa45625be61c`. Se cierra técnicamente 6B. Se mantiene la limitación aceptada de F6-03 para 1.0.1. La aceptación visual se aplaza al cierre acumulado de fase 6.

6C queda cerrado técnicamente para `459edb646c4dd8de8d1e3269b62684e5eb95c7a1`. ChatGPT Módulo saRa confirmó la revisión independiente de `6C-local-r7` con 39 PASS, 0 FAIL, 0 pendientes y equivalencia numérica estricta. La aceptación visual pasa al cierre acumulado de fase 6. [Informe](REPORT.md#6c--cierre-técnico)

6D implementa F6-07 y F6-08 en `task/6-presentation`. Pasaron 328 aserciones focalizadas en R local y 35 en jmvcore integrado. El build, los contratos, la equivalencia numérica en ambos runtimes y los recorridos GUI/OMV EN/ES/CA con el candidato publicado quedan para Linux. La aceptación manual sigue pendiente. [Informe](REPORT.md#6d--rechazos-de-distribuciones-y-mensajes-gráficos) · [Validación local](VALIDATION.md#6d--rechazos-y-ancho-de-los-mensajes-gráficos)

## 5E — Cierre por equivalencia automatizada

El mantenedor aprobó la revisión técnica de `5bd42c5` y de 5E.3 en `b5910f5` y cerró 5E por equivalencia automatizada para `b2cc623`, con el criterio de 5A–5D. Se conservan las diferencias de Pie y las incidencias históricas. La inspección visual humana y la aceptación manual siguen pendientes. El plan de 5F se aprobó posteriormente y su ejecución se adaptó a la estrategia híbrida. [Informe](REPORT.md#5e--aceptación-automatizada) · [Plan de 5F](NEXT_TASK_REVIEW.md#5f--auditoría-integrada-de-la-fase-5)

## 5E.3 — Validación gráfica ejecutada en Linux

Candidato funcional `b2cc623` frente a `02520b6`, equivalente en código a `6c5e44e`. Coincidieron 39 estados estructurados en EN, ES y CA, con temas predeterminado y SPSS. De 255 pares de PNG completos, 204 fueron idénticos y 51 correspondieron a variaciones del gráfico Pie que también aparecieron al repetir cada build. Pasó la reapertura del OMV sintético en los seis perfiles de tema predeterminado. Revisión técnica aprobada. Pendientes la inspección visual humana y la aceptación manual en jamovi. [Validación gráfica](GUI_VALIDATION.md#5e3--gráficos-categóricos-en-jamovi)

## 5E.2 — Compatibilidad de pruebas verificada

La aprobación de 5E.2 estaba condicionada a resolver dos errores de prueba en jmvcore 2.7.12. `5bd42c5` modifica únicamente la prueba. Las suites completas dieron 3621 PASS locales y 3619 PASS integrados, con solo las incidencias históricas. Se cumplió el criterio para comenzar 5E.3. [Informe](REPORT.md#5e2--cierre-de-la-incidencia-de-portabilidad-de-pruebas)

## 5E.2 — Auditoría de equivalencia de gráficos categóricos

Auditoría ejecutada para `b2cc623` frente a `6c5e44e`. Coincidieron por runtime 24 escenarios, 45 resultados de callbacks, nueve transiciones reconstruidas, 15 configuraciones de tablas y 90 de capas. La suite integrada del candidato publicado muestra dos errores de prueba por consultar `Image$mode`, campo ausente en jmvcore 2.7.12. La copia de auditoría con adaptación explícita de ese campo mantuvo la verificación de `renderFun` y `clearWith`, y reprodujo únicamente las incidencias históricas. El candidato queda intacto. La revisión independiente aprobó la equivalencia condicionada a la corrección de la prueba, ya verificada en `5bd42c5`. La aceptación manual sigue pendiente. [Informe y evidencia](REPORT.md#5e2--auditoría-de-equivalencia-de-gráficos-categóricos)

## 5E.1 — Inicialización y preparación de gráficos categóricos

Tras la aprobación del plan `6c5e44e`, 5E.1 se implementó en `b2cc623`. Coincidieron 24 escenarios, 45 resultados de callbacks y nueve estados reconstruidos con cambios de selección y opciones. La suite focalizada dio 1156 PASS y un skip conocido en R local. Se aprobó la revisión independiente del candidato y del checkpoint `86dd04c`. El mantenedor autorizó 5E.2. La aceptación manual sigue pendiente. [Informe y evidencia](REPORT.md#5e1--equivalencia-inicial-de-gráficos-categóricos)

## 5D — Cierre por equivalencia automatizada

El mantenedor aprobó documentalmente la revisión independiente de 5D.3 en `68a6c461f160d0020088c8365e5b66a9541113d9` y cerró 5D por equivalencia automatizada para el candidato funcional `02520b6`. La inspección visual humana y la aceptación manual en jamovi siguen pendientes. La condición genérica ante una media Normal `NaN` permanece registrada como preexistente. [Informe](REPORT.md#5d--aceptación-automatizada) · [Validación gráfica](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

Se autorizó la planificación de 5E en esta rama. El plan de `catSummary` fue aprobado en revisión independiente de `6c5e44e`, tras la cual se autorizó y ejecutó 5E.1. 5E.2 se autorizó y ejecutó tras aprobar 5E.1. Se ejecutó 5E.3 tras verificar la corrección de pruebas de 5E.2. 5E quedó cerrada por equivalencia automatizada. 5F se completó mediante ejecución local desde Linux. La integración requiere autorización posterior. [Plan de 5E](NEXT_TASK_REVIEW.md#5e--inicialización-y-preparación-de-gráficos-de-categorical-data)

## 5D.3 — Validación gráfica automatizada

El mantenedor aprobó 5D.2 tras la revisión independiente de `e7caa28` y autorizó 5D.3. En EN, ES y CA, la referencia `8818d5a` y el candidato `02520b6` coincidieron en 33 estados estructurados y 165 pares de imágenes, incluidos 135 gráficos completos. Pasaron los oráculos numéricos, la transición con grados de libertad inválidos y la reapertura del OMV sintético. Se conserva como incidencia preexistente la condición genérica ante una media Normal `NaN`. El mantenedor aprobó la revisión independiente de este checkpoint y autorizó el cierre automatizado. La inspección visual humana y la aceptación manual siguen pendientes. [Validación gráfica](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

## 5D.2 — Auditoría de equivalencia en R

Auditoría ejecutada para `02520b6` frente a `a34022f` después de la aprobación independiente del plan `0afdc6e`. Las 25 capturas directas corregidas, 63 estados de transición y 77 casos de gráficos coinciden en cada runtime. Pasaron los oráculos independientes de seis familias continuas y cinco discretas. Las suites completas añadieron cinco aserciones aprobadas y conservaron las incidencias conocidas. El mantenedor aprobó el resultado tras la revisión independiente del checkpoint `e7caa28` y autorizó la validación gráfica de 5D.3. [Informe y evidencia](REPORT.md#5d2--auditoría-de-equivalencia-en-r)

## 5D.1 — Distribuciones continuas

El candidato `02520b6` conserva la salida de las seis familias en 165 comparaciones estrictas y supera 894 aserciones específicas en R local. Pendientes 5D.2, 5D.3 y la aceptación manual en jamovi. Véase [Report](REPORT.md#5d1--distribuciones-continuas).

## 5C — Aceptación automatizada

Tras la aprobación independiente de 5C.3 por ChatGPT Módulo saRa, el mantenedor cerró 5C por equivalencia automatizada. Candidato funcional `8818d5a` y checkpoint gráfico `a34022f` en EN, ES y CA. Coincidieron 36 estados y 57 pares de imágenes, incluidos los nueve gráficos completos. Pendientes la inspección visual humana y la aceptación manual en jamovi. Las evidencias están en Dropbox y se detallan en [validación gráfica](GUI_VALIDATION.md#5c3--wilcoxon-en-jamovi).

## 5C.2 — Equivalencia de Wilcoxon

Auditoría completada para `8818d5a`. Coincidieron 44/44 capturas en R integrado y las suites completas reprodujeron las incidencias conocidas de 5B.2. ChatGPT Módulo saRa aprobó la revisión independiente de 5C.2. Véase [Report](REPORT.md#5c2--auditoría-de-equivalencia-de-wilcoxon).

## 5C.1 — Wilcoxon

El candidato `8818d5a` conserva la salida de Wilcoxon en 44 comparaciones estrictas y supera 481 aserciones específicas en R local. La auditoría posterior se documenta en 5C.2. Véase [Report](REPORT.md#5c1--descomposición-de-wilcoxon).

## 5B — Aceptación automatizada

Tras la aprobación independiente de 5B.3 por ChatGPT Módulo saRa, el mantenedor cerró 5B por equivalencia automatizada. Candidato funcional `497e15d` y checkpoint gráfico `958aa3e` en EN, ES y CA. Coincidieron los 45 estados y los 18 gráficos completos. Las ocho diferencias del icono de búsqueda están archivadas. Pendientes la inspección visual humana y la aceptación manual en jamovi. Las evidencias están en Dropbox y se detallan en [validación gráfica](GUI_VALIDATION.md#5b3--asociación-ordinal-en-jamovi).

## 5B.2 — Equivalencia estadística

Auditoría completada para `497e15d`. Las 125 comparaciones coincidieron en R integrado y ambas suites completas reprodujeron las incidencias conocidas de 5A con 18 PASS adicionales. ChatGPT Módulo saRa aprobó la revisión independiente de 5B.2. Véase [Report](REPORT.md#5b2--auditoría-de-equivalencia-estadística).

## 5B.1 — Asociación ordinal

El punto de control `497e15d` separa el cálculo, la presentación, las notas y la preparación de gráficos. La comparación inicial en R local fue exacta y las 451 aserciones específicas pasaron. Base funcional `35f5be7`, infraestructura GUI-2 integrada en `2ff81e5`. El punto de control queda pendiente de aceptación manual en jamovi. ChatGPT Módulo saRa aprobó la revisión independiente de 5B.1. Véase [Report](REPORT.md#5b1--punto-de-control-de-asociación-ordinal).

## Phase 5A — Shared contingency-table constructor

The maintainer authorized 5A on `task/5-refactoring` from `maintenance/1.0.1` at `2b1d7b7`. Candidate `35f5be7` extracts the shared nominal and ordinal table construction. The before/after comparison matched 75 states in each R runtime. See [Report](REPORT.md) for reproduction and validation. ChatGPT Módulo saRa aprobó técnicamente GUI-2 y el mantenedor aceptó 5A por equivalencia automatizada. La inspección visual humana y la aceptación manual siguen pendientes. El mantenedor autorizó iniciar 5B.1.

Baseline toolchain: R 4.6.2, local jmvcore 28.3, jmvtools 28.4, testthat 3.3.2, devtools 2.5.2 and yaml 2.3.12. Flatpak metadata reports 2.7.27, while the jamovi executable and jmvtools report 2.7.30. The jamovi runtime includes jmvcore 2.7.12. Record both jamovi version readings in future validation. Windows compatibility pending phase 9 (R 4.5.2, jamovi 2.7.14 previously).

## GUI-0 — Desktop GUI pilot

Archived evidence establishes feasibility for Numerical Data on stable build `b8f0774` in EN, ES and CA. The evidence review used the existing artifacts. See [GUI validation](GUI_VALIDATION.md) for the Dropbox inventory, visual capture limitations and outstanding checks. This pilot leaves 5A manual acceptance pending.

## GUI-1 — Infraestructura gráfica

ChatGPT Módulo saRa aprobó GUI-0 como prueba de viabilidad. El mantenedor autorizó GUI-1 en `task/gui-validation`, una rama que parte de `2b1d7b7`. Véase [validación gráfica](GUI_VALIDATION.md) para el alcance, las evidencias y la aceptación pendiente. La revisión de 5A se lleva en su rama de trabajo.

## GUI-2 — Comparación de 5A en jamovi

La revisión técnica de GUI-1 fue aprobada. GUI-2 ejecutó el escenario bivariante de referencia con los builds `b8f0774` y `35f5be7` en perfiles aislados. Véase [GUI-2](GUI_VALIDATION.md#gui-2--equivalencia-gráfica-de-5a) para los resultados automatizados, el alcance verificado y la revisión pendiente.

## Fase 6 — Cierre condicionado (2026-12-06)

El mantenedor aprueba el cierre condicionado de fase 6
y autoriza su integración en maintenance/1.0.1.

Candidato funcional:
207a710b428ea56c54f1474d7258860a0d3411fb.

| Lote | PASS | FAIL | Evidencia |
| --- | ---: | ---: | --- |
| 6A | 33 | 0 | 6A-local |
| 6B | 12 | 0 | 6B-local-r2 |
| 6C | 39 | 0 | 6C-local-r7 |
| 6D | 12 | 0 | 6D-local-r6 |
| Total | 96 | 0 | Alcance automatizado revisado |

La revisión independiente de ChatGPT Módulo saRa
confirma los resultados publicados y la equivalencia
numérica estricta de los respectivos lotes.

La aceptación visual acumulada es favorable dentro
del alcance comprobado. El mantenedor verificó
terminología, notas, intervalos, visibilidad,
normalidad, presentación de errores y el mensaje t(1).

El pie gráfico se alinea a la izquierda desde 207a710.
Las pruebas focalizadas verifican la alineación,
integridad y ajuste del mensaje t(1) en EN/ES/CA,
con anchuras de 900 y 340 píxeles.

La inspección visual en castellano confirma la
legibilidad del mensaje t(1) a distintas anchuras.

### Condiciones y seguimiento

- F6-03: se mantiene el formato numérico nativo
  previamente aceptado para 1.0.1.
- F6-08: el redimensionamiento interactivo automatizado
  no pudo verificarse. Las comprobaciones exhaustivas
  del redimensionamiento y de los restantes mensajes
  estrechos en EN/ES/CA se trasladan a fase 9.
- Los registros PENDING_MANUAL no se contabilizan
  como comprobaciones manuales superadas.
- Fase 7: homogeneizar desviación típica y desviación
  estándar, además de la auditoría lingüística prevista.
- Se conserva el comportamiento histórico de Normal
  con media NaN.
- Se mantienen las incidencias históricas ya documentadas.

Las evidencias se conservan en saRa_GUI_Validation
de Dropbox. No se incorporan artefactos generados
al repositorio.

La versión permanece en 1.0.0 hasta fase 10.
Las fases 7 y 8 no se han iniciado.

## Fases 7 y 8 — Auditoría lingüística ES/CA

Candidato en `task/7-8-linguistic-audit` sobre `a3371562165501889ebd90819773cbc31c22aea9`.
El glosario aprobado se aplica en 82 traducciones ES y 88 CA, con 593 claves
por catálogo. La única sustitución de clave inglesa corresponde a la ayuda de la
prueba U de Mann–Whitney. Pendientes la revisión independiente, la validación
local y la aceptación manual en jamovi. Véanse el [informe](REPORT.md#fases-7-y-8--auditoría-lingüística-esca)
y la [validación local](VALIDATION.md#fases-7-y-8--validación-local).

## Fases 7 y 8 — Cierre aprobado (2026-12-07)

Candidato funcional:
`f91075d6e5a500287ddec66561c002509ad857d0`.

Base de referencia: `a337156`.

### Resultados

- Fase 7 (ES): 593 claves, 82 entradas modificadas.
- Fase 8 (CA): 593 claves, 88 entradas modificadas.
- Glosario trilingüe aprobado por el mantenedor.
- Inventario individualizado de las 170 correcciones.
- Validación automatizada: 23 PASS, 0 FAIL, 0 pendientes.
- Equivalencia numérica y compilación nativa verificadas.
- Catálogos fuente y compilados verificados.
- Revisión independiente de ChatGPT favorable.

### Aceptación visual del mantenedor

| Bloque | EN | ES | CA |
| --- | --- | --- | --- |
| Datos numéricos | PASS | PASS | PASS |
| Mann–Whitney y Wilcoxon | PASS | PASS | PASS |
| Normalidad | PASS | PASS | PASS |
| Distribuciones continuas | PASS | PASS | PASS |
| Distribuciones discretas | PASS | PASS | PASS |
| Reapertura OMV | PASS | PASS | PASS |

Total: 18 PASS, 0 FAIL, 0 pendientes.
Observaciones del mantenedor: ninguna.

Evidencias: Dropbox/saRa_GUI_Validation/7-8-local.

Ambas fases quedan cerradas dentro del alcance lingüístico
establecido. Se aprueba su integración en maintenance/1.0.1.

Las comprobaciones exhaustivas multiplataforma y las
incidencias históricas pendientes permanecen en fase 9.
La versión del módulo continúa siendo 1.0.0 hasta fase 10.

## Checkpoint — 2026-12-08

9A, 9B y 9C aceptadas en Linux dentro del alcance evaluado.
66 unidades automatizadas y 31 comprobaciones manuales PASS.
Expediente Windows preparado con 22 OMV verificados.
Estado del checkpoint histórico: 9D, 9E y fase 10 pendientes en aquella fecha.

## 2026-12-10 - saRa 1.0.1 final closure

Phase 10 completed. Version 1.0.1 published on GitHub.
Linux and Windows qualification accepted (26/26 manual checks).
jamovi submission confirmed; external review pending.
Audit response sent to Claudia.

See [Phase 10 closure](PHASE_10_CLOSURE.md),
[Release validation](RELEASE_VALIDATION.md) and
[Audit response](../../audit/AUDIT_RESPONSE_1.0.1.md).

The release tag and validated artifacts remain unchanged.


### Cierre de R03-B — 17 de diciembre de 2026

PASS de aceptación independiente en R/Linux.
Recuperación predictiva certificada cerrada.
T50 permanece abierto por residuos y energía (R03-C).


### Cierre de R03-C.1 — 17 de diciembre de 2026

Núcleo residual aislado aceptado independientemente
en R/Linux. Sin integración productiva.
Pendientes certificación de energía C.2,
integración C.3 y aceptación final de T50.


### Cierre de R03-C.2 — 17 de diciembre de 2026

Núcleos residual y de energía aceptados
independientemente en R/Linux.
T50 dispone de candidatos numéricos certificados
para todas las cantidades pendientes.
Sin integración productiva.
C.3, auditoría global y aceptación T50 pendientes.
