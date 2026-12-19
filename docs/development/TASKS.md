# Development tasks

## F3 · ratificación y cierre documental definitivo preparado

- [x] Conciliar F1/F2, D65/N11, certificados M4, admisión y obligaciones en D5.
- [x] Consolidar incidencias, límites y antecedentes de auditoría en D6.
- [x] Registrar las seis decisiones F3-E-R01–R06 como ratificadas.
- [x] Preparar y revisar el expediente y el parche documental definitivo.
- [x] Aplicar el parche documental y completar la integración.
- [x] Registrar el cierre en sara-log.
- [ ] Autorizar el commit firmado y el push por separado.
- [ ] Cumplir la validación nativa, A6 obligatorio y D18 en F6/F8, D125
  provisional y la predicción C9 pendiente en F5.

El traspaso documental de F4 conserva las dependencias y aprobaciones
metodológicas del [plan de 1.1.0](1.1.0/ROADMAP_1.1.0.md).
Las secciones siguientes conservan el estado registrado en cada hito.

## F3-C.2-E — implementación local de M4 · 19 de diciembre de 2026

- [x] Implementación local autorizada sobre M3 con el contrato F3 congelado.
- [x] Validación dirigida, preservación de rango y conciliación F1/F2 en R/Linux.
- [x] Expediente reproducible con manifiestos M3 y M4 y traspaso técnico.
- [ ] Revisión independiente y ratificación del candidato M4 por el mantenedor.
- [ ] Aceptación nativa y cierre conforme a las obligaciones pendientes.

La autorización del lote se limita al trabajo local y al archivo de
evidencias. El resultado técnico y el alcance evaluado figuran en el
[informe](REPORT.md#f3-c2-e--candidato-m4).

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

[Acta de aceptación](1.1.0/F3_A1_ACCEPTANCE.md).


- **F3-A.1** — El mantenedor autorizó exclusivamente las medidas globales
  de ajuste en R puro sobre `e2d42d4`. PASS focal I01–I10 y no regresión
  pertinente. Revisión PENDING; el candidato queda en el árbol de trabajo.
  La publicación y F3-A.2 requieren autorización específica.
  [Informe](REPORT.md#f3-a1--medidas-globales-de-ajuste).

- **F1-C-R03-C.2** — Autorizado el certificado aislado de amplitud, RSS
  y sigma². PASS técnico local pendiente de revisión independiente. C.3
  requiere autorización separada para la integración y elegibilidad.
  T50 permanece abierto.
  [Validación](REPORT.md#f1-c-r03-c2--certificación-aislada-de-energía-residual).

- **F1-C-R03-C.1** — Autorizado el núcleo aislado de certificación de
  residuos. PASS técnico local pendiente de revisión independiente.
  C.2 (RSS y sigma²) y C.3 (integración y elegibilidad) requieren
  autorización separada. T50 permanece abierto.
  [Validación](REPORT.md#f1-c-r03-c1--certificado-aislado-de-residuos).

- **F1-C-R03-B** — El mantenedor aprobó R03-A y autorizó implementar
  solo la recuperación certificada de predicciones. Validación técnica
  local PASS. Pendientes revisión independiente y aceptación manual.
  Commit y publicación requieren autorización. Residuos, RSS, sigma² e
  inferencia quedan fuera de la autorización.
  [Contrato](1.1.0/F1C_R03_CERTIFIED_PREDICTION_1.1.0.md) ·
  [Informe](REPORT.md#f1-c-r03-b--predicción-certificada).

La cola vigente de `feature/regression` figura en [Tareas de 1.1.0](1.1.0/TASKS_1.1.0.md).

El mantenedor ratificó R1–R6 y autorizó exclusivamente F2-B.1-B el
2026-12-15. Entrega local con PASS focal en R. F2-B.1-C y la aceptación
nativa quedan pendientes de autorización y cualificación.
[Estado y evidencia](1.1.0/TASKS_1.1.0.md).

Use this queue with [Status](STATUS.md), [Roadmap](ROADMAP.md) and [Validation](VALIDATION.md). Record the priority, state, scope, dependencies, acceptance criteria and explicit authorizations for each task.

## Estado vigente — fase 10

- **Fase 9, F9-03, 9D y 9E** — Cerradas y aceptadas por el mantenedor para
  `8fd469f`. Autorizadas la publicación del cierre y su integración por avance rápido.
- **Automatizador Windows** — Ejecución integral diferida por decisión expresa,
  sin bloqueo para 1.0.1. Incidencias registradas sin cambios al ejecutor.
- **Fase 10** — Preparación 1.0.1 completada en el commit local de versionado. Pendientes la cualificación
  de los JMO definitivos y la aceptación manual. Tag, release y envío a
  la biblioteca reservados a una autorización posterior.

## Seguimiento histórico — fase 9

- **Preparación 9D, 9E y 10** — Auditoría documental autorizada y entregada. Pendientes la sesión Windows, la revisión de las clasificaciones y la aprobación del versionado y la publicación. [Matriz de cierre](CIERRE_9D_9E_Y_RELEASE_1.0.1.md).

- **Automatizador Windows** — Autorizados la implementación, las
  pruebas focales en Linux y la publicación de infraestructura desde
  `82992c9`. Quedan pendientes en Windows la ejecución del build, la
  auditoría de DLL y dependencias, el recálculo de los dos casos
  bloqueados y la vuelta de las cinco copias Linux.
  [Ejecución](WINDOWS_AUTOMATIZADOR.md).

- **9D, intercambio OMV** — Autorizados el piloto y, tras su PASS,
  los seis casos restantes en Linux. Piloto PASS. Tanda detenida en
  `Filtros_Pesos_ES_Windows.omv` por la discrepancia de Wilcoxon.
  Pendiente verificar el expediente de ese OMV en jamovi Windows y
  resolver la discrepancia antes de reanudar. Sigue pendiente la
  aceptación del mantenedor. La continuación autoriza completar los
  casos independientes y comprobar la superioridad del OMV filtrado
  por separado. La ejecución independiente terminó con 5 PASS y 2 FAIL
  de intercambio y 7 PASS de superioridad. Pendientes los límites
  Wilcoxon del integral CA y del filtrado ES en Windows y la validación
  de retorno. F9-03 y 9D permanecen abiertas.
  [Resultados](REPORT.md#9d--piloto-del-intercambio-omv).

9A aprobada por el mantenedor en `9-local-r3`. La corrección focal de 9B
está autorizada y entregada en `task/9-final-audit`. Pendiente la nueva
auditoría integral en `9-local-r4`. [Plan](PHASE_9_PLAN.md#9b--suites-y-equivalencia-estadística-acumulada)

- **Fases 7 y 8** — Cerradas y aceptadas para el alcance lingüístico aprobado.
- **Fase 9** — Preparación autorizada en `task/9-final-audit`, desde
  `8fd469f`. El plan y el ejecutor quedan preparados. Ejecución, correcciones
  y aceptación pendientes de autorización. [Plan](PHASE_9_PLAN.md)

## GUI-0 — Desktop GUI feasibility

- **State** — Pilot documented from archived evidence. Numerical Data on `b8f0774` demonstrated Linux desktop automation and DOM extraction in EN, ES and CA. Visual stabilization, native dialogs, CI, OMV reopening and the remaining analyses are outside the completed checks.
- **Evidence** — [GUI validation](GUI_VALIDATION.md) records the cases, toolchain and Dropbox evidence inventory.
- **Authorization** — The maintainer authorized preservation of synthetic evidence in Dropbox and a documentation-only commit and push on `task/5-refactoring`. Implementing a GUI suite requires separate authorization.

## Phase 0C — Shared coordination workflow

- **Priority and state** — Coordination protocol established in this documentation revision.
- **Objective** — Coordinate local Codex development and review in ChatGPT Módulo saRa using documents published on GitHub.
- **Dependencies** — SSH authentication and direct GitHub reading from ChatGPT verified and approved.
- **Authorization** — Documentation-only commit and SSH push to `maintenance/1.0.1` explicitly approved.
- **Acceptance** — Review the documentation for consistency and public disclosure, publish the documentation-only commit, then verify matching local HEAD, tracking and live remote hashes and a clean tree.

## 4E.2B — Global UI and YAML audit fixes

- **Priority and state** — Complete and integrated into `maintenance/1.0.1`. 4E.1 inventory and 4E.2A source inspection are complete.
- **Objective** — Address the audited YAML scalar, file-ending and UI enablement findings while preserving identifiers, selections and statistical results.
- **Dependencies** — Check actual source and native compiler behavior. Use the approved baseline and installed toolchain. Verify the active jamovi runtime before manual validation.
- **Authorization** — The maintainer approved implementation, the three additional result titles conditional on preserved semantics, branch `task/4e-ui-dependencies`, tests, build, local installation, and candidate commit and push. On 2026-12-02 the maintainer accepted 4E.2D and the independent ChatGPT audit, and approved integration, post-integration tests, documentation, commits and push. Further scope changes require approval.

### Implemented scope

The candidate includes the initial 18 edits and the three authorized additional title quotes across 11 YAML files, plus dedicated regression tests.

1. Quote `name: n` and `title: N` in the `.a.yaml` files for numsummary, ordsummary and bivmix (six edits).
2. Quote literal `content: .` in `umw.r.yaml` (two) and `wilcoxt.r.yaml` (one). Verify that generated results preserve the intended behavior.
3. Add a final LF to `bivcat.u.yaml`, `discvars.u.yaml` and `testnorm.u.yaml` (three edits).
4. Enable bootstrap `numR` in `umw.u.yaml` with `(boot && (ciMedians || plots))` and in `wilcoxt.u.yaml` with `(boot && (ciMediansps || plotsps))`. Verify nested parent controls and native expression grammar. If unsupported, stop and propose a native alternative.
5. Enable `xrows` and `xcols` in `bivcat.u.yaml` with `(barplot || mosaicplot)` and in `bivord.u.yaml` with `(barplot || heatmap || alluvial)`. Verify the plot uses against the R render functions and preserve selection values when disabled.

F4E-01 review confirmed that the three corresponding UI controls already use `name: 'n'`. The candidate quotes two additional result titles in `umw.r.yaml` and one in `wilcoxt.r.yaml`. Native compilation preserved their literal values and generated R output.

### Acceptance criteria

- Audit semantic diffs, generated results and catalogue extraction. Run native prepare and build, dedicated regression tests and the full automated checks in [Validation](VALIDATION.md). Preserve statistical results and existing option/result identifiers.
- Prepare and record manual checks for bootstrap in exact and bootstrap modes with medians only, plot only, neither and HL only. Verify nested control enablement and replicate value retention across toggles.
- Check orientation controls with each applicable bar, mosaic, heatmap and alluvial plot selected alone and with none selected. Verify selection retention when controls are disabled.
- Verify EN, ES and CA and unchanged statistical results. Record the runtime, dataset, actions, expected results and observed PASS/FAIL/NA. Obtain maintainer acceptance before integration.

Acceptance completed with 23/23 manual checks on Linux and post-integration automated checks. F4E-01 through F4E-04 are resolved. See [Report](REPORT.md) for the individual resolutions and evidence.

## 4E.3 — Visual consistency

- **Priority and state** — Closed. On 2026-12-02 the maintainer accepted Linux visual validation on `ff82ebe` with 36/36 PASS across 12 analyses in EN, ES and CA. No visual corrections are required.
- **Objective** — Check consistency of panel headings, control grouping and alignment, and labels in EN, ES and CA. Check for wrapping and clipping at ordinary and narrow panel widths.
- **Dependencies** — Accepted 4E.2B code and matching Linux jamovi installation. Use the validated multilingual layout checkpoint `1580ed8` as a reference and compare analyses with similar control groups.
- **Authorization** — Read-only audit approved on 2026-12-02. Functional changes require separate approval.
- **Acceptance** — Record analysis, panel or result, locale, viewport or panel width, expected and observed behavior, and evidence for each finding. Keep phase 4E.4 selection and edge cases, and phase 6 terminology and statistical result presentation, in their roadmap positions. Bring proposed changes to the maintainer for scope approval.

## 4E.4 — Variable selection, initial states and edge cases

- **Priority and state** — 4E.4B manual validation and technical follow-up complete. On Linux on 2026-12-03 at `1c64713`, the maintainer explicitly graded 14 checks. Five subsequent screenshot checks have a separate technical assessment, including M02.
- **Evidence** — The seven findings and proposed scope, regression cases and acceptance criteria are documented in [Report](REPORT.md).
- **Authorization** — The maintainer approved the technical audit and 4E.5 planning, and a documentation-only commit and push on `maintenance/1.0.1`.

## 4E.5 — Correct audited functional findings

- **Authorization** — The maintainer approved implementation, tests, separate commits, native build, local installation and candidate publication by SSH on `task/4e-edge-cases`. Integration requires manual acceptance and separate approval.
- **Scope decisions** — Mixed Data empty groups report N=0 and missing values for unavailable statistics. Wilcoxon listwise deletion uses only complete pairs. Distribution validation applies to active parameters. Ordinal Data preserves plain R ordered-factor behavior and aligns jamovi output with explicit metadata. F4E.4-06 remains pending, M02 is accepted, and F6-05 through F6-07 are future work.
- **Verification** — Focused regressions per block, two R runtimes where possible, then full R, JavaScript, i18n and native compilation checks. Keep upstream skips narrow.

| Block | Findings | State |
| --- | --- | --- |
| 4E.5A | F4E.4-02, F4E.4-03 | Implemented and tested. |
| 4E.5B | F4E.4-01, F4E.4-04 | Implemented and tested. |
| 4E.5C | F4E.4-05 | Implemented and tested. |
| 4E.5D | F4E.4-07 | Implemented and tested. |
| 4E.5E | Integrated audit, build, installation and publication | Candidate `dd271ad` built, installed and published on `task/4e-edge-cases`. |
| 4E.5F | Linux manual validation | `dd271ad`: 18 PASS, 3 FAIL, 0 NA. All scored failures concern Ordinal Data labels. |
| 4E.5G | F4E.5-01, F4E.5-02 | Corrections validated in 4E.5H. |
| 4E.5H | Reduced Linux manual validation | `9731cee` gave 4 PASS, 1 FAIL and 0 NA. OR-G1 failed solely on the untranslated table title. |
| 4E.5I | F4E.5-03 (low priority) | Ordinal Data and Wilcoxon table titles corrected in `b8f0774`. Accepted on Linux with 6/6 PASS and independent ChatGPT review approval. |

On 2026-12-03 the maintainer authorized only the Mixed Data plot messages and the Ordinal Data statistic labels, with separate correction commits, focused tests in both R runtimes, full-suite, JavaScript and i18n checks, and native build, installation and publication by SSH on the existing branch. See [Report](REPORT.md) for the automated evidence and reduced manual checklist.

The maintainer authorized the localized title correction, dedicated EN/ES/CA tests, validation in both R runtimes, the full suite, JavaScript and i18n checks, and commit, build, installation and publication on the same work branch. Integration remains a separate decision.

## 4E.6 — Phase 4 closure

- **State** — Closed. On 2026-12-03 the maintainer accepted `b8f0774` and authorized fast-forward integration, post-integration validation, documentation and SSH publication on `maintenance/1.0.1`. The branch advanced from `3b1e0bf` to `510b792` before the closure documentation.
- **Evidence** — The integrated tree matches the accepted candidate outside development documentation. Full R, JavaScript and i18n checks matched the baselines. Both work branches remain historical references. See [Report](REPORT.md).
- **Disposition** — F4E.4-01–05, F4E.4-07 and F4E.5-01–03 are closed. Carry forward F4-08, F4E.4-06, F6-01–07 including initial states, jmvcore upstream issues and the phase 9 cross-platform audit.

## Phase 5 — Behaviour-preserving refactoring

- **Baseline** — Independent review of phase 4 closure `2b1d7b7` approved. The [inventory](REPORT.md) records current functions, prior audit findings and existing test coverage.
- **Authorization** — The maintainer approved creating `task/5-refactoring` and implementing, testing, committing and publishing 5A only. Candidate integration and module installation require separate approval.

| Block | Scope | State |
| --- | --- | --- |
| 5A | Shared nominal and ordinal contingency-table constructor | Aceptada por equivalencia automatizada de `35f5be7` tras la aprobación técnica de GUI-2. |
| 5B.1 | Separar cálculo, presentación, notas y preparación de gráficos ordinales | Verificada en R local en `497e15d`. Pendiente de aceptación manual en jamovi. |
| 5B.2 | Auditoría de equivalencia estadística completa | Completada para `497e15d`. 125/125 comparaciones exactas en R integrado y suites completas cotejadas con 5A. |
| 5B.3 | Validación gráfica automatizada de la asociación ordinal | Completada para `497e15d`. 45/45 estados y 18/18 gráficos completos idénticos. Diferencias en ocho capturas registradas. Inspección visual humana y aceptación manual pendientes. |
| 5C.1 | Descomposición de Wilcoxon | Verificada en R local para `8818d5a`. 44/44 estados y 481 aserciones. |
| 5C.2 | Auditoría completa de equivalencia de Wilcoxon | Completada para `8818d5a`. 44/44 capturas en R integrado y suites completas cotejadas con 5B.2. |
| 5C.3 | Validación gráfica de Wilcoxon | Completada para `8818d5a`. 36/36 estados y 57/57 imágenes idénticas. Inspección visual humana y aceptación manual pendientes. |
| 5D.1 | Refactorización de distribuciones continuas | Verificada en R local para `02520b6`. 165 comparaciones exactas y 894 aserciones. |
| 5D.2 | Auditoría completa de equivalencia | Aprobada tras la revisión independiente de `e7caa28` para `02520b6` en R local e integrado. |
| 5D.3 | Validación gráfica | Aprobada documentalmente en `68a6c46`. 33/33 estados y 165/165 pares de imágenes exactos. 5D cerrada por equivalencia automatizada para `02520b6`. Inspección visual humana y aceptación manual pendientes. |
| 5E.1 | Refactorizar inicialización y preparación de gráficos de `catSummary` | Implementada en `b2cc623`. Equivalencia inicial verificada en R local y revisión independiente aprobada en `86dd04c`. Aceptación manual pendiente. |
| 5E.2 | Auditar equivalencia en R local e integrado y preparación nativa | Aprobación condicionada satisfecha. Equivalencia funcional exacta en ambos runtimes. Los dos errores de portabilidad de prueba en jmvcore 2.7.12 se resolvieron en `5bd42c5`, con las suites completas verificadas. |
| 5E.3 | Validar gráficos en jamovi EN/ES/CA | Ejecutada tras verificar `5bd42c5`. Matriz gráfica y reapertura de OMV completadas. Revisión técnica aprobada y 5E cerrada por equivalencia automatizada. Aceptación manual pendiente. [Evidencia](GUI_VALIDATION.md#5e3--gráficos-categóricos-en-jamovi) |
| 5F | Auditar la equivalencia acumulada, las suites, la API pública y EN/ES/CA | Cerrada técnicamente tras la revisión independiente de la ejecución local de `68984e9`. Fase 5 cerrada por equivalencia automatizada para `b2cc623`. [Resultados](REPORT.md#5f--cierre-técnico-y-equivalencia-acumulada) |
| Aceptación manual 5A–5E | Validación acumulada de `b2cc623` | 5 PASS interactivos, 11 PASS y 4 FAIL visuales. Incidencias preexistentes confirmadas. Cierre condicionado aprobado por el mantenedor. Integrada por avance rápido desde `2b1d7b7` hasta `a4120f9`. F6-05 y F6-08 recogen las incidencias. [Resultados](GUI_VALIDATION.md#resultado-final-comunicado-por-el-mantenedor) |
| 6A | F6-01 y F6-02 | Implementación autorizada y comprobaciones rápidas completas. Cierre técnico aprobado tras revisión independiente. Corrida local 33 PASS, 0 FAIL, 0 pendientes en 3 min 28 s. Aceptación visual acumulada pendiente. |
| 6B | F6-03 y F6-04 | Cierre técnico confirmado en `1cfb823`. 12 PASS, 0 FAIL, 0 pendientes. Se conserva la limitación aceptada de F6-03. Aceptación visual aplazada al cierre acumulado. |
| 6C | F6-05 y F6-06 | Cierre técnico en `459edb6`. Validación independiente de `6C-local-r7` con 39 PASS y equivalencia numérica estricta. Aceptación visual aplazada al cierre acumulado. |
| 6D | F6-07 y F6-08 | Implementación y publicación del checkpoint autorizadas. Pruebas focalizadas verificadas. Validación Linux y aceptación manual pendientes. |

El mantenedor autorizó integrar GUI-2 en `task/5-refactoring`, aceptar 5A por equivalencia automatizada e implementar, verificar y publicar 5B.1 en esa rama.

Tras la aprobación independiente de 5B.1, el mantenedor autorizó ejecutar y publicar 5B.2 en `task/5-refactoring`.

Tras la aprobación independiente de 5B.2, el mantenedor autorizó compilar `497e15d` en un worktree separado, ejecutar 5B.3 en perfiles aislados, guardar la evidencia sintética en Dropbox y publicar el informe y la infraestructura en `task/5-refactoring`.

El mantenedor autorizó cerrar 5B por equivalencia automatizada tras la revisión independiente de `958aa3e`, e implementar, verificar y publicar exclusivamente 5C.1 en `task/5-refactoring`.

El mantenedor autorizó retomar y publicar exclusivamente la auditoría 5C.2 en `task/5-refactoring`, reutilizando las comprobaciones satisfactorias.

Tras la aprobación independiente de 5C.2, el mantenedor autorizó compilar `8818d5a` en un worktree separado, ejecutar perfiles aislados, guardar las evidencias en Dropbox y publicar 5C.3 en `task/5-refactoring`.

El mantenedor autorizó cerrar 5C por equivalencia automatizada tras la revisión independiente de `a34022f`, e implementar, verificar y publicar exclusivamente 5D.1 en `task/5-refactoring`.

Tras aprobar la revisión independiente de `0afdc6e`, el mantenedor autorizó exclusivamente 5D.2 en `task/5-refactoring`, con archivo de evidencias en Dropbox y publicación documental. [Evidencia de 5D.2](REPORT.md#5d2--auditoría-de-equivalencia-en-r)

Tras aprobar 5D.2 en `e7caa28`, el mantenedor autorizó exclusivamente 5D.3, incluidos la compilación aislada, el guardado y reapertura de un OMV sintético, el archivo de la evidencia en Dropbox y el checkpoint documental en `task/5-refactoring`. Tras revisar `68a6c46`, el mantenedor aprobó 5D.3 documentalmente, cerró 5D por equivalencia automatizada y autorizó exclusivamente planificar 5E y publicar el checkpoint documental. La inspección visual humana y la aceptación manual de 5D permanecen pendientes. Esta autorización de 5D no incluía la ejecución de 5F ni la integración. [Evidencia de 5D.3](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi) · [Plan de 5E](NEXT_TASK_REVIEW.md#5e--inicialización-y-preparación-de-gráficos-de-categorical-data)

Tras revisar `6c5e44e`, el mantenedor aprobó el plan y autorizó exclusivamente implementar, verificar y publicar 5E.1 en `task/5-refactoring`, incluida la conservación de evidencia en Dropbox. El candidato es `b2cc623`. [Evidencia de 5E.1](REPORT.md#5e1--equivalencia-inicial-de-gráficos-categóricos)

Tras revisar `b2cc623` y `86dd04c`, el mantenedor aprobó 5E.1 y autorizó exclusivamente ejecutar y publicar 5E.2, con evidencias en Dropbox. La adaptación de la prueba de `Image$mode` quedó en una copia de auditoría. La aprobación independiente de `5043619` condicionó 5E.2 a la corrección de pruebas. El mantenedor autorizó ese ajuste y 5E.3 una vez cumplidos los criterios. El commit `5bd42c5` los cumple. Tras la revisión técnica de `5bd42c5` y `b5910f5`, el mantenedor autorizó cerrar 5E por equivalencia automatizada y publicar el plan de 5F. 5F se completó posteriormente. La inspección visual humana, la aceptación manual y la integración siguen pendientes. [Evidencia de 5E.2](REPORT.md#5e2--auditoría-de-equivalencia-de-gráficos-categóricos)

El chequeo estático ampliado de `test-categorical-plot-theme.R` se ejecutó en ambos runtimes como parte de 5F.

5A acceptance evidence covers incomplete selections, unused levels, frequencies, percentages, totals, nominal expected counts, option transitions, and result schema and translations. See [Report](REPORT.md).

## GUI-0 y GUI-1 — Validación gráfica

- **GUI-0** — Viabilidad aprobada por ChatGPT Módulo saRa, tras revisar GitHub, Dropbox, la equivalencia seleccionada/restaurada y EN/ES/CA.
- **GUI-1** — Infraestructura para Numerical Data en perfiles aislados. Revisión técnica de `91455e0` aprobada por ChatGPT Módulo saRa. Véase GUI-2 para los escenarios bivariantes.
- **Autorización** — El mantenedor autorizó rama independiente desde `2b1d7b7`, ejecución aislada de jamovi, publicación de la infraestructura en `task/gui-validation` y conservación de evidencia sintética en Dropbox.
- **Aceptación y resultados** — Véase [validación gráfica](GUI_VALIDATION.md). La aceptación manual y cualquier integración requieren autorización específica.

## GUI-2 — Equivalencia gráfica automatizada de 5A

- **Autorización** — Infraestructura y publicación en `task/gui-validation`, compilación de `35f5be7` en worktree independiente y ejecución en perfiles desechables. El registro de pruebas se guarda en Dropbox.
- **Alcance** — Categorical Data y Ordinal Data en EN, ES y CA. Siete estados de selección por análisis, porcentajes y márgenes, niveles vacíos y esperadas nominales. Guardado y reapertura de OMV en un perfil independiente.
- **Evidencia** — [GUI-2](GUI_VALIDATION.md#gui-2--equivalencia-gráfica-de-5a) incluye resultados, hashes y la guía de revisión.
- **Aceptación** — Aprobación técnica de ChatGPT Módulo saRa y aceptación automatizada por equivalencia autorizada por el mantenedor. Pendientes la inspección visual humana y la aceptación manual.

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

## Fases 7 y 8 — Glosario y auditoría ES/CA

El mantenedor autorizó el lote conjunto y su publicación en
`task/7-8-linguistic-audit`, desde `a337156`. Implementación terminada.
Revisión independiente, validación local y aceptación manual pendientes.
La integración requiere autorización posterior. La fase 9 conserva su alcance.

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

## 2026-12-10 - saRa 1.0.1 final closure

Phase 10 completed. Version 1.0.1 published on GitHub.
Linux and Windows qualification accepted (26/26 manual checks).
jamovi submission confirmed; external review pending.
Audit response sent to Claudia.

See [Phase 10 closure](PHASE_10_CLOSURE.md),
[Release validation](RELEASE_VALIDATION.md) and
[Audit response](../../audit/AUDIT_RESPONSE_1.0.1.md).

The release tag and validated artifacts remain unchanged.


### Hito R03-B

- [x] Auditoría matemática R03-A.
- [x] Implementación predictiva R03-B.
- [x] Aceptación independiente R03-B en R/Linux.
- [ ] R03-C: recuperación certificada de residuos y energía.
- [ ] Validación global R03-D y reintegración T50.
- [ ] Cualificación nativa y multiplataforma.


### Hito R03-C.1

- [x] Especificación matemática del núcleo residual.
- [x] Implementación aislada.
- [x] Validación adversarial y racional.
- [x] Aceptación independiente R/Linux.
- [ ] R03-C.2: certificación de RSS y sigma².
- [ ] R03-C.3: integración productiva.
- [ ] Revisión de comparaciones e inferencia.
- [ ] Auditoría global y aceptación T50.


### Hito R03-C.2

- [x] Especificación matemática de energía residual.
- [x] Implementación aislada RSS y sigma².
- [x] Compatibilidad completa con C.1.
- [x] Validación racional y adversarial.
- [x] Aceptación independiente R/Linux.
- [x] R03-C.3: integración productiva en R/Linux.
- [ ] Revisión de comparaciones e inferencia.
- [ ] Auditoría global y aceptación T50.
- [ ] Cualificación nativa y multiplataforma.

### Hito R03-C.3

- [x] Integración autorizada mediante `saRa_R03-C.3_Codex.md`.
- [x] Prioridad ordinaria, recuperación certificada y paridad D65.
- [x] Reproducción técnica T50 y reejecución de los controles registrados.
- [x] Corrección autorizada R1 del FAIL de revisión. Validación de procedencia
  en D65 y cobertura permanente A0/C0 con C.3 activa.
- [x] R03-D, auditoría global. PASS técnico en R/Linux sobre `0f8ab5c`.
- [x] R03-E, aceptación formal de T50 en R/Linux. `PASS-R`, 46/46.
- [x] F2-F, revisión independiente: PASS-R/Linux.
- [x] F2-G, aceptación formal y consolidación documental.
- [ ] F3.0, diseño y ratificación previa a implementación.
