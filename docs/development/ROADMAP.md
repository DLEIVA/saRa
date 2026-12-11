# Roadmap

## 1.0.1 maintenance
1. Cleanup unused regression helper, imports and references (done).
2. Native plot palettes and native table footnotes (done).
3. Native i18n, dynamic templates, Spanish/Catalan catalogue recovery and technical audit (done).
4. UI and behavior (closed in 4E.6): A inventory, B dependencies, C layout, D frequency updates and E global audit. Linux acceptance and fast-forward integration are recorded in [Report](REPORT.md). F4-08 panel scroll persists and phase 4D has no demonstrated GUI performance gain. F4E.4-06 remains a design decision about explicitly admitting ordinal variables in Categorical Data. Upstream issues remain tracked in [Known issues](KNOWN_ISSUES.md).
5. Refactorización desde `2b1d7b7`, cerrada técnicamente por equivalencia automatizada para `b2cc623`. Corrida interactiva 5/5 PASS e inspección visual 11 PASS y 4 FAIL. Cierre condicionado aprobado e integrado. Las incidencias preexistentes se trasladan a F6-05 y F6-08.
   - 5A — Shared nominal and ordinal contingency-table constructor. Aceptada por equivalencia automatizada.
   - 5B.1 — Separar cálculo, presentación, notas y preparación de gráficos ordinales. Equivalencia inicial verificada en R local.
   - 5B.2 — Auditoría de equivalencia estadística completada para `497e15d`.
   - 5B.3 — Validación gráfica completada y 5B cerrada por equivalencia automatizada. Pendientes la inspección visual humana y la aceptación manual en jamovi.
   - 5C.1 — Descomposición de Wilcoxon. Equivalencia inicial verificada en R local.
   - 5C.2 — Auditoría de equivalencia completada para `8818d5a`.
   - 5C.3 — Validación gráfica completada y 5C cerrada por equivalencia automatizada. Pendientes la inspección visual humana y la aceptación manual en jamovi.
   - 5D.1 — Refactorización de distribuciones continuas. Equivalencia inicial verificada en R local.
   - 5D.2 — Auditoría de equivalencia en R local e integrado completada y aprobada documentalmente en `e7caa28` para `02520b6`.
   - 5D.3 — Validación gráfica aprobada documentalmente en `68a6c46`. 5D cerrada por equivalencia automatizada para `02520b6`. Inspección visual humana y aceptación manual pendientes.
   - 5E — Inicialización y preparación de gráficos de Categorical Data (`catSummary`). Cerrada por equivalencia automatizada para `b2cc623`. [Plan para revisión](NEXT_TASK_REVIEW.md#5e--inicialización-y-preparación-de-gráficos-de-categorical-data).
     - 5E.1 — Refactorización en `b2cc623` con equivalencia inicial verificada en R local. Revisión independiente aprobada en `86dd04c`. Aceptación manual pendiente.
     - 5E.2 — Auditoría ejecutada en R local e integrado. Equivalencia funcional exacta y preparación nativa verificada. Aprobación condicionada satisfecha con `5bd42c5` y las suites completas de ambos entornos.
     - 5E.3 — Validación gráfica y de persistencia ejecutada en jamovi EN/ES/CA. Revisión técnica aprobada. Pendientes inspección visual humana y aceptación manual.
     - Plan aprobado en `6c5e44e`. Tras aprobar 5E.1 en `86dd04c`, se autorizó y ejecutó 5E.2. 5E.3 quedó autorizada tras verificar la corrección de pruebas de 5E.2.
   - 5F — Auditoría integrada y ampliación del chequeo estático a las funciones auxiliares extraídas. [Plan técnico aprobado](NEXT_TASK_REVIEW.md#5f--auditoría-integrada-de-la-fase-5). Ejecución híbrida local aprobada técnicamente: 15 unidades verificadas. [Informe](REPORT.md#5f--cierre-técnico-y-equivalencia-acumulada).
6. Terminología y presentación. Cierre condicionado aprobado
   para `207a710`. Validación automatizada acumulada: 96 PASS,
   0 FAIL, dentro del alcance revisado.
   - 6A — F6-01 y F6-02: 33 PASS.
   - 6B — F6-03 y F6-04: 12 PASS.
   - 6C — F6-05 y F6-06: 39 PASS.
   - 6D — F6-07 y F6-08: 12 PASS.
   - Aceptación visual favorable dentro del alcance comprobado.
   - F6-03: formato numérico nativo aceptado.
   - F6-08: redimensionamiento exhaustivo pendiente en fase 9.
   - Homogeneización terminológica ES trasladada a fase 7.
   - Véase [Report](REPORT.md) y [Validation](VALIDATION.md).

7. Auditoría lingüística ES cerrada y aceptada junto con la fase 8.
8. Auditoría lingüística CA cerrada y aceptada junto con la fase 7. [Glosario](TERMINOLOGY.md) · [Cierre](#fases-7-y-8--cierre-aprobado-2026-12-07)
9. Auditoría final multiplataforma para `8fd469f`. 9A–9C aceptadas en Linux dentro del alcance evaluado. 9D y 9E cerradas con aceptación del mantenedor. [Matriz y sesión Windows](CIERRE_9D_9E_Y_RELEASE_1.0.1.md)
10. Preparación 1.0.1 completada y fase 10 abierta. Cualificación y publicación pendientes. Conservar inmutable el tag `v1.0.0`. [Lista final](CIERRE_9D_9E_Y_RELEASE_1.0.1.md#fase-10--procedimiento-y-lista-final).

## 1.1.0 feature/regression

El [plan vigente de 1.1.0](1.1.0/ROADMAP_1.1.0.md) incorpora las decisiones de Fase 0.

### Propuesta histórica anterior a Fase 0

Independent Linear Regression analysis, not an add-on. Use the hybrid development workflow with expensive deterministic checks run from the Linux terminal. Integrate validated maintenance changes after 1.0.1. Preserve existing regression helper/tests on feature branch until reviewed. OLS model builder with main terms, interactions, raw/orthogonal polynomials, natural/B splines, blocks and formula display; model fit, coefficients/CIs, global and joint tests, block comparisons. Diagnostics: RESET, Shapiro/Lilliefors/AD, BP/Koenker/GQ/HMC (confirm specifications), multi-lag DW/bootstrap, automatic ACF, residual vs fitted, QQ, scale-location, leverage/Cook, influence table and independent influence plot (leverage vs externally studentized residual, Cook area, guides and IDs). Bootstrap defaults not finalized (earlier 5000; later proposal 999 editable). Full EN/ES/CA and native APIs. Confirm detailed statistical methods before implementation.

## Validación gráfica

GUI-0 aprobada como prueba de viabilidad. GUI-1 superó la revisión técnica en su rama independiente. GUI-2 compara los builds estable y 5A en los dos análisis bivariantes. Véase [validación gráfica](GUI_VALIDATION.md) para resultados y revisión pendiente.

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
