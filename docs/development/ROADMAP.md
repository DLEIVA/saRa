# Roadmap

## 1.0.1 maintenance
1. Cleanup unused regression helper, imports and references (done).
2. Native plot palettes and native table footnotes (done).
3. Native i18n, dynamic templates, Spanish/Catalan catalogue recovery and technical audit (done).
4. UI and behavior (closed in 4E.6): A inventory, B dependencies, C layout, D frequency updates and E global audit. Linux acceptance and fast-forward integration are recorded in [Report](REPORT.md). F4-08 panel scroll persists and phase 4D has no demonstrated GUI performance gain. F4E.4-06 remains a design decision about explicitly admitting ordinal variables in Categorical Data. Upstream issues remain tracked in [Known issues](KNOWN_ISSUES.md).
5. Refactorización desde `2b1d7b7`, cerrada técnicamente por equivalencia automatizada para `b2cc623`. Corrida interactiva 5/5 PASS e inspección visual 11 PASS y 4 FAIL. Propuesta de cierre condicionado por incidencias preexistentes F6-05 y F6-08, pendiente de decisión del mantenedor.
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
6. Terminología y presentación (F6-01–07 abiertos). [Plan general aprobado](NEXT_TASK_REVIEW.md#fase-6--terminología-y-presentación). [Inventario y criterios aprobados](PHASE_6_INVENTORY.md). Implementación pendiente de autorización. Alcance: title case result/group headings, sentence case controls/columns, consistent Goodman–Kruskal, Somers’ d, Theil’s U, box plot, negative binomial, geometric SD; clarify f statistic, SP50/SP80, Spearman rho, typos. Effective median CI display up to two decimals without redundant zeros, retain full precision and consistent MW/Wilcoxon headers/notes/plots. Preserve newline in Lorenz unavailable reason. Fix incorrect t-test wording in Wilcoxon pairs description. Review NaN presentation without changing statistical meaning.
   - F6-05 — Unify initial analysis states so the title appears first and pertinent results are added when available.
   - F6-06 — Omit normality notes when no variables or pertinent results are present.
   - F6-07 — Remove unnecessary blank space and review translated titles and messages in distribution error states.
   - F6-08 — Ajustar los mensajes gráficos al ancho disponible con saltos de línea y validar EN/ES/CA. El recorte del pie de t(1) en ES se reproduce en la referencia archivada.
7. Spanish linguistic audit.
8. Catalan linguistic audit.
9. Full cross-platform audit, including bundled jamovi jmvcore vs development version, OMV and all languages.
10. Version bump/release after approval; retain v1.0.0 immutable.

## 1.1.0 feature/regression
Independent Linear Regression analysis, not an add-on. Use the hybrid development workflow with expensive deterministic checks run from the Linux terminal. Integrate validated maintenance changes after 1.0.1. Preserve existing regression helper/tests on feature branch until reviewed. OLS model builder with main terms, interactions, raw/orthogonal polynomials, natural/B splines, blocks and formula display; model fit, coefficients/CIs, global and joint tests, block comparisons. Diagnostics: RESET, Shapiro/Lilliefors/AD, BP/Koenker/GQ/HMC (confirm specifications), multi-lag DW/bootstrap, automatic ACF, residual vs fitted, QQ, scale-location, leverage/Cook, influence table and independent influence plot (leverage vs externally studentized residual, Cook area, guides and IDs). Bootstrap defaults not finalized (earlier 5000; later proposal 999 editable). Full EN/ES/CA and native APIs. Confirm detailed statistical methods before implementation.

## Validación gráfica

GUI-0 aprobada como prueba de viabilidad. GUI-1 superó la revisión técnica en su rama independiente. GUI-2 compara los builds estable y 5A en los dos análisis bivariantes. Véase [validación gráfica](GUI_VALIDATION.md) para resultados y revisión pendiente.
