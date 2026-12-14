# Known issues and upstream limitations

- Native footnote letters skip some alphabetic markers (e.g. c,q); issue already published, URL to verify if needed. No private workaround.
- jmvcore stale table-level footnotes after setRow/deleteRows: https://github.com/jamovi/jamovi/issues/1926. Two version-specific 28.3 skips in dedicated tests; cell behavior tested before skip. 4E.4B also reproduced stale table-level footnotes on bundled 2.7.12. Re-evaluate on new versions.
- Empty selection in jmvcore select() can lose data frame row count before saRa init; one narrow 28.3 skip. The same standalone helper failure was reproduced with bundled 2.7.12 in 4E.4. The 4E.4B Wilcoxon stale-footnote finding is tracked separately. Issue proposed, NOT published.
- Table$addRow() repeated full row-key serialization gives quadratic serialization count. Isolated benchmark at 500 keys ~5.048s vs .021s for incremental serialization; not a whole-table speedup. Draft issue title “Slow performance when adding rows to large tables in jmvcore”, NOT published. Check local draft/audit, do not claim a file exists without verification. No monkey patch.
- F4-08 panel scroll persists, particularly high cardinality, also observed in native jamovi. saRa without frequencies passed differential tests, with frequencies failed; native plots-only and frequencies+plots failed. Non-blocking, no proven causal link to addRow or real GUI performance improvement. Preserve validated frequency optimizations.
- Direct standalone protobuf restoration probe blocked by RProtoBuf_new unavailable; GUI OMV tests passed, not evidence of internal instance reuse. Do not add dependency as workaround.
- Flatpak deployment metadata reports 2.7.27. The jamovi executable and jmvtools both report 2.7.30. The bundled jamovi jmvcore is 2.7.12 and the local R environment uses 28.3. Record each reading with its source.
- System Node 12.22.9 cannot load the existing frequency-selector test’s `node:assert/strict` import. Node 16.14.2 bundled with jmvtools passed all 34 assertions at the phase 4 close.
- F4E.4-06 (design pending) — Categorical Data retains a selected column after nominal-to-ordinal conversion, while its supplier offers nominal columns only. Explicit admission of ordinal variables awaits a design decision.
- F6-01 through F6-07 — Terminology and presentation, including unifying initial analysis states. See [Roadmap](ROADMAP.md).
- Phase 9 — Cross-platform audit, including Windows and bundled runtime compatibility.

## Resolved in phase 4

| Finding | Resolution and manual evidence |
| --- | --- |
| F4E.4-01 | Mixed Data handles empty and unused groups. Scored checks passed in 4E.5F. |
| F4E.4-02 | Wilcoxon listwise deletion excludes incomplete pairs from case selection. Passed in 4E.5F. |
| F4E.4-03 | Removing all Wilcoxon pairs hides the table and clears old tie notes from saRa output. Passed in 4E.5F. The upstream footnote cache issue remains open. |
| F4E.4-04 | Mann–Whitney direction notes follow their individual options. Passed in 4E.5F. |
| F4E.4-05 | Distribution bounds apply to active families. Passed in 4E.5F. |
| F4E.4-07 | Ordinal Data aligns numeric-only results with storage, including mixed selections. Storage and preference transitions passed in 4E.5H. |
| F4E.5-01 | Mixed Data provides translated plots for empty grouped selections and preserves valid observed groups. Validated in 4E.5H. |
| F4E.5-02 | Ordinal Data fills statistic-label cells in rebuilt tables. Validated in 4E.5H. |
| F4E.5-03 | Rebuilt Ordinal Data and Wilcoxon titles are localized. Validated in 4E.5I with 6/6 PASS. |

All listed fixes are integrated in `maintenance/1.0.1`. Earlier findings F4E-01–04 were closed after 4E.2D. See [Report](REPORT.md) for evidence.

## Cierre de fase 9

- F9-03 resuelta para el intercambio auditado con el JMO nativo de Windows.
  Se recuperaron los ocho límites Wilcoxon de los dos OMV recalculados.
  Cada plataforma requiere su propio JMO.
- F9-01, textos persistidos al cambiar de idioma, y F9-02, diferencia entre
  títulos de análisis y resultados de Categorical Data, son no bloqueantes.
  La revisión de F9-02 queda prevista para 1.1.0.
- Automatizador Windows, ejecución integral diferida y no bloqueante:
  importación de `fcntl`, dependencia Pillow sin documentar y problema
  de acceso a objetos Git entre cuentas. [Seguimiento](WINDOWS_AUTOMATIZADOR.md)

## saRa 1.1.0 · F2-A1.5 (14 December 2026)

- A-02 (HIGH, open): a replacement physical column with the same name can
  be accepted by the experimental binding. Mandatory F2-B acceptance gate.
- D-01 / D-02 (open): production editing API, atomicity and preview validity
  must be qualified in F2-B. No automatic transfer of experimental protobuf override.
- D-04 (open): production resource budgets and guards, F2-C/D/E.
- E-01 / E-02 (open): actionable localized binding errors and warnings,
  implementation F6 and verification F8.
- B-05 (resolved): physical deletion of X independently verified in P15.
- B-04 (open, auxiliary infrastructure only): X11 identification in agent
  v0.1.6/v0.1.6.1; frozen, not a product acceptance blocker.

See [F2-A1 closure](1.1.0/PHASE_F2A1_CLOSURE_1.1.0.md).
