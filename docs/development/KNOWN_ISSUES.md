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

## M6 definitive closure (2026-12-21)

### M6-OBS-01 — INFO

pkgload resource resolution limitation.
Installed native translation qualified in both R/Linux runtimes.
Native GUI/JMO qualification remains M9.

### M6-OBS-02 — INFO

Integrated state observed before the definitive transfer attempt.
Exact originating operation not established.
35 authorized hashes, 288 unchanged files, original modes and backups verified.
No remaining content discrepancy.

Eight historical gettext header warnings remain unchanged in type.

M6-OPEN-01 through M6-OPEN-05 remain open for M9.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M6.4-D-20261221-110307

## M8 definitive closure (2026-12-21)

### M8-OBS-01 — INFO / DEFERRED

Possible ordinal admission in categorical analyses is deferred to future functional development by M8-D01.

Not a maintenance release blocker.

Current selector behavior preserved.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M8-CLOSURE-20261221-111234


## M11 closure and COD-PUB-01 (2026-12-27)

LOW-01 and LOW-02 CLOSED_R_LINUX. C3-OBS-01 CLOSED_CONDITIONAL_R_LINUX. RQ-OBS-01 LOW nonblocking; RQ-OBS-02 closed; RQ-OBS-03 LOW open nonblocking. C08-OBS-01/02 and G05-OBS-01 LOW nonblocking. M10-B-G remains outside qualified scope.
