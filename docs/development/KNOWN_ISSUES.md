# Known issues and upstream limitations

- Native footnote letters skip some alphabetic markers (e.g. c,q); issue already published, URL to verify if needed. No private workaround.
- jmvcore stale table-level footnotes after setRow/deleteRows: https://github.com/jamovi/jamovi/issues/1926. Two version-specific 28.3 skips in dedicated tests; cell behavior tested before skip. 4E.4B also reproduced stale table-level footnotes on bundled 2.7.12. Re-evaluate on new versions.
- Empty selection in jmvcore select() can lose data frame row count before saRa init; one narrow 28.3 skip. The same standalone helper failure was reproduced with bundled 2.7.12 in 4E.4. The 4E.4B Wilcoxon stale-footnote finding is tracked separately. Issue proposed, NOT published.
- Table$addRow() repeated full row-key serialization gives quadratic serialization count. Isolated benchmark at 500 keys ~5.048s vs .021s for incremental serialization; not a whole-table speedup. Draft issue title “Slow performance when adding rows to large tables in jmvcore”, NOT published. Check local draft/audit, do not claim a file exists without verification. No monkey patch.
- F4-08 panel scroll persists, particularly high cardinality, also observed in native jamovi. saRa without frequencies passed differential tests, with frequencies failed; native plots-only and frequencies+plots failed. Non-blocking, no proven causal link to addRow or real GUI performance improvement. Preserve validated frequency optimizations.
- Direct standalone protobuf restoration probe blocked by RProtoBuf_new unavailable; GUI OMV tests passed, not evidence of internal instance reuse. Do not add dependency as workaround.
- F6 presentation: CI precision, Lorenz newlines, Wilcoxon description, NaN display. See ROADMAP.
- Flatpak deployment metadata reports 2.7.27. The jamovi executable and jmvtools both report 2.7.30. The bundled jamovi jmvcore is 2.7.12 and the local R environment uses 28.3. Record each reading with its source.
- System Node 12.22.9 cannot load the existing frequency-selector test’s `node:assert/strict` import. Node 16.14.2 bundled with jmvtools passed all 22 assertions.
- F4E.4-01 (saRa) — Mixed Data raises a generic subscript error when no grouping values are observed, including a zero-row dataset.
- F4E.4-02 (saRa) — Under listwise deletion, a half-filled Wilcoxon pair can exclude rows for a valid pair.
- F4E.4-03 (saRa result visibility and jmvcore cache) — Removing all Wilcoxon pairs leaves the table and old tied-pair footnote. The public table API reproduces cache persistence with zero rows.
- F4E.4-04 (saRa) — Mann–Whitney shows the combined superiority and rank-biserial note even with both options off.
- F4E.4-05 (saRa option declarations and jmvcore validation) — Bounds on inactive distribution parameters can block valid distributions during option validation.
- F4E.4-06 (design pending) — Categorical Data retains a selected column after nominal-to-ordinal conversion, while its supplier offers nominal columns only.
- F4E.4-07 (saRa) — Ordinal Data can retain numeric results after numeric-to-text conversion. Result eligibility and calculation can diverge from client controls.

- F4E.5-01 (saRa) — Mixed Data plots were blank when the selected variable and grouping variable had no valid observations together. 4E.5G adds a translated message to each requested plot family and preserves plots for observed groups alongside unused levels. Validated in Linux 4E.5H on `9731cee`.
- F4E.5-02 (saRa) — Ordinal Data rebuilt the statistics table without statistic labels in jamovi. 4E.5G creates the result row before adding the first eligible column so the public API populates the label cells. Validated in Linux 4E.5H on `9731cee`.
- F4E.5-03 (saRa, low priority) — The rebuilt Ordinal Data statistics table and Wilcoxon main table retain their source titles in ES and CA because reconstruction follows native result localization. 4E.5I applies the existing catalogue entries to the replacement tables through the public analysis and result APIs. Pending manual title validation.


The maintainer passed the scored 4E.5F Linux checks for F4E.4-01–05. The Ordinal Data storage behavior in F4E.4-07 retained the expected calculations and preferences, and the three checks failed on the common label regression F4E.5-02. F4E.4-06 and the upstream issues remain open. See [Report](REPORT.md) for evidence and acceptance checks.
