# Development status — handoff, 2026-12-01

Repository DLEIVA/saRa. Base release v1.0.0, c94720b9640e21bed63f0f031fe55c97c4a37393, accepted for the jamovi library (publication not independently checked). The approved baseline audit covered `maintenance/1.0.1` at commit `5f91c10087d5e5557f39a9a83c555442ca6213c1`. Metadata still 1.0.0 intentionally until release preparation. `feature/regression` remains at the release base; do not merge obsolete historical translations branches.

Completed maintenance checkpoints: f2c832f cleanup; e8394a9 palettes; cdb2db5 native footnotes; d61fa50 LF policy; abfd8e6 native translation API; 7fe87a6 message registry removal; 24d8e65 dynamic templates; 86dcf33 catalogues; e32dc13 historical translation recovery; 53badbf i18n audit; b6c7584 UI setup; 1580ed8 multilingual layout; 5f91c10 frequency updates. Approved R baseline across 31 tracked testthat files: 2985 PASS, 0 FAIL, 0 WARN and 3 documented SKIP. The frequency-selector test passed 22 JavaScript assertions with Node 16.14.2 bundled with jmvtools. System Node 12.22.9 cannot load the test’s `node:assert/strict` import. See [Validation](VALIDATION.md) and [Known issues](KNOWN_ISSUES.md). Phase 4D verified filtering/weights (10/10) and OMV/EN/ES/CA (6/6); scroll problem remains. No demonstrated real-GUI performance gain. Experimental checks 1183/1183 in same-instance frequency helpers. Do not conflate these with GUI tests.

## Coordination handoff

Phase 0C establishes the shared workflow in [AGENTS.md](../../AGENTS.md). ChatGPT Módulo saRa can consult the development documents published directly on GitHub. See [Tasks](TASKS.md) for authorization and priority, and [Report](REPORT.md) for the latest technical evidence.

## Pending maintainer authorization for 4E.2B
4E.1 inventory: 12 analyses, 334 options, 559 UI nodes, 207 result nodes. 4E.2A source inspection completed. Proposed edits NOT applied at last read-only audit. Verify actual source and native compiler behavior before changes:
1. Quote `name: n` and `title: N` in numsummary, ordsummary, bivmix .a.yaml (6 edits). Review corresponding UI name scalars for YAML 1.1 ambiguity too; report extra scope before editing. The F4E-01 review also covers three additional unquoted `title: N` result declarations, two in `umw.r.yaml` and one in `wilcoxt.r.yaml`. These are outside the 18 proposed edits pending review.
2. Quote literal `content: .` in umw.r.yaml (2) and wilcoxt.r.yaml (1), verifying generated results preserve intended behavior.
3. Add final LF in bivcat.u.yaml, discvars.u.yaml, testnorm.u.yaml (3).
4. Bootstrap numR enable in umw.u.yaml: `(boot && (ciMedians || plots))`; wilcoxt.u.yaml: `(boot && (ciMediansps || plotsps))`. Verify nested parent control and expression grammar; if expression not supported, report and propose native alternative.
5. xrows/xcols enable in bivcat.u.yaml `(barplot || mosaicplot)`; bivord.u.yaml `(barplot || heatmap || alluvial)`. R render functions confirm these plot uses. Preserve selection values when disabled.
Expected initial scope 18 edits across 11 YAML files, excluding tests/generated files. The baseline reproduction is approved. Verify the active jamovi runtime before future GUI validation. Audit semantic diffs and run native prepare/build and automated tests. The maintainer performs manual jamovi validation. Candidate publication and integration require the separate approvals in [AGENTS.md](../../AGENTS.md). Then 4E.3 visual consistency, 4E.4 selection/edge cases, 4E.5 fixes, 4E.6 closure.

Baseline toolchain: R 4.6.2, local jmvcore 28.3, jmvtools 28.4, testthat 3.3.2, devtools 2.5.2 and yaml 2.3.12. Flatpak metadata reports 2.7.27, while the jamovi executable and jmvtools report 2.7.30. The jamovi runtime includes jmvcore 2.7.12. Record both jamovi version readings in future validation. Windows compatibility pending phase 9 (R 4.5.2, jamovi 2.7.14 previously).
