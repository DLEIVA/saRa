# Development tasks

Use this queue with [Status](STATUS.md), [Roadmap](ROADMAP.md) and [Validation](VALIDATION.md). Record the priority, state, scope, dependencies, acceptance criteria and explicit authorizations for each task.

## Phase 0C — Shared coordination workflow

- **Priority and state** — Coordination protocol established in this documentation revision.
- **Objective** — Coordinate local Codex development and review in ChatGPT Módulo saRa using documents published on GitHub.
- **Dependencies** — SSH authentication and direct GitHub reading from ChatGPT verified and approved.
- **Authorization** — Documentation-only commit and SSH push to `maintenance/1.0.1` explicitly approved.
- **Acceptance** — Review the documentation for consistency and public disclosure, publish the documentation-only commit, then verify matching local HEAD, tracking and live remote hashes and a clean tree.

## 4E.2B — Global UI and YAML audit fixes

- **Priority and state** — Next maintenance task, implementation pending maintainer authorization. 4E.1 inventory and 4E.2A source inspection are complete.
- **Objective** — Address the audited YAML scalar, file-ending and UI enablement findings while preserving identifiers, selections and statistical results.
- **Dependencies** — Check actual source and native compiler behavior. Use the approved baseline and installed toolchain. Verify the active jamovi runtime before manual validation.
- **Authorization** — Baseline reproduction approved. Implementation, scope expansion, work branch, candidate commit and push, module installation, and integration each require applicable maintainer approval. Manual jamovi validation is performed and accepted by the maintainer.

### Proposed implementation

The initial batch covers 18 edits across 11 YAML files, excluding tests and generated files from that count.

1. Quote `name: n` and `title: N` in the `.a.yaml` files for numsummary, ordsummary and bivmix (six edits).
2. Quote literal `content: .` in `umw.r.yaml` (two) and `wilcoxt.r.yaml` (one). Verify that generated results preserve the intended behavior.
3. Add a final LF to `bivcat.u.yaml`, `discvars.u.yaml` and `testnorm.u.yaml` (three edits).
4. Enable bootstrap `numR` in `umw.u.yaml` with `(boot && (ciMedians || plots))` and in `wilcoxt.u.yaml` with `(boot && (ciMediansps || plotsps))`. Verify nested parent controls and native expression grammar. If unsupported, stop and propose a native alternative.
5. Enable `xrows` and `xcols` in `bivcat.u.yaml` with `(barplot || mosaicplot)` and in `bivord.u.yaml` with `(barplot || heatmap || alluvial)`. Verify the plot uses against the R render functions and preserve selection values when disabled.

F4E-01 also requires reviewing the corresponding UI control `name: n` scalars and three additional unquoted result declarations `title: N` (two in `umw.r.yaml` and one in `wilcoxt.r.yaml`) for YAML 1.1 ambiguity and native compiler behavior. Record the findings and obtain approval before making edits beyond the initial batch.

The Phase 0C read-only check found `name: 'n'` already quoted in all three corresponding `.u.yaml` files and confirmed the three additional unquoted result titles. Native compiler behavior remains to be verified in 4E.2B.

### Acceptance criteria

- Audit semantic diffs, generated results and catalogue extraction. Run native prepare and build, dedicated regression tests and the full automated checks in [Validation](VALIDATION.md). Preserve statistical results and existing option/result identifiers.
- Prepare and record manual checks for bootstrap in exact and bootstrap modes with medians only, plot only, neither and HL only. Verify nested control enablement and replicate value retention across toggles.
- Check orientation controls with each applicable bar, mosaic, heatmap and alluvial plot selected alone and with none selected. Verify selection retention when controls are disabled.
- Verify EN, ES and CA and unchanged statistical results. Record the runtime, dataset, actions, expected results and observed PASS/FAIL/NA. Obtain maintainer acceptance before integration.

The later sequence is 4E.3 visual consistency, 4E.4 selection and edge cases, 4E.5 fixes and 4E.6 closure.
