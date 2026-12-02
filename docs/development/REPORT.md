# Latest technical report

## 4E.4 — Selection, initial states and edge cases (2026-12-02)

- **Code and runtime** — Audited `ff82ebe171632974d36aca389121fb944390abf3` on `maintenance/1.0.1`. Local HEAD, tracking and live GitHub refs matched, and the checkout was clean. The historical branch matched `191a961` locally and remotely. All 881 installed files matched the approved archive. Ran source probes in Git 2.34.1's isolated archive with R 4.6.2, jmvcore 28.3 and yaml 2.3.12. Ran the same R matrix against installed saRa in the active Flatpak with R 4.5.0 and explicitly selected the bundled jmvcore 2.7.12. Flatpak metadata reports 2.7.27.
- **Existing coverage reused** — Reviewed the 32 testthat files by scope, focusing on interface dependencies, frequency ranges and tables, rank analyses, normality and distribution boundaries, plus the 22 existing JavaScript supplier assertions. Used accepted 4D filtering, weighting and OMV coverage, 4E.2D UI bindings and 4E.3 visual validation. The full suite and the accepted checks were not rerun.
- **YAML** — 12/12 analysis schemas passed cross-checks of analysis, interface and result names, empty selector defaults, single-slot targets and paired slots. Both distribution panels have no variable selector and map each listed distribution to a radio control, with Normal and Binomial as their respective defaults.
- **JavaScript** — 86 focused assertions passed with bundled Node 16.14.2 and control doubles. Checked nominal supplier idempotence, ordinal measure/storage type changes, dependent percentile and plot controls and retention of selections and toggle values.
- **R** — 53 calls per runtime across all 12 analyses, with 35 returns and 18 errors in each. These counts describe observed outcomes, including the Wilcoxon incorrect return below. Of the 18 errors, 10 were the same upstream empty-selection error, two were the Mixed Data defect and six were guarded rejections (no complete observations, unordered variables, unsupported infinity or one observed Mann–Whitney group). No warnings were emitted. The matrix covered empty and partial arguments, one complete observation, self-selection, all-missing or zero-row input, incomplete pairs, distribution defaults and fresh valid calls after edge cases. Two additional local probes confirmed input rejection for zero Normal scale and out-of-range Binomial probability. Fresh calls exercise the R entry point. The manual checklist covers recovery within a live analysis.

### Functional findings

| Finding | Severity | Reproduction and origin |
| --- | --- | --- |
| 4E.4-01 | Medium | Reproduced in both R runtimes. In Mixed Data select a valid numeric column and a factor with declared levels but every value missing, or pass a zero-row dataset with both columns selected. saRa raises `subscript out of bounds` in `.populateIndicesTableNum()` while indexing group statistics. A fresh call with an observed group returns. GUI exposure and same-session recovery await confirmation. |
| 4E.4-02 | High | Reproduced in both R runtimes. In paired Wilcoxon with listwise deletion, use a complete pair and add a half-filled pair whose selected column is all missing. The first pair has a finite statistic alone and NaN with the half-filled pair. saRa gathers columns from all pairs before listwise deletion and skips incomplete pairs later. Observed through the R entry point. Whether a half-filled row is submitted during a jamovi session remains to be checked. |
| Known empty selection | Medium in the public R path | Reproduced on both jmvcore versions in all 10 variable-based calls with an explicitly empty selection. Standalone `jmvcore::select(iris, character())` produces the same `invalid 'row.names' length` error, independently of saRa. GUI session impact is unverified. Keep the existing 28.3 test skip scope. |

The two saRa implementation files are identical between `05f04b2` and `ff82ebe`. F4-08, native footnote issues and the other upstream limitations remain in [Known issues](KNOWN_ISSUES.md). The Wilcoxon help text that says “t-test” is a terminology issue already in phase 6. The loss of observations in 4E.4-02 is a functional issue.

### Remaining manual jamovi checks

1. **Empty to valid and back.** In each of the 10 variable-based analyses, open with nothing selected, add a valid selection, remove the last required input, then re-add it in the same instance. Check for a usable waiting state, no engine error or stale results, and restored results. For the two distribution panels, clear the currently selected distribution's required numeric field and restore it. Check the client handles the temporary blank and refreshes the results.
2. **Live variable metadata.** With Nominal and Ordinal Summary open, change a selected column's measurement type in the data editor. Compare the supplier and selection shown by jamovi. For a selected ordinal column, change numeric storage to text and back and verify the dependent controls update, retaining saved option values when available again.
3. **Mixed Data.** With an analysis already producing results, switch to a grouping factor whose labels exist but whose values are all missing, then restore the valid group. Record the displayed error or empty state and whether the same analysis recovers.
4. **Paired Wilcoxon.** With listwise deletion selected and one valid pair, add an all-missing numeric variable to one slot of a second pair. Check whether jamovi submits the half-filled row and changes the first pair's statistic. Remove the half-filled row and check recovery. Record the effect before and after the edit.

Record Linux jamovi version, action and PASS/FAIL/NA. For unexpected results, record the input, message and recovery behavior. Visual, translation and numerical checks already accepted in earlier phases do not need repeating.

## 4E.2B integration and 4E.2D acceptance (2026-12-02)

- **Code reference** — `maintenance/1.0.1` advanced by fast-forward from `05f04b24e73ff88e7478a50a3079b7771d8fc4d8` to `191a9618464aa23d0f506fb97208b535d72fd13a`. Before integration, candidate and maintenance refs matched their corresponding tracking and live GitHub refs. The work tree was clean. The historical branch `task/4e-ui-dependencies` points to the accepted candidate.
- **Manual jamovi acceptance** — The maintainer reported 23/23 PASS in Linux with no incidents. Preparation and synchronization 2/2, Mann–Whitney 4/4, Wilcoxon 4/4, Bivariate Categorical 4/4, Bivariate Ordinal 5/5, and EN/ES/CA and statistical results 4/4. The maintainer also approved the independent ChatGPT audit and authorized integration. The reported totals are grouped by check area. Dataset and individual observations were not supplied in the acceptance summary.
- **Post-integration tests** — `devtools::load_all(); devtools::test()` on an isolated archive of the integrated commit passed 3023 assertions across 32 testthat files with 0 failures, 0 warnings and 3 known jmvcore 28.3 skips (empty selection row count and stale footnotes after `setRow()` and `deleteRows()`). The frequency-selector script passed its 22 assertions with bundled Node 16.14.2. Both commands exited 0. `git diff --check 05f04b2 191a961` passed. Full logs stayed outside the checkout.
- **Environment** — R 4.6.2, jmvcore 28.3, jmvtools 28.4, testthat 3.3.2, devtools 2.5.2, yaml 2.3.12, Git 2.34.1 and OpenSSH 8.9p1. Active Flatpak deployment metadata still reports 2.7.27. The executable and bundled jmvcore readings below come from the candidate preparation. The pre-validation comparison verified all 881 installed files against the candidate archive.

### Resolved findings

| Finding | Resolution |
| --- | --- |
| F4E-01 | Quoted ambiguous YAML scalars `n`, `N` and `.`, including the three approved additional result titles. The corresponding UI identifiers were already quoted. Native generation preserved the literals and generated R results. |
| F4E-02 | Restored the final LF in `bivcat.u.yaml`, `discvars.u.yaml` and `testnorm.u.yaml`. |
| F4E-03 | Mann–Whitney and Wilcoxon enable the replicate field with Bootstrap and either a median interval or the corresponding plot. The accepted manual checks cover nested controls and retained values. |
| F4E-04 | Bivariate Categorical and Bivariate Ordinal enable row and column orientation for their applicable plots. The accepted manual checks cover each plot and retention when disabled. |

F4-08 and the upstream issues remain open in [Known issues](KNOWN_ISSUES.md).

## 4E.3 — Visual consistency accepted

Parsed all 12 UI YAML files and reviewed the multilingual layout reference `1580ed8`. The installed ES and CA catalogues have identical sets of 593 message keys. On 2026-12-02 the maintainer accepted visual validation on Linux at `ff82ebe`. All 36 analysis-locale checks passed across the 12 analyses in EN, ES and CA, with no incidents or further visual corrections required.

| Source observation | Visual checklist used for preparation |
| --- | --- |
| Bivariate Categorical and Bivariate Ordinal group Cells, Statistics and Plots in collapsible panels. Bivariate Numerical and Mixed Data group Statistics and Plots. | Compare spacing, heading hierarchy and wrap in comparable Statistics and Plots groups. Check the orientation controls in the panels where they apply. |
| Numerical Summary, Ordinal Summary and Mixed Data place dependent fields below their controls following the multilingual layout work in `1580ed8`. | Check indentation and usable input widths with each dependent field visible. Compare the abbreviated frequency labels where available. |
| Mann–Whitney and Wilcoxon use expanded layouts with parallel interval groups. Mann–Whitney has a UI override of `Median CIs`; Wilcoxon takes the full title from `wilcoxt.a.yaml`. | Compare alignment, wrapping and readability of the interval label, method, width and replicate controls. Record actual behavior before proposing any wording or layout change. |
| Categorical Summary, Continuous and Discrete Distributions, and Normality Tests use different panel headings suited to their controls. | Check heading and control alignment and ensure translated labels remain readable as the panel narrows. |

## 4E.2B — Candidate preparation evidence (2026-12-01)

- **Code evaluated** — Candidate source on `task/4e-ui-dependencies`, based on `maintenance/1.0.1` at `05f04b24e73ff88e7478a50a3079b7771d8fc4d8`. At start, local HEAD, maintenance tracking ref and live maintenance ref matched. The tracked and untracked work tree was clean. Existing ignored paths remained present.
- **Toolchain** — Git 2.34.1, OpenSSH 8.9p1, R 4.6.2, jmvcore 28.3, jmvtools 28.4, yaml 2.3.12, testthat 3.3.2 and devtools 2.5.2. Bundled Node 16.14.2. Flatpak metadata 2.7.27, jamovi executable 2.7.30.0 and jmvtools runtime detection 2.7.30. The jamovi runtime includes R 4.5.0 and jmvcore 2.7.12.
- **Tests** — Maintenance reproduction across 31 testthat files yielded 2985 PASS, 0 FAIL, 0 WARN and 3 SKIP. The candidate across 32 files yielded 3023 PASS, 0 FAIL, 0 WARN and the same 3 local jmvcore 28.3 skips. All 38 dedicated checks passed. The frequency-selector test passed 22 assertions. An isolated check of the installed jamovi client's binding parser passed all 40 Boolean combinations across the six generated controls.
- **Native preparation and i18n** — Baseline and candidate generated identical R and prepared package assets. Generated UI JavaScript differed only in the six intended `enable` properties. The compiler preserved `n`, `N` and `.` as literal strings. The three existing UI identifiers were already quoted. Native catalogue extraction matched between baseline and candidate. The compiled ES and CA catalogues contain the same 593 message keys each.
- **Build and local installation** — Built with the native compiler for Flatpak R 4.5.0 using the existing dependency cache. The verified archive and module metadata report saRa 1.0.0. SHA-256 of `saRa_1.0.0.jmo` is `73fd23e0153a7ef7a40716b515de4ad126a3b249084bf9db16efc2e3cf4697f7`. All 881 installed files matched the archive byte for byte.
- **Files modified** — Three analysis YAML files (bivmix, numsummary, ordsummary), two result YAML files (umw, wilcoxt), six UI YAML files (bivcat, bivord, discvars, testnorm, umw, wilcoxt), `tests/testthat/test-4e-ui-dependencies.R` and development handoff documents. Generated artifacts stayed outside version control.
- **Incidents** — Native preparation needed scoped Flatpak access. The initial focused test used the Mann–Whitney option name for Wilcoxon and was corrected to assert its existing `ciMethodps` identifier. The install command exited successfully and logged desktop bus and engine shutdown messages, including `ConnectionLostException`. Installation was verified by comparing all installed files with the archive. R tests and native binding checks provide automated coverage. The maintainer accepted the GUI checks on 2026-12-02.
- **Coordination** — SSH authentication and direct GitHub reading from ChatGPT Módulo saRa were verified and accepted in Phase 0C.
