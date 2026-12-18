# F3-A.4 — Hierarchical inference and contributions

## Acceptance record

- Release: saRa 1.1.0
- Branch: feature/regression
- Date: 2026-12-18
- Parent: 6f2801e2744d16697044a4ba239b5562db18e7d6
- Verdict: CONDITIONAL PASS — R/Linux
- Ratification: explicitly granted by the project owner.
- Publication: local signed commit only; no push.

This record accepts the audited R implementation.
It does not constitute native jamovi acceptance,
release authorization or final acceptance of F3.

## 1. Implemented scope

The implementation provides classical hierarchical
comparisons, sequences of nested models and
contributions of predictors and evaluated terms.

The accepted scope includes:

- Effective rank increments.
- Certified nested-model comparisons.
- Incremental residual sums of squares.
- Incremental and semipartial R-squared.
- Partial R-squared.
- Classical incremental F statistics.
- Upper-tail probabilities and log probabilities.
- Independently reported inferential availability.
- D65 and ratified N11 inference provenance.
- Contributions of complete evaluated components.
- Hierarchical removal of dependent interaction terms.
- Preservation of the original observation sample.
- Preservation of input fit objects.
- Explicit resource admission policies.

The implementation does not introduce weighted
regression, robust covariance estimators or native
jamovi output integration.

## 2. Contractual acceptance matrix

| Scenario | Scope | Verdict |
|---|---|---|
| I31 | Two-block comparison | PASS-R |
| I32 | Block sequences | PASS-R |
| I33 | Predictor contributions | PASS-R |
| I34 | Factor and term contributions | PASS-R |
| I35 | Polynomial and spline bases | PASS-R |
| I36 | Partial and semipartial measures | PASS-R |
| I37 | Zero effective rank increment | PASS-R |
| I38 | Approximate nesting | PASS-R |
| I39 | Incompatible samples or responses | PASS-R |
| I40 | Small or zero RSS increments | CONDITIONAL PASS-R |

I40 retains the documented representability
qualification described under OBS-01.

All inherited contractual restrictions remain active.

## 3. Numerical and structural evidence

The independent ordinary numerical battery covered
120 scenarios, 360 comparisons and 2,520 magnitudes,
with 18,960 successful checks.

Two executions reproduced the same maximum relative
errors. These results establish agreement within the
audited configurations, not a universal error bound.

Additional batteries examined:

- Extreme binary scaling.
- Small and zero incremental RSS.
- D65 and N11 eligibility.
- Rank-zero and saturated models.
- Perfect and nearly perfect fits.
- Non-nested effective model spaces.
- Aliased design columns.
- Evaluated polynomial and spline bases.
- Factor interactions.
- Malformed and displaced operand metadata.
- Resource admission boundaries.
- Arithmetic capacity and overflow protection.
- Input immutability.

The development ledger records 44,201 successful
checks before the final integral validation.

This is a development activity count. It must not
be interpreted as 44,201 independent statistical
scenarios or added directly to the permanent
regression-suite total.

## 4. Observation adjudication

### OBS-01 — RSS representability boundary

Severity: LOW.

Disposition: deferred to F3-C.

The exact RSS boundary at 2^1024 may prevent the
inherited certificate from authorizing inference.

No unsupported inferential result is authorized.

The representability and enclosure policy must be
revisited during the integrated numerical audit.

### OBS-02 — Nearly perfect fits

Disposition: contractual behavior verified.

The implementation preserves the inherited
availability restrictions for nearly perfect fits.

No unconditional inference is introduced.

### OBS-03 — Component positions

Severity: LOW.

Disposition: resolved.

Evaluated component-column positions must be
positive integer positions consistent with the
complete represented component.

Malformed and duplicated positions are rejected.

### OBS-04 — Aliased design identity

Severity: HIGH.

Disposition: resolved.

The fit certificate retains the original discarded
design columns where applicable.

The inference validator verifies both retained and
discarded design identity before authorizing a
contribution.

Genuine changes to discarded columns are rejected.
Identity-preserving no-op replacements remain valid.

The repair does not modify the effective rank,
retained design or numerical fit.

### OBS-05 — Operand metadata

Severity: LOW.

Disposition: resolved within the audited scope.

Operand positions, basis-column indices, component
consistency and Cartesian expansion ordering are
validated.

The last operand varies fastest in the evaluated
interaction expansion.

Independent certification of declared basis widths
and higher-order interactions remains a residual
F3-C obligation.

### OBS-06 — Resource admission

Severity: MEDIUM.

Disposition: resolved within the audited R/Linux
planning scope.

Resource admission now accounts explicitly for
persistent comparison results and their accumulation
in block sequences.

The provisional policy is documented below.

## 5. Provisional D125 resource policy

The existing D125 workspace estimate is preserved.

An individual hierarchical comparison reserves
131,072 additional bytes for its result.

For a sequence of m adjacent comparisons:

    H = 4096 + 256*m

    B_sequence = H + max_i(W_i + i*131072)

where W_i is the D125 workspace estimate for
comparison i.

A sequence that exceeds its aggregate resource
budget is rejected before comparisons are executed.

For contributions, the result reserve is:

    S_contribution = 262144 + 16*n + 512*p

where n is the observation count and p is the
number of evaluated model columns.

The total contribution estimate is:

    B_contribution = W_D125 + S_contribution

The implementation uses protected resource
arithmetic and rejects unsupported budgets.

These allowances are provisional planning
estimates. They are not certified physical memory
bounds or guarantees of peak process RSS.

Variable-length metadata, runtime allocation
behavior and native jamovi resource limits remain
subject to subsequent D125 qualification.

## 6. Permanent regression suite

The final complete suite produced:

| Scope | Files | Cases | Passed assertions |
|---|---:|---:|---:|
| Historical | 100 | 979 | 19141 |
| F3-A.4 | 1 | 23 | 6224 |
| Total | 101 | 1002 | 25365 |

- Failures: 0.
- Errors: 0.
- Warnings: 0.
- Historical skips: 3.
- New skips: 0.

The three historical skips concern known
jmvcore 28.3 behavior:

1. Empty mixed selection loses the row count.
2. Footnote cache invalidation after setRow.
3. Footnote cache invalidation after deleteRows.

All 979 historical cases and 23 focal cases
were reconciled individually against their
respective reference executions.

The original validation passed 15 acceptance
gates and 11 historical reconciliation gates.

## 7. Integrity adjudication

The original full validation returned global
exit code 1 after successful statistical tests.

The source inventory had incorrectly included
the generated graphics artifact:

    tests/testthat/Rplots.pdf

The artifact is untracked and explicitly ignored
by Git.

The subsequent integrity reconciliation excluded
only that artifact.

All 193 remaining source and test checksums,
all four candidate checksums and the package
metadata checksums were verified.

Repository status, tracked differences and HEAD
were unchanged.

The reconciliation passed 14 additional evidence
gates and returned global exit code 0.

The original failed execution remains preserved.
No statistical tests were rerun for this
reconciliation.

## 8. Evidence references

Evidence root:

    Dropbox/saRa_GUI_Validation/F3/

Principal evidence packages:

- F3-A.4-R0-R1-20261218-191710
- F3-A.4-R1-A-R1-20261218-192017
- F3-A.4-R1-B-R1-20261218-192409
- F3-A.4-R1-C-R2-20261218-192802
- F3-A.4-R2-20261218-193007
- F3-A.4-R2-20261218-193125
- F3-A.4-R3-A-R2-20261218-193639
- F3-A.4-R3-B1-20261218-193827
- F3-A.4-R3-B2-A-R2-R1-20261218-194517
- F3-A.4-R3-B2-A-R3-20261218-194700
- F3-A.4-R3-B2-B-R1-R2-20261218-195436
- F3-A.4-R3-B2-B-R2-20261218-195702
- F3-A.4-R3-B2-C-20261218-200114
- F3-A.4-R3-B2-C-R1-20261218-200241
- F3-A.4-R3-B2-C-R2-20261218-200427
- F3-A.4-R3-B2-C-R3-20261218-200612
- F3-A.4-R3-B2-C-R4-20261218-200807
- F3-A.4-R3-B2-C-R5-20261218-201006
- F3-A.4-R4-20261218-201140
- F3-A.4-R4-R1-20261218-201611

The evidence packages retain their original
checksums, execution logs and audit results.

## 9. Residual obligations

The following obligations remain open:

- F3-A.4 OBS-01: RSS representability boundary.
- Independent declared-basis width certification.
- Higher-order interaction metadata certification.
- F3-A.1 OBS-03: independent availability of
  F, p and log-p; blocking for F3-C.
- F3-A.1 OBS-04: extreme distribution tails;
  blocking for F3-C.
- F3-A.2 OBS-01: inherited rounding-cell boundary.
- Final native D125 resource qualification.
- All outstanding F1 and F2 obligations.
- Active weights criterion A6 in F6 and F8.
- Native GUI and Output validation.
- OMV persistence.
- English, Spanish and Catalan localization.
- INFO-01 and external compatibility obligations.

No inherited acceptance requirement is waived.

## 10. Formal decision

The project owner explicitly ratified the six
acceptance decisions on 2026-12-18.

F3-A.4 is conditionally accepted for the audited
R/Linux scope.

A local signed commit is authorized.

No push or release publication is authorized.

F3-B.1 may proceed after verification of the
signed commit and clean repository state.
