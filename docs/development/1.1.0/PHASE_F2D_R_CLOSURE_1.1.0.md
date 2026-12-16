# F2-D — Prediction and numerical transfer

Date: 2026-12-16.

Status: PASS — local pure-R technical closure.

Base commit: aa7c125.

## 1. Scope

Implementation of the prediction layer of the regression builder,
preserving the previously ratified statistical decisions and
the F1-B/F1-C contracts.

Main contractual references:

- D61: exclusion reasons and precedence.
- D113-D115: numerical interfaces and provenance.
- D119: declared factor levels and estimability.
- D121: prediction and transformation boundaries.
- D123: common stabilized analytical sample.
- D124: block-specific prediction candidates.
- D125: resource protection, provisional scope only.

This closure does not authorize native execution, native Output,
GUI integration, inference or publication.

## 2. Implementation

| Increment | Permanent assertions |
|---|---:|
| D.1 Capture and prediction candidates | 95 |
| D.2 Prediction basis evaluation | 58 |
| D.3 Profile matrices | 81 |
| D.4 Numerical evaluation | 74 |
| D.5.1 Original-row metadata | 77 |
| D.5.2 Complete model binding | 39 |
| D.5.3 T53/T54 | 108 |
| D.5.4 Declared unobserved levels | 80 |
| D.5.5 Analytical availability | 50 |
| D.5.6 Integrated pipeline | 79 |
| Total F2-D | 741 |

New source files:

- R/regression-builder-prediction-sample.R
- R/regression-builder-prediction-bases.R
- R/regression-builder-prediction-profiles.R
- R/regression-builder-prediction-evaluate.R
- R/regression-builder-prediction-results.R
- R/regression-builder-prediction-context.R
- R/regression-builder-prediction-pipeline.R

Permanent tests:

- tests/testthat/test-regression-builder-prediction-sample.R

## 3. Integrated entry point

.saraRegressionBuilderPredictionPipeline()

The integrated entry point receives the model specification,
bindings, original data, IDs, activity mask and resource budget.

It constructs its own capture, stabilized sample, transferred
designs, fitted transformation parameters, profiles and numerical
fit contexts.

The same internal transfer is used for model fitting and profile
reconstruction.

External precomputed fits, profiles and stabilized contexts are
not accepted by this entry point.

The lower-level interfaces remain internal and do not provide
independent object authentication.

## 4. Statistical guarantees

The implementation distinguishes:

- Original observation identity and order.
- Active observations.
- Common analytical sample.
- Block-specific input candidates.
- Validity of reconstructed transformations.
- Constructible prediction profiles.
- Estimability.
- Numerical prediction availability.
- Analytical fitted-value availability.
- Analytical residual availability.

Declared factor levels are preserved even when absent from the
analytical sample.

Unknown factor bindings are rejected.

Nonestimable profiles do not receive arbitrary numerical values.

Missing response alone does not prevent prediction candidacy.

Filtered observations do not receive predictions or residuals.

Fitted values and residuals are transferred from F1-C, including
their original availability status, reason and resolution.

Residuals are never reconstructed from predictions.

Certified zero and precision-insufficient results remain distinct.

## 5. Contractual scenarios

T53:

- Four common analytical observations.
- Six M1 candidates.
- Five M2 candidates.
- Independent OLS prediction references passed.

T54:

- One common analytical observation.
- Four M1 candidates, two estimable.
- Two M2 candidates, both estimable.
- Filter, missing predictors and transformation overflow distinguished.
- Certified residual zero preserved.

T43:

- Three design columns retained, rank two.
- Absent reference level not estimable.
- Observed level predictions agree with independent group means.

T44:

- Three design columns retained, rank one.
- Only the observed level is estimable.

The fixtures reproduce the contractual structures and masks.
Complete comparison with the frozen F2-A0/C0 oracles remains
part of F2-E.

## 6. Independent motor correction

F1-C-R01 was required to recover certain well-resolved functionals
despite unresolved individual coefficients.

It was consolidated separately in commit aa7c125.

Its permanent 46 assertions remain included in the acceptance
campaign.

The exceptional historical revalidation of R01 passed separately.

F2-D does not modify the F1-C motor.

In the polynomial regression control, all 18 predictions and
fitted values are available, while two numerically uncertain
residuals remain unavailable.

## 7. Permanent acceptance

Two independent R processes executed the complete regression
permanent test suite.

| Family | Assertions per run |
|---|---:|
| Historical F1-B/C | 6427 |
| Structural core F2 | 202 |
| Architecture F2-B.1 | 1604 |
| Expansion F2-B.2 | 250 |
| Transitions F2-B.3 | 404 |
| Builder F2-C | 1374 |
| Functional resolution R01 | 46 |
| Prediction F2-D | 741 |
| Total | 11048 |

Both runs:

- 47 test files.
- 690 test groups.
- 11048 passed assertions.
- Zero failures.
- Zero errors.
- Zero warnings.
- Zero skips.

Total assertion executions: 22096.

These totals refer to the regression permanent suite, not the
entire package test suite.

## 8. Reproducibility and source integrity

Seven numerical scenarios and ten block-result CSV files were
evaluated in both independent processes.

The numerical RDS, ten CSV files and two test-summary TSV files
were byte-identical.

All 176 files in the source/test inventory were unchanged.

An initial manifest comparison discrepancy was attributable only
to regional collation. Both original manifests were preserved.
Canonical manifests and the current inventory were identical.

No acceptance criterion was relaxed.

## 9. Remaining obligations

The local pure-R technical closure is not final F2 acceptance.

The following remain explicitly open:

- Full F2-E contractual matrix T01-T56.
- Comparison with frozen independent numerical oracles.
- Complete T36 and extrapolation acceptance.
- Active candidates with an empty analytical sample.
- Different runtime and original observation orders.
- Adversarial provenance and transformation-context checks.
- Complete availability-state coverage at extreme numerical limits.
- D125 preallocation and actual peak-memory qualification.
- Resource reservations across nested internal operations.
- Independent audit F2-F.
- Cross-platform reproducibility.
- Native parity, persistence, invalidation and Output behavior.
- Active-weight handling under A6 in the native execution context.
- Simple coding parity before authorization.

Resource allowances are provisional. They are not a certified
upper bound on actual R memory use.

The integrated pipeline prevents accidental external fit/profile
substitution by construction. Internal partial interfaces are
not authenticated against arbitrary manipulation.

The complete F2 contract remains subject to F2-E/F2-F acceptance
and subsequent native qualification.

## 10. Authorization

host_freshness = unverified

execution_context_authorized = FALSE

fit_authorized = FALSE

output_authorized = FALSE

No production registration or GUI activation is authorized.


## 11. Evidence

```text
/home/david/Software/saRa-experiments/F2-D/F2-D-acceptance-20261216-164812
```

Acceptance manifest SHA256:

```text
6ee34242f1592c2d615a07927d01cdc594ffe083ce58f285e2b96e6705f46bf0  /home/david/Software/saRa-experiments/F2-D/F2-D-acceptance-20261216-164812/SHA256SUMS
```
