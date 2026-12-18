# F3-A.3 — Classical inference acceptance

## 1. Decision

Date: 2026-12-18.

Verdict: ACCEPTED — conditional R/Linux scope.

Base commit:
077b7238f558e187f4268651f9a9bf18c676ff70

Branch: feature/regression.

Contractual scope: I21–I30.

The maintainer explicitly ratified acceptance,
the oracle reconciliation, preservation of inherited
obligations, documentary closure, and a signed local
commit without push.

The maintainer also authorized initiation of F3-A.4.

Additional observations: none.

## 2. Production scope

The classical inference layer provides:

- Individual coefficient inference.
- Estimable linear contrasts.
- Nonzero null hypotheses.
- Confidence intervals.
- Joint linear restrictions and classical F tests.
- Exact redundancy and incompatible-null handling.
- Standardized coefficients for eligible quantitative
  linear predictors using the F2 common sample.
- Independent availability of estimates, variances,
  standard errors, statistics, probabilities,
  log-probabilities and confidence endpoints.
- Significance decisions based on probability bounds.
- Resource admission and immutable fit consumption.

The implementation does not change the fitted model,
effective sample, design, rank or OLS coefficients.

## 3. Numerical architecture

Inference consumes the classical covariance layer
accepted in F3-A.2 and inherited fit certificates.

Scalar inference propagates uncertainty independently
for each magnitude.

Exact projection certificates and signed expansions
are used where their prerequisites are satisfied.

Joint restrictions are reduced through exact
fraction-free binary expansion operations.

Redundancy is admitted only when both the restriction
and the corresponding null value are algebraically
consistent.

Joint inference uses verified covariance geometry
and Cholesky-based solves. Unresolved invertibility
does not authorize an automatic pseudoinverse.

Standardization uses the effective F2 sample and
validated column identities. Ineligible or ambiguous
coefficients are explicitly excluded.

## 4. Acceptance evidence

| Battery | Checks passed | Checks evaluated |
|---|---:|---:|
| Full permanent suite | 19141 | 19141 |
| Independent statistical parity | 29280 | 29280 |
| Reconciled adversarial numerical audit | 2177 | 2177 |
| High-precision oracle adjudication | 464 | 464 |
| Structural and resource audit | 1105 | 1105 |
| Total | 52167 | 52167 |

The total replaces earlier partial permanent-suite
counts with the final full-suite result.

Repeated executions of the original adversarial
battery are not counted twice.

The checks are not claimed to be statistically
independent.

### Permanent suite

- 100 test files.
- 979 test cases.
- 19141 passed assertions.
- 0 failures.
- 0 errors.
- 0 test warnings.
- 0 runner warnings.
- 3 historical skips.
- 15/15 final acceptance gates.

Historical subset:

- 99 files.
- 967 cases.
- 18699 passed assertions.

F3-A.3 focal subset:

- 1 file.
- 12 cases.
- 442 passed assertions.
- No skips.

### Independent statistical parity

120 designs and 29280 checks.

References include base R regression, SVD covariance
calculations and car::linearHypothesis.

Coverage includes predictor scaling, correlated and
independent predictors, intercept configurations,
column ordering, contrasts, confidence intervals
and joint restrictions.

### Numerical audit

154 scenarios and 2177 checks.

Coverage includes analytical Student and Fisher
tails, extreme magnitudes, independent availability,
significance boundaries, confidence intervals,
cancellation and degeneracy.

### Structural audit

97 scenarios and 1105 checks.

Coverage includes redundancy, incompatible nulls,
near dependence, estimability, standardization,
F2 metadata, resource budgets and immutability.

## 5. Oracle incident and reconciliation

The original R3-A execution returned 2173/2177
passed checks.

Four failures occurred in 256-bit Student probability
upper-bound comparisons at t = +/-2^-600 and
t = +/-2^-530.

The original FAIL evidence was preserved.

R3-A-R1 evaluated 16 scenarios and 80 precision
diagnostics, including a 4096-bit reference.

All 464 mandatory adjudication checks passed.

The evidence identified insufficient reference
precision rather than a confirmed production defect.

R3-A-R2 increased default MPFR precision from 512
to 2048 bits and dual-precision comparisons from
256/512 to 1024/2048 bits.

All 154 scenarios and 2177 original checks passed.

No scenario, acceptance tolerance, production file
or permanent test file was changed during this
reconciliation.

Classification: resolved validation-oracle incident.

## 6. Resource qualification

Observed admission boundaries for the structural
audit fixtures:

| API | Rejected bytes | Accepted bytes |
|---|---:|---:|
| Coefficient | 266879 | 266880 |
| Contrast | 266879 | 266880 |
| Joint restriction | 1333887 | 1333888 |
| Standardization | 385391 | 385392 |

These are fixture-specific admission estimates,
not measured incremental memory consumption.

Peak RSS of the full permanent R test process:
673420 KiB.

D125 remains provisional pending native qualification.

## 7. Historical skips

The three unchanged skips concern known
jmvcore 28.3 behavior:

- Empty mixed selection loses row count.
- Footnote cache invalidation after setRow.
- Footnote cache invalidation after deleteRows.

No new skips were introduced.

## 8. Inherited obligations and limitations

- F3-A.1-OBS-03: MEDIUM, open, blocks F3-C.
- F3-A.1-OBS-04: MEDIUM, open, blocks F3-C.
- F3-A.2-OBS-01: LOW, accepted, nonblocking.
- D125: provisional native resource qualification.
- INFO-01: inherited obligation retained.
- All previously recorded native and cross-platform
  validation obligations remain in force.

Distribution and quantile guards have operational
qualification in the tested scenarios. This is not
a uniform mathematical proof of tail accuracy.

Native jamovi, persistence, Output, active-weight
gating, translations and cross-platform validation
are not closed by this acceptance.

No new contractual exception is authorized.

## 9. Evidence inventory

- F3-A.3-R0-20261218-180724
- F3-A.3-R1-077b723
- F3-A.3-R2-A-20261218-183120
- F3-A.3-R2-B-20261218-183515
- F3-A.3-R3-A-20261218-184401
- F3-A.3-R3-A-R1-20261218-184914
- F3-A.3-R3-A-R2-20261218-190049
- F3-A.3-R3-B-20261218-190453
- F3-A.3-R4-20261218-190708
- F3-A.3-R5-20261218-191040

Evidence root: Dropbox/saRa_GUI_Validation/F3.

## 10. Administrative closure recovery

The initial R5 closure attempt stopped before
document creation or commit.

The exact textual comparison of the R4 acceptance
gate summary failed because the R output contained
trailing whitespace.

The maintainer confirmed the diagnosis through
an independent terminal check.

R5-R1 corrects the textual comparison by accepting
whitespace around the gate summary while preserving
the required 15/15 acceptance result.

The original administrative failure is retained
as historical evidence.

No production code, permanent test, statistical
criterion or numerical tolerance was modified.

No new statistical validation was required.

## 11. Closure and transition

Authorized files:

- R/regression-inference.R
- tests/testthat/test-regression-inference.R
- docs/development/1.1.0/F3_A3_ACCEPTANCE.md

Signed local commit only. No push authorized.

Next task: F3-A.4 — hierarchical classical inference,
block comparisons and term/predictor contributions,
within the ratified F3 contract.
