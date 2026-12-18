# F3-B.1 — Robust covariance acceptance

Release: saRa 1.1.0
Branch: feature/regression
Acceptance date: 2026-12-18
Scope: R/Linux numerical engine

## Verdict

PASS — accepted and authorized for local signed commit.

The user explicitly ratified decisions R5-D01 through
R5-D09 on 2026-12-18.

Native jamovi acceptance is not implied.

## Implemented functionality

- HC0, HC1, HC2, HC3 and HC4 covariance estimators.
- Functional covariance in original coefficient units.
- Reduced covariance matrices in retained coordinates.
- D63 estimability admission.
- Independently certified residual and leverage bounds.
- Scaled covariance, variance and standard errors.
- Independent magnitude availability and provenance.
- Selective posterior recovery of unresolved covariances.
- Safe fallback to the original QR result.
- Bounded recovery resources under D125.
- No production MPFR dependency.
- No dense observation-by-observation projector.
- No mutation of the original fitted model.

## Final acceptance evidence

| Battery | Passed | Failed |
|---|---:|---:|
| Permanent integral suite | 26477 | 0 |
| Independent numerical audit | 71220 | 0 |
| Arithmetic hardening | 659 | 0 |
| Resource hardening | 662 | 0 |
| Productive MPFR adversarial audit | 504 | 0 |
| Total counted checks | 99522 | 0 |

The total counts checks across five batteries.
It does not represent statistically independent scenarios.

Final integral suite:
102 files, 1023 cases, 26477 passed assertions,
zero failures, errors or warnings,
three historical jmvcore skips.

F3-B.1 permanent tests:
21 cases, 1112 passed assertions, zero skips.

Independent audit:
120 designs, six design families, 600 HC contexts,
21900 available magnitudes, 71220 passed checks.

Reconciliation:
64 original failed checks corrected,
32 interface-specific magnitudes recovered,
16 distinct covariance targets recovered,
zero new failures and zero lost magnitudes.

Acceptance gates:
7/7 independent reconciliation gates.
13/13 integral acceptance gates.

## OBS-01 adjudication

Original severity: MEDIUM.
Final disposition: RESOLVED within the validated domain.

The original QR enclosures were conservative but too wide
for the N02 relative uncertainty requirement in 16 distinct
covariances.

Selective posterior certification recovered all targets
without relaxing N02 or forcing numerical availability.

Maximum observed relative error against MPFR:
7.486e-12.

Relative enclosure improvement:
minimum approximately 942-fold,
median approximately 7823-fold,
maximum approximately 67737-fold.

Recovery is restricted to the explicitly admitted domain.
Unavailable or rejected recovery preserves the original
QR result.

Eleven frozen designs containing sixteen target covariances
are included in permanent regression tests.

## Ratified decisions

- R5-D01: Accept F3-B.1 in R/Linux.
- R5-D02: Close OBS-01 as resolved.
- R5-D03: Accept selective posterior certification.
- R5-D04: Preserve domain restrictions and QR fallback.
- R5-D05: Preserve provisional contractual D125 accounting.
- R5-D06: Incorporate 1112 permanent B.1 assertions.
- R5-D07: Preserve three historical jmvcore skips.
- R5-D08: Authorize signed local commit without push.
- R5-D09: Authorize F3-B.2 preparation and development.

## Remaining obligations and limitations

- Native jamovi acceptance remains pending.
- Active weights remain outside the supported OLS scope.
- D125 is not a universal physical memory bound.
- Posterior recovery is not available for every design.
- Unsupported recovery cases retain the original result.
- Covariance invertibility is not assumed.
- Robust inference and certified Wald geometry belong
  to F3-B.2.
- Existing F3-C numerical and integration obligations
  remain open.
- No release or publication authorization is implied.

## Historical skips

- Empty mixed selection loses row count.
- Footnote cache invalidation after setRow.
- Footnote cache invalidation after deleteRows.

All three are previously documented jmvcore 28.3 issues.

## Evidence locations

Dropbox/saRa_GUI_Validation/F3/

- F3-B.1-R2-20261218-205022
- F3-B.1-R2-R2-C3-A-20261218-212126
- F3-B.1-R2-R3-20261218-212303
- F3-B.1-R2-R2-C3-B1-20261218-213854
- F3-B.1-R2-R2-C3-B2-20261218-214042
- F3-B.1-R3-A-20261218-214513
- F3-B.1-R3-B-20261218-215003
- F3-B.1-R4-20261218-215231

Final validation completed at 21:56:02 CET.
