# F3-A.2 — Classical covariance acceptance

## Status

- Version: saRa 1.1.0.
- Branch: feature/regression.
- Ratification date: 2026-12-18.
- Verdict: CONDITIONAL PASS, R/Linux scope.
- Maintainer: David Leiva.
- Local commit authorized.
- Push not authorized.
- F3-A.3 initiation authorized.

## Accepted scope

Classical OLS covariance, reduced particular-solution
covariance, estimable linear functionals, signed
bilinear forms and independently certified standard
errors.

Acceptance covers D04, D05, N01, N02, N03 and N06
within the scope exercised by I11-I20.

The accepted engine preserves the effective OLS
sample, design, rank, pivot and fit object.

No production dependency has been added.

## Final candidate

Parent commit:
481c7657f5513000737e49a2bfa8ad2e4a1a3d49

Production SHA256:
4f44aea1829d29dfc361d7d9332d6247b34c3b8e087d89719e4f1e1e9c6bad5b

Permanent test SHA256:
fbc9944f6a21057eee2824a1ab0c2b7d60e91a7a1de97b49bc520ae107482350

The production file is unchanged from the original
F3-A.2-R1 candidate.

The permanent test extension preserves all original
test bytes and adds 158 boundary assertions.

## Final validation

| Battery | Passed | Failed |
|---|---:|---:|
| Historical permanent suite | 17702 | 0 |
| F3-A.2 permanent tests | 997 | 0 |
| Independent statistical parity | 9660 | 0 |
| Reconciled adversarial battery | 1924 | 0 |
| Certificate and negative audit | 800 | 0 |
| Total | 31083 | 0 |

Repeated executions and the earlier targeted
historical suite are excluded from this total.

The full permanent suite contains 99 files,
967 test cases and 18699 passed assertions.

No failures, errors or warnings were reported.

Three historical jmvcore 28.3 skips remain:

- F4-01: empty mixed selection loses row count.
- Footnote cache invalidation after setRow.
- Footnote cache invalidation after deleteRows.

No new skips were introduced.

## Numerical audit

The original R03-C.3 development finding was
independently reproduced.

The recovered residual variance enclosure has a
relative radius of approximately 6.73909537e-5,
above the F3 precision budget of 1e-6.

Withholding the variance is therefore justified.

Eight independent mixed-availability cases confirm
that the standard error can satisfy its precision
budget while the variance does not.

Representative relative radii:

- Variance: 1.22686307e-6.
- Standard error: 6.13431726e-7.

All evaluated reference values remain enclosed.

The audit also validates malformed certificate
rejection, transformation-loss guards, functional
input validation and fit immutability.

Residual variance availability may change under
response scaling because inherited certificate
widths change. No falsely certified values were
observed in the evaluated scenarios.

## F3-A.2-OBS-01

Severity: LOW, non-blocking.
Disposition: accepted inherited limitation.

Some subnormal or boundary-crossing intervals do
not identify a unique binary64 rounding cell.

The engine preserves representation_uncertain,
the scaled enclosure and independently available
standard errors.

The original R3-A failure evidence is preserved.
The maintainer authorized the conservative policy.

No productive numerical rule was modified.

The reconciled battery passed 1924 assertions.
The permanent extension covers 21 boundary cases
with 158 assertions.

## Outstanding obligations

- F3-A.1-OBS-03 remains open and blocks F3-C.
- F3-A.1-OBS-04 remains open and blocks F3-C.
- D125 native resource qualification remains open.
- Native jamovi integration and GUI acceptance
  remain pending.
- Active-weight protection A6 remains mandatory.
- All inherited F1/F2 external obligations remain.
- Integral F3 acceptance and independent final
  audit remain pending.

This acceptance does not constitute a release,
native jamovi acceptance or final F3 acceptance.

## Evidence

Dropbox: saRa_GUI_Validation/F3/

- F3-A.2-R1-481c765
- F3-A.2-R2-A-20261218-131152
- F3-A.2-R2-B-20261218-153845
- F3-A.2-R3-A-20261218-154736
- F3-A.2-R3-A-R1-20261218-155328
- F3-A.2-R3-A-R2-20261218-155628
- F3-A.2-R3-B-20261218-164214
- F3-A.2-R4-20261218-165354

## Maintainer authorization

> Acepto F3-A.2 en su alcance R/Linux.
> Ratifico F3-A.2-OBS-01 como LOW no bloqueante y mantengo las obligaciones heredadas.
> Autorizo el cierre documental y commit local sin push.
> Autorizo iniciar F3-A.3.
> Observaciones: Ninguna
