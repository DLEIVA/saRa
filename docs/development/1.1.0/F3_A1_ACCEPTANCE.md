# F3-A.1 — Acceptance record

Date: 2026-12-18
Branch: feature/regression
Base: e2d42d456ab5f674b7dc72c90d123245166d6684

## Verdict

CONDITIONAL PASS — R/Linux.

The maintainer explicitly accepts F3-A.1 conditionally,
authorizes deferral of OBS-03 and OBS-04 to F3-C as
blocking obligations, authorizes documentation closure
and a local commit without push, and authorizes F3-A.2.

Additional observations from the maintainer: none.

## Scope

Global regression fit measures, I01–I10, including
the ratified N11 scaled-inference extension.

No native jamovi acceptance, publication, version change,
or complete F3 acceptance is implied.

## Final evidence

| Battery | Passed |
|---|---:|
| Permanent F3-A.1 assertions | 1490 |
| Historical assertions | 16212 |
| Independent OLS assertions | 2280 |
| Adversarial assertions | 1111 |
| Negative controls | 38 |
| Frozen references | 14 |
| Total without duplicate reruns | 21145 |

Permanent F3-A.1 cases: 10/10.
Independent OLS designs: 120/120.
Historical test files: 97.
Historical test cases: 941.

No failures, errors or test warnings.

Three historical skips are explicitly reconciled:
- Empty mixed selection, jmvcore 28.3.
- Footnote cache after setRow, jmvcore 28.3.
- Footnote cache after deleteRows, jmvcore 28.3.

These skips match unchanged baseline test sources.

## N11

The original D65 permissions remain unchanged.
The alternative authorization uses resolved scaled
magnitudes, exact nesting, positive rank increment,
positive residual degrees of freedom, compatible
arithmetic and certified-zero correction.

The authorization is recorded as N11_scaled_ratio
in the returned comparison, without mutating the fit.

The exponent-511 case is covered by a permanent test.
Binary interval ordering avoids logarithmic comparison.

OBS-01: resolved.
OBS-02: accepted in the audited production path.

## Blocking obligations for F3-C

### F3-A1-OBS-03 — MEDIUM — OPEN

Independent availability of F, p and log-p.

The current implementation stops probability evaluation
when F cannot be materialized. A representable probability
or log-probability may consequently be withheld.

Resolve and independently validate before integral F3
acceptance, including representability and precision states.

### F3-A1-OBS-04 — MEDIUM — OPEN

Extreme-tail qualification of probability calculations.

Qualify pf-based calculations and uncertainty propagation
against independent high-precision references, including
extreme tails and probability underflow.

Resolve before integral F3 acceptance in I66–I75.

### F3-A1-OBS-05 — INHERITED — OPEN

D125 resource limits remain provisional.
Retain resource and native acceptance obligations.

## Evidence directories

Dropbox: saRa_GUI_Validation/F3/

- F3-A.1-R7-acceptance-20261218-100805
- F3-A.1-R8-VALIDATION-20261218-105726
- F3-A.1-R8-C-20261218-110753
- F3-A.1-R8-D-20261218-111012
- F3-A.1-R9-AUDIT-20261218-111557

## Accepted candidate SHA256

Production:
b1d3d0c6eb0313b7b2fa95168470c8ee21723e772a40a899488b3c971e747004

Permanent tests:
d1fcff15dafecdc04649803cdf4056ec247883a7d560de97b25d37a75863cd24

## Next authorized increment

F3-A.2 — Classical covariance, I11–I20.

Local commit authorized. Push not authorized.

## Final whitespace-only normalization

The original validated test SHA256 was:

d1fcff15dafecdc04649803cdf4056ec247883a7d560de97b25d37a75863cd24

The committed test SHA256 is:

ca76e1eb87a31501c8dab4f24a49febd39f79c0a7644a00719aee59b7ba064b8

Only terminal newline bytes were removed.
Parsed R expressions were verified to be identical.
The production source SHA256 remains unchanged.
No statistical or functional modification was introduced.
