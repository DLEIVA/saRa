# saRa 1.1.0 — F3-B.2 acceptance

## Status

ACCEPTED — R/Linux scope.

Final technical audit completed:
2026-12-18 23:58:20 Europe/Madrid.

All ten R5 decisions explicitly ratified
by the maintainer after review of R4.

Branch: feature/regression.

Baseline:
d13737fcad6abff283071f383263c18a55df54b7

## Accepted implementation

- HC0-HC4 coefficient and contrast inference.
- Approximate Student t and joint Wald/F inference.
- Certified restriction admission and redundancy.
- Selective posterior covariance recovery.
- Robust hierarchical and block inference.
- Exact block-equivalence and nesting recovery.
- C9 inference-provider transfer contract.
- Exact residual-support singularity diagnosis.
- Independent classical and robust availability.
- Preservation of OLS fit, sample and rank.

## Final acceptance evidence

| Battery | Passed | Failed |
|---|---:|---:|
| Permanent full suite | 31515 | 0 |
| Contractual I56-I65 | 396 | 0 |
| Independent inference | 9625 | 0 |
| OBS02 differential comparison | 25 | 0 |
| Final R4 controls | 12 | 0 |
| Total final battery controls | 41573 | 0 |

Permanent suite:

- 106 test files.
- 1063 test cases.
- 31515 passing assertions.
- Zero failures.
- Zero errors.
- Zero warnings.
- Three unchanged historical skips.
- Zero new skips.

Contractual acceptance:

- 10/10 scenarios I56-I65.
- 50/50 control families.

Independent validation:

- 40 designs.
- 200 HC combinations.
- 600 individual contrasts.
- 200 joint tests.
- 1200/1200 confidence interval endpoints enclosed.

## New permanent coverage

| Test family | Assertions |
|---|---:|
| Robust inference | 3688 |
| Exact nesting D65 | 599 |
| Inference bundle C9 | 521 |
| Robust singularity OBS02 | 230 |
| Total | 5038 |

40 new permanent test cases.

## Findings

### F3-B.2-OBS01

RESOLVED within the evaluated certification domain.

Exact algebraic nesting recovery for equivalent
effective model spaces, including G07 and G08.

Approximate nesting and incompatible models remain
blocked. Legacy direct comparison behaviour is
preserved by default.

### F3-B.2-OBS02

MEDIUM — RESOLVED within the certified domain.

Exact residual-support rank bounds distinguish
certifiable singularity from unresolved covariance
invertibility.

Ten expected diagnostic reclassifications across
contractual and independent batteries.

No unexpected differences in recorded results.

No pseudoinverse Wald inference is introduced.

The certificate is sufficient, not necessary.
Inconclusive cases remain blocked.

## Ratified decisions

- R5-D01: Accept F3-B.2 in R/Linux.
- R5-D02: Accept HC0-HC4 robust inference.
- R5-D03: Close OBS01 within certified D65 domain.
- R5-D04: Close OBS02 within certified domain.
- R5-D05: Accept C9 transfer; prediction deferred to F5.
- R5-D06: Retain provisional D125 qualification.
- R5-D07: Accept 5038 new permanent assertions.
- R5-D08: Retain three historical jmvcore skips.
- R5-D09: Signed local commit without push.
- R5-D10: Authorize F3-C.

## Outstanding obligations

- F3-C: integrated and extreme numerical acceptance,
  including I66-I80 and complete F3/F2 revalidation.
- F3-D: independent audit.
- F3-E: corrections and definitive F3 closure.
- D125: final native resource qualification.
- F5: actual prediction and interval implementation.
- F6/F8: native jamovi integration and acceptance.
- A6: active-weight rejection in native workflows.
- Existing INFO01 and native obligations remain open
  where applicable.

F3-A.1 extreme-tail findings remain assigned to F3-C.

The three historical jmvcore 28.3 skips concern
empty mixed selection and footnote cache invalidation
after setRow and deleteRows.

No claim of universal memory bounds or full native
jamovi acceptance is made.

## Execution environment

R/Linux local validation.

Final permanent suite elapsed time: 197.80 seconds.

Peak whole-process RSS: 700088 KiB.

No new production dependencies.

## Evidence locations

Dropbox: saRa_GUI_Validation/F3/

- F3-B.2-R2-A-20261218-234223
- F3-B.2-R3-A-20261218-234441
- F3-B.2-R3-B1-20261218-234709
- F3-B.2-R3-B2-20261218-234916
- F3-B.2-R3-B3-20261218-235234
- F3-B.2-R4-20261218-235459

The final R4 and R3-B3 evidence manifests are
verified before the signed closure commit.

## Closure policy

Signed local commit on feature/regression.

No push authorized by this acceptance.

Next authorized task: F3-C.
