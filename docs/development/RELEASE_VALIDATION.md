# saRa 1.0.1 - Release validation

Date: 2026-12-10
Source commit: 5f217be3ef26456b7a249eba22c28182aa1c1387
Previous release: v1.0.0 (c94720b)

## Final qualification

- Native Linux build: PASS
- Native Windows build: PASS
- Linux manual acceptance: 13/13 PASS
- Windows manual acceptance: 13/13 PASS
- Windows runtime package audit: 45/45 PASS
- Native library architecture checks: 32/32 PASS
- Spanish and Catalan catalogue equivalence: PASS
- Phase 9 automated validation units: 66/66 PASS
- Bidirectional OMV interchange: 14/14 accepted after corrective retesting
- Filters, weights and saved analysis compatibility: PASS

## Audit scope and limitations

Historical jmvcore limitations remain documented.
The full Windows automation workflow is deferred.
The cross-platform catalogue difference is limited to the code metadata field.
Minor residual English wording and commented-code cleanup are deferred.
Measure-type selector redesign is deferred to version 1.1.0.

## Qualified artifacts

Linux SHA256:
de53c663ab7c9e2245f93ae2ee017edf37336959142a41b7e993db866de921c7

Windows SHA256:
37b07e0cb44eef2564fd693f7501c5eff25c2e7d6005334b54def058c181e276

Both artifacts were built from the same source commit.

Final manual acceptance: 26/26 PASS.
Maintainer observations: None.
