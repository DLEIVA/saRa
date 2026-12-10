# saRa 1.0.1 - Response to the jamovi module audit

Original audit: 2026-11-28
Previous version: 1.0.0 (c94720b)
Qualified source: 5f217be3ef26456b7a249eba22c28182aa1c1387

| Finding | Response | Status |
| --- | --- | --- |
| LOW-01: Unused regression diagnostics and dependencies | Removed inactive implementation, direct dependencies and references. | Resolved |
| LOW-02: Hard-coded plot palettes | Adopted native jamovi palettes and theme colours. | Resolved |
| LOW-03: Custom table footnotes | Adopted native jmvcore footnotes. Upstream limitations remain documented. | Resolved with upstream limitations |
| LOW-04: Custom translation infrastructure | Adopted native translation functions and removed the manual message switch. | Resolved |
| LOW-05: Premature Mixed Data error | Revised incomplete-selection behaviour. | Resolved |
| LOW-06: Scatterplot-dependent controls | Added scatterplot enablement conditions. | Resolved |
| LOW-07: Automatic Range selection | Preserved user preferences while disabling unavailable controls. | Resolved |
| LOW-08: Translation templates | Introduced full templates with named placeholders. Representative implementations verified. | Addressed within reviewed scope |
| LOW-09: Long and duplicated methods | Refactored the six identified methods across five development blocks. | Resolved |
| LOW-10: Labels, casing and grammar | Extensive presentation and linguistic review. Minor residual wording remains. | Partially resolved |
| INFO-01: Measure-type restrictions | Existing design retained for this maintenance release. | Deferred to 1.1.0 |
| INFO-02: Commented-out code | Obsolete blocks removed; some harmless commented statements remain. | Partially resolved |

## Residual work

- Replace remaining "Less than 20 observations" wording.
- Complete targeted commented-code cleanup.
- Reconsider admission of ordinal variables to Categorical Data.
- Review remaining terminology and translation templates.
- Track native jmvcore limitations without private workarounds.

## Validation

See RELEASE_VALIDATION.md and the phase 9 development records.

Release:
https://github.com/DLEIVA/saRa/releases/tag/v1.0.1

Submitted to the jamovi library on 2026-12-10.
Submission confirmed by the maintainer.
Response emailed to Claudia on 2026-12-10.
External review pending.
