# Latest technical report

## Phase 0C — Shared coordination workflow

- **Code reference** — `maintenance/1.0.1` at `c2938f78ad0197500d9ad67f8e3572155a48a813` before the documentation commit. HEAD, the local tracking ref and the live remote ref matched before editing. The work tree was clean. The approved baseline audit was recorded at `5f91c10087d5e5557f39a9a83c555442ca6213c1`.
- **Baseline reproduction** — Recorded result across 31 tracked testthat files: 2985 PASS, 0 FAIL, 0 WARN, 3 documented SKIP. The frequency-selector check passed all 22 JavaScript assertions with Node 16.14.2 bundled with jmvtools. This documentation task records the established reproduction. It did not rerun the suites.
- **SSH verification** — The maintainer accepted the local SSH check. An agent key was available, GitHub accepted authentication in batch mode, the branch was read with `git ls-remote` and the dry-run push reported `Everything up-to-date`. The sandbox required scoped access to the agent and network.
- **ChatGPT access** — The maintainer verified and approved direct reading of published development documentation from GitHub by ChatGPT Módulo saRa.
- **Files modified** — `AGENTS.md`, `docs/development/STATUS.md` and `docs/development/VALIDATION.md` updated. `docs/development/TASKS.md` and `docs/development/REPORT.md` added.
- **Incidents and limitations** — The three baseline skips are scoped to local jmvcore 28.3. System Node 12.22.9 cannot load the test's `node:assert/strict` import. See [Validation](VALIDATION.md) and [Known issues](KNOWN_ISSUES.md).
- **Manual jamovi validation** — No manual checks are required for Phase 0C. The 4E.2B manual checklist is recorded in [Tasks](TASKS.md) and remains pending implementation and maintainer validation.
