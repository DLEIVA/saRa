# saRa development instructions

Before implementing a task, read [Status](docs/development/STATUS.md), [Tasks](docs/development/TASKS.md), [Roadmap](docs/development/ROADMAP.md), [Decisions](docs/development/DECISIONS.md), [Validation](docs/development/VALIDATION.md), [Known issues](docs/development/KNOWN_ISSUES.md) and [Internationalization](docs/development/I18N_GUIDELINES.md). Verify the handoff against the source and Git state.

## Codex and ChatGPT coordination

The ChatGPT project Módulo saRa is the planning and review workspace. It can read the development documents published directly on GitHub. Codex carries out local development and records the handoff in the repository.

When the maintainer says «Continúa»:

1. Read STATUS.md, TASKS.md and ROADMAP.md. Verify the local branch, HEAD, working tree, tracking ref and live remote ref before selecting work. Stop on unexpected differences.
2. Select the highest-priority authorized task whose dependencies are satisfied. Inspect the source and report a short plan, then implement, test and document the authorized work autonomously.
3. Stop on regressions, scope changes or unresolved decisions and record the blocker. Get explicit approval for new statistical or methodological decisions and for changes to dependencies or versions.
4. Record the checks actually performed and their outcomes. When jamovi validation is needed, provide a short checklist of actions and expected results for the maintainer.
5. After each task, update STATUS.md with the handoff, TASKS.md with task state and authorization, and REPORT.md with the latest technical evidence and the code reference.
6. With explicit commit and push authorization, publish changes awaiting manual acceptance on a previously authorized work branch. Identify the candidate in the commit message and report as pending manual jamovi acceptance. Integrate into `maintenance/1.0.1` only after the maintainer accepts manual validation and explicitly approves integration.

## Hybrid execution

Use Codex for source analysis, design, implementation, focused smoke checks and incident diagnosis. Run expensive deterministic work, including full R suites, native builds and large GUI matrices, in the maintainer's Linux terminal. This workflow applies to subsequent phases and `feature/regression`. Prepare repeatable commands with persistent logs, input identities and a compact summary. A local run must be independent of the Codex session and resume from verified checkpoints. Reuse verified evidence for unchanged candidates and scenarios. Extensive new GUI runs require explicit authorization. Preserve audit evidence in Dropbox outside the checkout. The maintainer shares the execution summary for technical review and retains responsibility for manual jamovi acceptance.

## Working agreement
- Statistical and methodological decisions require explicit maintainer approval before implementation. The maintainer personally performs and accepts all manual jamovi validation and approves scope changes and publication. ChatGPT project Módulo saRa is the planning/review workspace; Codex executes local development.
- Work in small, auditable batches. Inspect source before edits, report a plan, preserve unrelated changes, and stop if checkout differs unexpectedly. Never discard user changes or rewrite history.
- Use native jamovi/jmvcore/jmvtools public APIs. Avoid private internals, monkey patches, eval/parse-based application logic and unnecessary dependencies. Preserve statistical definitions, precision, defaults, option/result identifiers and backwards compatibility unless explicitly approved.
- Write dedicated regression tests. Never weaken assertions, hide warnings or broaden skips just to obtain a pass. Existing version-specific upstream skips must remain narrow.
- Preserve UTF-8, LF source files and `.gitattributes`; keep EN/ES/CA catalogues synchronized. Generated artefacts must follow existing repository conventions.
- Use the installed R environment. Ask before changing installed packages, system configuration, or installing a module into jamovi. Use scoped permission approvals, not unrestricted access.
- Start with read-only checks and record exact branch, HEAD, status, tool versions, test counts and failures. Review generated diffs, including untracked files. Report blockers and uncertainty rather than inventing results.
- Obtain operation-specific maintainer approval before creating branches, committing, pushing, merging, tagging, publishing issues or releasing. Use specific execution permissions for Git operations and jamovi module installation when required. Never force-push.
- Keep credentials, tokens, sensitive information, unnecessary personal paths and data, and complete logs out of this public repository. Keep local audit outputs and temporary test artefacts outside the repository. Follow the temporary-file protocol in `docs/development/VALIDATION.md`. Review existing instructions and development documents before editing them.
