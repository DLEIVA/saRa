# saRa development instructions

Read `docs/development/STATUS.md`, `ROADMAP.md`, `DECISIONS.md`, `VALIDATION.md`, `KNOWN_ISSUES.md` and `I18N_GUIDELINES.md` before implementing a task. Treat these as a handoff, not proof of the current checkout; verify the source and Git state first.

## Working agreement
- Statistical and methodological decisions require explicit maintainer approval before implementation. The maintainer personally performs and accepts all manual jamovi validation and approves scope changes and publication. ChatGPT project Módulo saRa is the planning/review workspace; Codex executes local development.
- Work in small, auditable batches. Inspect source before edits, report a plan, preserve unrelated changes, and stop if checkout differs unexpectedly. Never discard user changes or rewrite history.
- Use native jamovi/jmvcore/jmvtools public APIs. Avoid private internals, monkey patches, eval/parse-based application logic and unnecessary dependencies. Preserve statistical definitions, precision, defaults, option/result identifiers and backwards compatibility unless explicitly approved.
- Write dedicated regression tests. Never weaken assertions, hide warnings or broaden skips just to obtain a pass. Existing version-specific upstream skips must remain narrow.
- Preserve UTF-8, LF source files and `.gitattributes`; keep EN/ES/CA catalogues synchronized. Generated artefacts must follow existing repository conventions.
- Use the installed R environment. Ask before changing installed packages, system configuration, or installing a module into jamovi. Use scoped permission approvals, not unrestricted access.
- Start with read-only checks and record exact branch, HEAD, status, tool versions, test counts and failures. Review generated diffs, including untracked files. Report blockers and uncertainty rather than inventing results.
- Do not create branches, commit, push, merge, tag, publish issues or release without explicit maintainer approval for that operation. Do not commit GUI-dependent changes until manual validation is accepted. Never force-push.
- Keep credentials, tokens, sensitive information, private paths and unnecessary personal data out of this public repository. Keep local audit outputs and temporary test artefacts outside the repository. Follow the temporary-file protocol in `docs/development/VALIDATION.md`. Do not overwrite an existing AGENTS.md or development document without reviewing it.
