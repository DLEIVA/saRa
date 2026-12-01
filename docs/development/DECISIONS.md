# Technical and statistical decisions

Statistical and methodological decisions require explicit maintainer approval before implementation. The maintainer performs and accepts manual jamovi validation. See [Working agreement](../../AGENTS.md).

- 1.0.1 removes inactive regression code/imports (lmtest, car, latex2exp, plyr); do not remove regression work from feature/regression.
- Native palette for pie/doughnut, normal overlays and boxplot points; shapes distinguish normal/moderate/extreme (19/17/8). Deterministic stacked geom_point offsets preserve y; no geom_dotplot dependency or jittered y for stack.
- Native addFootnote replaces private footnote manipulation. Upstream alphabetic gaps and stale cache documented; no private workaround.
- Mixed Data empty group selection returns quietly; scatter controls depend on scat; SE on scat and non-none line; ordinal Range disabled without changing value. Preserve disabled option values generally.
- Frequency helpers shared across three univariate analyses; numeric ascending observed distinct values with precision disambiguation; ordinal factor level order, nominal unused levels retained. Missing row separate from literal category Missing via positional keys. Percentages exclude missing; cumulative excludes missing; odds count/(valid-count), infinite when all valid observations in one category.
- Frequency table initialization preserves compatible existing columns; compare exact structure and row labels; update changed cells only, direct addRow on rebuild, keep identical notes. No private API, persistent cache or arbitrary cap on distinct values. F4-08 remains open. Phase 4D has no demonstrated performance gain in the jamovi GUI.
- Use native translation context and explicit owner self in helpers; avoid duplicated registry. No user-data label translation.
- Historical Spanish/Catalan branches are translation sources only, not for merging obsolete code.
- Keep independent Git clones outside Dropbox as preferred future setup; migration not yet authorized. Existing repo is usable, but avoid simultaneous cross-platform edits and respect LF rules.
