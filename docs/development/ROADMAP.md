# Roadmap

## 1.0.1 maintenance
1. Cleanup unused regression helper, imports and references (done).
2. Native plot palettes and native table footnotes (done).
3. Native i18n, dynamic templates, Spanish/Catalan catalogue recovery and technical audit (done).
4. UI and behavior: A inventory, B dependencies, C layout, D frequency updates (done); E global audit (4E.2B integrated after 4E.2D acceptance, F4E-01 through F4E-04 resolved, 4E.3 visual consistency accepted, 4E.4B manual validation and technical audit complete, 4E.5F manual validation recorded, 4E.5G corrections validated in 4E.5H, and 4E.5I title correction awaiting manual jamovi acceptance). F4-08 remains open and 4D has no demonstrated GUI performance gain. See [Status](STATUS.md) and [Known issues](KNOWN_ISSUES.md).
5. Refactor long routines: Wilcoxon, shared bivariate contingency/frequency builder, ordinal association, continuous distributions, categorical summary; inspect actual code and plan small behavior-preserving changes. Do not combine with statistical changes without approval.
6. Terminology and presentation: title case result/group headings, sentence case controls/columns, consistent Goodman–Kruskal, Somers d, Theil U, box plot, negative binomial, geometric SD; clarify f statistic, SP50/SP80, Spearman rho, typos. Effective median CI display up to two decimals without redundant zeros, retain full precision and consistent MW/Wilcoxon headers/notes/plots. Preserve newline in Lorenz unavailable reason. Fix incorrect t-test wording in Wilcoxon pairs description. Review NaN presentation without changing statistical meaning.
   - F6-05 — Unify initial analysis states so the title appears first and pertinent results are added when available.
   - F6-06 — Omit normality notes when no variables or pertinent results are present.
   - F6-07 — Remove unnecessary blank space and review translated titles and messages in distribution error states.
7. Spanish linguistic audit.
8. Catalan linguistic audit.
9. Full cross-platform audit, including bundled jamovi jmvcore vs development version, OMV and all languages.
10. Version bump/release after approval; retain v1.0.0 immutable.

## 1.1.0 feature/regression
Independent Linear Regression analysis, not an add-on. Integrate validated maintenance changes after 1.0.1. Preserve existing regression helper/tests on feature branch until reviewed. OLS model builder with main terms, interactions, raw/orthogonal polynomials, natural/B splines, blocks and formula display; model fit, coefficients/CIs, global and joint tests, block comparisons. Diagnostics: RESET, Shapiro/Lilliefors/AD, BP/Koenker/GQ/HMC (confirm specifications), multi-lag DW/bootstrap, automatic ACF, residual vs fitted, QQ, scale-location, leverage/Cook, influence table and independent influence plot (leverage vs externally studentized residual, Cook area, guides and IDs). Bootstrap defaults not finalized (earlier 5000; later proposal 999 editable). Full EN/ES/CA and native APIs. Confirm detailed statistical methods before implementation.
