# saRa 1.0.1 — Draft changelog

Borrador de `NEWS` entre la base aceptada `c94720b` (tag `v1.0.0`)
y el candidato funcional `8fd469f`. Pendiente de la aprobación de fase 10.
Las correcciones ya incluidas en [NEWS de 1.0.0](../../NEWS) mantienen su
entrada histórica.

```text
-------------
VERSION 1.0.1
-------------
* Adopt jamovi's native translation API and restore Spanish and Catalan
  catalogues. Align terminology, help, plot labels and result titles
  across English, Spanish and Catalan.
* Use native plot palettes and table footnotes. Improve the layout of
  controls and plot explanations and keep explanatory text readable when
  panels are resized in the tested scenarios.
* Make results respond consistently when selections are incomplete,
  removed or restored. Improve ordinal summaries and mixed-data
  displays for empty or unused groups.
* Improve frequency-table updates while preserving counts, level order
  and denominator rules. Retain the native formatting of numeric cells.
* Make Wilcoxon outputs depend on complete variable pairs and clear
  stale outputs when pairs are removed. Clarify confidence text
  and unavailable Lorenz results. Show the normality note about
  estimated parameters only for valid Kolmogorov–Smirnov results.
* Validate active distribution parameters and show localized error
  messages. Clarify Mann–Whitney, Spearman and SP50/SP80 labels and help.
* Refactor contingency tables, ordinal association, paired Wilcoxon,
  continuous distributions and categorical plots with scoped equivalence
  checks. Remove unused regression helpers and dependencies from this
  maintenance release.
* Require jmvcore 2.7.12 or later.
```

El expediente técnico registra por separado las limitaciones de
desplazamiento, los títulos de análisis persistidos y la validación
Windows pendiente. Incorporar el resultado final solo tras la aceptación.
[Véase la matriz de cierre](CIERRE_9D_9E_Y_RELEASE_1.0.1.md).
