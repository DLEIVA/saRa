# Internationalization

English source, complete Spanish and Catalan UI/results/plots/notes/errors/dynamic strings. Keep odds and Lollipop untranslated (maintainer decision). Do not translate user data/category/variable labels. Preserve accents and UTF-8.

Use native jmvcore `.` with explicit owner self available in helper scope; literal text on same line as call for extraction. Use `jmvcore::format` with named placeholders and complete sentence templates. `..` is client-side format protocol; do not substitute indiscriminately. No custom registry or local redefinition. `DESCRIPTION` sets the minimum jmvcore version to 2.7.12, the version bundled with the audited jamovi runtime. Local R uses jmvcore 28.3. See [Status](STATUS.md) for the Flatpak and executable version readings.

Use native jmvtools catalogue update/build workflow; PO files source of truth; generated inst/i18n JSON ignored per existing gitignore. Verify all keys, placeholders, HTML/math, source/output and actual compiled module locale catalogues; preserve historical translations where valid. Last completed catalogues 593 keys per language after 4C, verify current counts. Historic Spanish commit 52bf8180f9d3b6c05758f6b2d7a0b7bda7a02930, Catalan/Spanish 18a143451e26aa01aed08a45d8772451fcfce9b1. Do not merge their old application code.

Perform linguistic reviews separately in phases 7/8; consistent terminology and capitalization, no unnecessary clipping. Use Counts/Percentages for frequency controls (ES Recuentos/Porcentajes, CA Recomptes/Percentatges), as ratified in M6-D04; keep full results labels. Check translated synthetic Missing versus literal Missing. Review Bootstrap/Heatmap/acronyms with maintainer. Record new terminology choices.


## M11 closure and COD-PUB-01 (2026-12-27)

Retain EN/ES/CA source catalogues and native generation. M11 graphical probability rejection and recovery accepted within R/Linux. C08-OBS-01/02 and G05-OBS-01 remain LOW nonblocking.
