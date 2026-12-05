# Validation protocol

1. Record branch, HEAD, Git status (including untracked and ignored paths), R/package versions, Flatpak metadata, the jamovi executable and jmvtools version readings, and the bundled jmvcore version. Verify scope before running tests. Tool changes require approval.
2. Run `Rscript --vanilla -e 'devtools::load_all(); devtools::test()'` from the project root using the temporary-file protocol below. Keep the complete log and check the reported counts. The phase 4 closure baseline is 3403 PASS, 0 FAIL, 0 WARN and 3 documented SKIP in local R (stale footnotes after `setRow()` and `deleteRows()`, and row-count loss after empty `select()`, each specific to local jmvcore 28.3). The full bundled R comparison has 3401 PASS, 4 FAIL, 3 WARN and 0 SKIP. Compare the exact existing failure and warning locations against [Report](REPORT.md). Run `tests/gui/frequency-selectors.cjs` with the Node executable bundled with jmvtools. Node 16.14.2 passed all 34 assertions. System Node 12.22.9 cannot load `node:assert/strict`. Run focused tests during edits and the full suite before acceptance.
3. Review native YAML/JS semantics and catalogue extraction. `jmvtools::prepare()` then review generated changes, build/install using verified local workflow. Request approval before installing via `jmvtools::install()` or modifying external paths. Do not upgrade Flatpak. Verify actual `.jmo` and module version. For integration of an accepted candidate, reproduce the suites and catalogue audit. Reuse its build and installation when the integrated functional tree is identical and the installed files match the accepted archive. The phase 4 baseline is 595 messages per ES/CA catalogue.
4. `git diff --check`, review tracked and new files, no unrelated generated files. Verify no hidden warning suppressions or weakened tests.
5. The maintainer personally runs and accepts manual jamovi checks. Record exact environment, dataset, action, expected result and PASS/FAIL/NA. For 4E.2B test bootstrap exact/boot with medians only, plot only, neither, HL only; retain replicate value on toggle; orientation for each bar/mosaic/heatmap/alluvial alone and none; check all three languages and unchanged statistical results. Verify nested control behavior. Do not mark GUI PASS from R tests.
6. With operation-specific approval, stage only intended files, run `git diff --cached --check`, review the staged diff and stat, and commit and push to the approved branch. For changes awaiting manual validation, use a previously authorized work branch and mark the commit message and report as pending manual jamovi acceptance. Verify HEAD, tracking and live remote hashes and a clean tree after the push. Record acceptance and unresolved issues. Integration into `maintenance/1.0.1` requires recorded manual acceptance for GUI-dependent changes and explicit integration approval. See [AGENTS.md](../../AGENTS.md).

The existing 4D validation fixture has 500 rows and these columns: NumericLow/Medium/High/Discrete, Ordinal1/2, Category1/2, Group, Weight, Keep, Constant, AllMissing, ID. Keep==1 yields 375 rows. Weight positive integer 1–3. Category2 contains literal Missing and actual missing values. Use actual CSV as reference; do not fabricate results.

## Ejecución híbrida local de 5F

Codex prepara y revisa el código, diseña pruebas y ejecuta comprobaciones rápidas. El mantenedor ejecuta las suites completas y la preparación nativa desde Linux. La misma división se aplica a fases posteriores y a `feature/regression`. Para 5F se usan los R y herramientas ya instalados, Python 3.9 o posterior, Bash y Flatpak. El ejecutor fija el árbol funcional `b2cc623`, la referencia `2b1d7b7` y el HEAD limpio que contiene las pruebas. Comprueba los runtimes históricos y la evidencia ya sincronizada. No requiere abrir jamovi ni instalar el módulo.

Desde la raíz del checkout, con el checkpoint publicado en HEAD:

```bash
evidencias="$HOME/Dropbox/saRa_GUI_Validation"
salida="$evidencias/5F-local"
./ejecutar_5F.sh --evidencias "$evidencias" --salida "$salida" --hasta 5F.1
./ejecutar_5F.sh --evidencias "$evidencias" --salida "$salida"
```

`--hasta` admite 5F.1, 5F.2, 5F.3 y 5F.4 y siempre incluye las unidades previas. Para dejar la ejecución en segundo plano desde la terminal, después de definir las variables:

```bash
nohup ./ejecutar_5F.sh --evidencias "$evidencias" --salida "$salida"   >"$evidencias/5F-local-terminal-$(date -u +%Y%m%dT%H%M%SZ).log" 2>&1 </dev/null &
```

Cada reanudación contrasta las versiones registradas de R, paquetes principales y jamovi. La salida conserva `RESUMEN.md`, `progreso.log`, manifiestos JSON de unidades verificadas y una carpeta con logs y artefactos por intento. Los árboles de trabajo y temporales de R quedan bajo un directorio temporal de cada invocación. Tras un corte o fallo, revisar el último `error.txt` y su log. Repetir el mismo comando sin borrar resultados. El ejecutor vuelve a verificar los artefactos del checkpoint y reanuda en la primera unidad incompleta. Si cambió el SHA, la identidad de entrada o hay un checkpoint alterado, conservar la carpeta anterior y elegir otra salida. En esta auditoría, el árbol del software, las versiones fijadas y las evidencias archivadas forman las entradas de la corrida.

5F.1 verifica contratos versionados, manifiestos y runtimes. 5F.2 reutiliza las capturas R de distribuciones y datos categóricos contra los dos extremos y añade una captura acumulada de tablas bivariantes, asociación ordinal y Wilcoxon. 5F.3 ejecuta las suites completas con recuentos y firmas de incidencias históricas, y verifica Node, Python y Bash. 5F.4 ejecuta la preparación nativa aislada y coteja catálogos extraídos y archivos generados. Las matrices gráficas de 5A–5E se acreditan con sus huellas; cualquier repetición gráfica requiere autorización posterior. La ejecución conserva la inspección visual humana y la aceptación manual como pendientes. Para revisión posterior, compartir `RESUMEN.md` y los artefactos de las unidades relevantes.

La ejecución de fase 5 demostró este flujo de trabajo. El arranque independiente reutilizó tres unidades y completó doce en 6 min 2 s. El mantenedor comunicó que ChatGPT Módulo saRa pudo revisar los resultados directamente en Dropbox. Para las fases posteriores y `feature/regression`, conservar la misma división de trabajo. Usar los fixtures, comparadores y evidencias previos cuando su identidad siga verificada. [Resultados de 5F](REPORT.md#5f--cierre-técnico-y-equivalencia-acumulada)

## Temporary test artefacts

- Create a dedicated temporary directory outside the checkout with `mktemp -d`. Set `TMPDIR` to it before launching R and direct test logs and other configurable outputs there.
- Capture the tracked, untracked and ignored Git status before and after the run. Review any new paths, including default graphics outputs such as `Rplots.pdf`. If a test writes relative to the working directory and its output cannot be redirected, run the suite from an isolated copy of the source outside the repository.
- After checking the results, retain audit logs outside the repository and clean up only files confirmed to belong to the run. Preserve existing local files. Verify the repository status again before staging.

## 6A — Verificación híbrida de presentación

Desde el checkout de `task/6-presentation` en el checkpoint de revisión, usar la caché existente de 5D.3 o indicar su ruta en `dependency_cache`. La compilación queda aislada y usa el Flatpak instalado. El script archivado se reutiliza con el SHA de 6A. Conservar el módulo instalado de mantenimiento y abrir las sesiones CDP con el módulo extraído.

```bash
set -euo pipefail
candidate=$(git rev-parse HEAD)
evidence="$HOME/Dropbox/saRa_GUI_Validation"
profile_base="$HOME/.local/share/saRa-validation"
mkdir -p "$profile_base"
audit_dir=$(mktemp -d "$profile_base/6A.XXXXXXXX")
dependency_cache=$(realpath build)
export audit_dir dependency_cache
printf '%s  %s\n' 442e4a7ec170709aae95dad4cb2bf68b2e94be1ea84646a39742f993814aa830 \
  "$evidence/evidencia-5D.3.zip" | sha256sum --check
unzip -p "$evidence/evidencia-5D.3.zip" build-candidate.sh |
  sed "s/02520b6de0b5f7c490092a00f492523ba244c396/$candidate/g; s/git archive 02520b6 /git archive $candidate /" \
  >"$audit_dir/build.sh"
bash "$audit_dir/build.sh" >"$audit_dir/build.log" 2>&1
jmo="$audit_dir/source/saRa_1.0.0.jmo"
unzip -q "$jmo" -d "$audit_dir/module"
output="$evidence/6A-$candidate"
python3 -B tests/gui/e2e/run_6a.py --module "$audit_dir/module/saRa" \
  --archive "$jmo" --build "$candidate" --output "$output"
```

El ejecutor verifica el JMO y su copia, ejecuta los oráculos ya existentes de ordinal y Wilcoxon en EN/ES/CA y guarda JSON, capturas y `report.json`. Conservar `build.log` con las evidencias del checkpoint. Para una repetición focalizada se puede usar `--locale es` y otra carpeta de salida.

Completar la revisión local sobre los estados ya preparados en 5A, 5B y 5C y una copia de un OMV anterior. Confirmar que conserva selecciones, orden, opciones y cifras con el JMO de 6A. Revisar también el control y la fila de Spearman y su cuadrado, la ayuda y fila de Mann–Whitney f, la ayuda de SP50/SP80, los controles de box plot y la ayuda de pares de Wilcoxon. Cotejar EN/ES/CA y comprobar que las etiquetas literales de datos se conservan. Guardar la evidencia fuera del checkout. La revisión de 6A conserva el cierre y las calificaciones de fase 5.
