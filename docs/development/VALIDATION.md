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

Desde el checkout limpio de `task/6-presentation`, en la terminal de la sesión gráfica de Linux:

```bash
./ejecutar_6A.sh
```

El ejecutor fija el candidato revisado `8bc8c6b`, comprueba las huellas de los ZIP 5D.3 y 5E.3 y utiliza la caché existente de compilación. La opción `--cache` admite una ruta alternativa. Compila en un perfil temporal accesible a Flatpak, usando el procedimiento de 5D.3 con acceso acotado y sin red. Extrae el JMO para la GUI y verifica los archivos del módulo de mantenimiento antes y después. Los perfiles de prueba usan copias desechables.

La salida predeterminada es `~/Dropbox/saRa_GUI_Validation/6A-local`. Conserva `RESUMEN.md`, `progreso.log`, `Dossier.html`, el JMO y los manifiestos SHA-256 de cada intento satisfactorio. Repite el mismo comando tras una interrupción o un fallo corregido del entorno. Se verifican y reutilizan la compilación, los contratos, la equivalencia numérica y los casos GUI que ya pasaron. Si se altera una entrada o un checkpoint, conserva la evidencia y selecciona otra carpeta con `--salida`. Los fallos GUI dejan captura y diagnóstico del estado CDP si la página llegó a abrirse.

| Criterio | Comprobación automatizada |
| --- | --- |
| Capitalización por contexto e IDs | Comparación de todos los YAML con mantenimiento. Se permiten cambios de texto literal. Se contrastan las cabeceras R regeneradas, los catálogos compilados completos y los títulos y controles de los recorridos CDP. |
| Goodman–Kruskal, Somers’ d y Theil’s U | Controles y filas localizadas nominales y ordinales en EN/ES/CA. Se reutilizan las tablas, oráculos y orientaciones de fase 5. |
| Box plot, binomial negativa y desviación estándar geométrica | Distinción `Box plot` / `Box Plots` por contexto y controles de los tres análisis descriptivos. Se verifica la opción y el resultado de binomial negativa. |
| Spearman y Mann–Whitney f | Etiquetas compiladas, descripciones R y ayuda de f. Controles, filas, valores visibles y nombres literales de variables por CDP. |
| SP50/SP80 y Wilcoxon | Ayudas compiladas y traducidas. Se comprueban los controles SP50/SP80 de los tres análisis, los títulos de Wilcoxon y sus valores mediante el oráculo de fase 5. |
| Estadística y OMV | Nueve escenarios numéricos focalizados comparados por ID y precisión completa. Apertura y guardado de un OMV de 5E.3 por idioma, con tablas completas, datos, niveles literales, orden y opciones persistidas. |

Las ayudas quedan en `ayudas-y-etiquetas.json` y se verifican sobre los metadatos compilados. El dossier conserva capturas de la interfaz para valorar la presentación. La aceptación corresponde al mantenedor.

## 6B — Verificación híbrida de presentación

Desde el checkout limpio de 6B, en la terminal gráfica de Linux:

```bash
./ejecutar_6B.sh
```

El ejecutor reutiliza el build aislado, las huellas, la reanudación, los perfiles desechables y los diagnósticos de 6A. La referencia numérica es `8bc8c6b`. Los checks de 6A se conservan en su corrida original. `--cache` admite la caché alternativa de 5D.3. La salida predeterminada es `~/Dropbox/saRa_GUI_Validation/6B-local`, con `RESUMEN.md`, `progreso.log` y `Dossier.html`. Repetir el mismo comando después de una interrupción conserva y verifica los checkpoints satisfactorios.

Los resultados comprueban las traducciones aprobadas de desviación estándar geométrica por texto exacto, la igualdad de esquemas y datos de medianas y de gráficos, y las cabeceras y los recursos de Wilcoxon, Mann–Whitney y Lorenz en EN/ES/CA. El dossier conserva los PNG completos de Lorenz para revisar la separación del encabezado y el motivo en los casos negativo, suma cero y ausencia de observaciones. El resumen identifica el formato de celdas nativo como limitación aceptada de F6-03 para 1.0.1. [Decisión](DECISIONS.md#f6-03--formato-numérico-nativo-en-101)

## 6C — Estados y reapertura en jamovi

Desde el checkout limpio de `task/6-presentation`, ejecutar `./ejecutar_6C.sh` en la terminal gráfica de Linux. Usa la compilación aislada, la caché, los manifiestos y la reanudación de 6A y 6B. La salida predeterminada es `~/Dropbox/saRa_GUI_Validation/6C-local`. El resumen y el dossier identifican cada combinación de análisis e idioma. Si la ejecución se interrumpe, repetir el comando con el mismo SHA y la misma carpeta.

Para validar el checkpoint que corrige `indicesord`, conservar `6C-local-r2` y ejecutar `./ejecutar_6C.sh --salida "$HOME/Dropbox/saRa_GUI_Validation/6C-local-r3"`. En Datos ordinales, esperar solo el encabezado al abrir y retirar la selección. Al seleccionar y volver a añadir una variable ordinal, esperar la tabla de estadísticas con valores.

- En los diez análisis con selección, comprobar sólo el encabezado al inicio y tras retirar una selección requerida, incluso con gráficos e intervalos activados. Las selecciones parciales de dos entradas deben dejar sólo el encabezado. Al completar o recuperar la selección deben aparecer los resultados y gráficos pertinentes.
- En Normality Tests, comprobar la nota KS con una variable válida y el diagnóstico con una constante. Tras retirar la variable válida debe quedar sólo el diagnóstico. Al recuperar la selección válida debe volver la nota KS.
- En distribuciones continuas y discretas, comprobar las tres tablas predeterminadas, cambiar a otra familia válida y volver a la inicial. Los parámetros rechazados se validarán en F6-07.
- En EN/ES/CA, guardar y reabrir los OMV de datos ordinales bivariantes, normalidad y Wilcoxon. Comprobar títulos, tablas, gráficos, opciones y datos. La comparación numérica de las doce salidas toma 6B como referencia. La aceptación visual corresponde al cierre acumulado de fase 6.

## 6D — Rechazos y ancho de los mensajes gráficos

Desde el checkout limpio del checkpoint publicado, ejecutar en la terminal gráfica de Linux:

```bash
./ejecutar_6D.sh --salida "$HOME/Dropbox/saRa_GUI_Validation/6D-local"
```

El ejecutor reutiliza la caché y el build aislado, conserva manifiestos, logs y PNG completos, y reanuda con el mismo SHA y carpeta. Compara tablas y datos de gráficos de las seis familias continuas y cinco discretas frente a `459edb6` con igualdad estricta en R local e integrado. Incluye la regresión específica con jmvcore integrado y la paridad de la media Normal `NaN`.

En EN/ES/CA, revisar los rechazos de t, Uniforme y Binomial. Deben verse el encabezado y el motivo localizado sin tablas ni espacios reservados por gráficos. Cambiar de familia debe recuperar salidas válidas y conservar el valor inválido inactivo. Al volver y corregirlo, deben reaparecer los resultados. La reapertura OMV comprueba opciones, tablas, gráficos y datos de ambos tipos.

Revisar el dossier y los PNG completos habituales y estrechos. Las cinco salidas de t(1), el cuantil infinito, el caso binomial de ventana finita y los avisos de Lorenz y Q-Q deben mostrar cada línea completa, sin superposición con ejes o panel. Confirmar especialmente el pie castellano de t(1) con la probabilidad omitida de 9.03 %.

## Fase 6 — Cierre condicionado (2026-12-06)

El mantenedor aprueba el cierre condicionado de fase 6
y autoriza su integración en maintenance/1.0.1.

Candidato funcional:
207a710b428ea56c54f1474d7258860a0d3411fb.

| Lote | PASS | FAIL | Evidencia |
| --- | ---: | ---: | --- |
| 6A | 33 | 0 | 6A-local |
| 6B | 12 | 0 | 6B-local-r2 |
| 6C | 39 | 0 | 6C-local-r7 |
| 6D | 12 | 0 | 6D-local-r6 |
| Total | 96 | 0 | Alcance automatizado revisado |

La revisión independiente de ChatGPT Módulo saRa
confirma los resultados publicados y la equivalencia
numérica estricta de los respectivos lotes.

La aceptación visual acumulada es favorable dentro
del alcance comprobado. El mantenedor verificó
terminología, notas, intervalos, visibilidad,
normalidad, presentación de errores y el mensaje t(1).

El pie gráfico se alinea a la izquierda desde 207a710.
Las pruebas focalizadas verifican la alineación,
integridad y ajuste del mensaje t(1) en EN/ES/CA,
con anchuras de 900 y 340 píxeles.

La inspección visual en castellano confirma la
legibilidad del mensaje t(1) a distintas anchuras.

### Condiciones y seguimiento

- F6-03: se mantiene el formato numérico nativo
  previamente aceptado para 1.0.1.
- F6-08: el redimensionamiento interactivo automatizado
  no pudo verificarse. Las comprobaciones exhaustivas
  del redimensionamiento y de los restantes mensajes
  estrechos en EN/ES/CA se trasladan a fase 9.
- Los registros PENDING_MANUAL no se contabilizan
  como comprobaciones manuales superadas.
- Fase 7: homogeneizar desviación típica y desviación
  estándar, además de la auditoría lingüística prevista.
- Se conserva el comportamiento histórico de Normal
  con media NaN.
- Se mantienen las incidencias históricas ya documentadas.

Las evidencias se conservan en saRa_GUI_Validation
de Dropbox. No se incorporan artefactos generados
al repositorio.

La versión permanece en 1.0.0 hasta fase 10.
Las fases 7 y 8 no se han iniciado.

## Fases 7 y 8 — Validación local

En la terminal gráfica de Linux, desde el checkout limpio del candidato publicado:

```bash
./ejecutar_7_8.sh --salida "$HOME/Dropbox/saRa_GUI_Validation/7-8-local"
```

El ejecutor registra la identidad del candidato, la base `a337156`, las entradas
de compilación y los runtimes. Usa la caché existente de 5D.3 y los archivos
de evidencia 5D.3 y 5E.3. Admite `--cache` y `--evidencias` si están en otras
rutas. Repite el mismo comando para reanudar con los checkpoints verificados.
Si cambia el candidato o alguna entrada, conserva la evidencia anterior y usa
otra carpeta de salida. Consulta `RESUMEN.md`, `Dossier.html` y `progreso.log`.

Los controles comprueban alcance del código, claves, cobertura, marcadores,
inventario y glosario. La preparación y compilación nativas verifican los R
generados, la ayuda inglesa y la totalidad de los catálogos compilados. La
equivalencia reutiliza las capturas numéricas de 6A y las de distribuciones de 6D
en R local e integrado para estas últimas. Los recorridos GUI de 6A, 6C y 6D
cubren Datos numéricos, Mann–Whitney, Normalidad, Wilcoxon y ambas distribuciones,
con reapertura OMV de Normalidad, Wilcoxon y las dos distribuciones.

### Revisión manual en ES, CA y EN

Usar el build `saRa.jmo` del checkpoint de compilación y los datos sintéticos.
El mantenedor registra PASS, FAIL o PENDING por idioma, junto al SHA del
candidato y las capturas o el estado relevante del dossier.

- En Datos numéricos, comprobar las opciones de dispersión y el nombre de la
  desviación típica geométrica. Activar la FDE y comprobar su título y el del
  gráfico, con ECDF como control inglés.
- En Mann–Whitney y Wilcoxon, revisar títulos, encabezados, opciones de valores
  perdidos y ayuda de exclusión. Comprobar que la ayuda inglesa de Mann–Whitney
  describe la prueba U y que el término Hodges–Lehmann aparece en los resultados
  correspondientes. En Normalidad, comprobar el título, las pruebas y la nota
  de Lilliefors.
- En ambas distribuciones, comprobar la notación matemática de las etiquetas y
  el texto de las funciones. Introducir `2` en la lista Cuantiles/Quantils,
  comprobar que el aviso menciona probabilidades de entrada y restaurar el
  valor inicial. Revisar el mensaje gráfico de cuantil infinito y el pie de la
  ventana finita. Confirmar legibilidad a anchura habitual.
- Abrir los OMV que conserva el ejecutor en el idioma correspondiente y
  comprobar los títulos traducidos, las selecciones, los datos y los resultados.
  El resumen automatizado y la aceptación manual se registran por separado.

## Fases 7 y 8 — Cierre aprobado (2026-12-07)

Candidato funcional:
`f91075d6e5a500287ddec66561c002509ad857d0`.

Base de referencia: `a337156`.

### Resultados

- Fase 7 (ES): 593 claves, 82 entradas modificadas.
- Fase 8 (CA): 593 claves, 88 entradas modificadas.
- Glosario trilingüe aprobado por el mantenedor.
- Inventario individualizado de las 170 correcciones.
- Validación automatizada: 23 PASS, 0 FAIL, 0 pendientes.
- Equivalencia numérica y compilación nativa verificadas.
- Catálogos fuente y compilados verificados.
- Revisión independiente de ChatGPT favorable.

### Aceptación visual del mantenedor

| Bloque | EN | ES | CA |
| --- | --- | --- | --- |
| Datos numéricos | PASS | PASS | PASS |
| Mann–Whitney y Wilcoxon | PASS | PASS | PASS |
| Normalidad | PASS | PASS | PASS |
| Distribuciones continuas | PASS | PASS | PASS |
| Distribuciones discretas | PASS | PASS | PASS |
| Reapertura OMV | PASS | PASS | PASS |

Total: 18 PASS, 0 FAIL, 0 pendientes.
Observaciones del mantenedor: ninguna.

Evidencias: Dropbox/saRa_GUI_Validation/7-8-local.

Ambas fases quedan cerradas dentro del alcance lingüístico
establecido. Se aprueba su integración en maintenance/1.0.1.

Las comprobaciones exhaustivas multiplataforma y las
incidencias históricas pendientes permanecen en fase 9.
La versión del módulo continúa siendo 1.0.0 hasta fase 10.

### Fase 9D — Intercambio OMV Windows → Linux

Usar los siete OMV definitivos de `Windows/03_OMV_Windows_Nativo` y el
manifiesto `Windows/00_Protocolo/SHA256_OMV_WINDOWS_NATIVO.txt`. Colocar
copias en una carpeta nueva de evidencias, con un `SHA256SUMS` que use
los nombres base. Conservar el manifiesto original en Dropbox.

En una terminal gráfica Linux, usar el Python con las dependencias GUI
existentes y protobuf. Reutilizar el JMO Linux de 9D y el directorio
temporal de perfiles Flatpak de las fases anteriores.

```bash
evidencias="$HOME/Dropbox/saRa_GUI_Validation"
lote="$evidencias/9D-intercambio-linux-XXXXXX"
jmo="$evidencias/9-local-r4/Windows/01_Modulo_Linux/saRa.jmo"
cmd=(python3 scripts/9/intercambio_omv.py --entradas "$lote/entradas"
     --jmo "$jmo" --salida "$lote/resultados")
PYTHONDONTWRITEBYTECODE=1 "${cmd[@]}"
PYTHONDONTWRITEBYTECODE=1 "${cmd[@]}" --restantes
```

También se puede usar `--lote` para ejecutar los siete casos en una
invocación o repetir `--caso NOMBRE.omv` para seleccionar documentos.
`RESUMEN.json` registra PASS, FAIL o PENDING por documento
y las comprobaciones de intercambio y superioridad por separado. La
tanda continúa tras un fallo individual y termina con código 1 si
queda algún FAIL. Cada intento conserva la comparación, los
diagnósticos y sus huellas. Solo las copias con ambas comprobaciones
PASS se clasifican como retorno para Windows. Un checkpoint PASS
verifica la identidad y las huellas antes de reutilizar el intento.
Usar una salida nueva si cambia el ejecutor, sus auxiliares GUI, el
runtime o las entradas.

El ejecutor comprueba la apertura, espera la confirmación de los
análisis saRa tras F9 y compara las opciones guardadas, los errores,
las notas al pie y avisos, las celdas numéricas, los datos binarios,
los niveles y los metadatos, incluidos filtros y ponderaciones.
Los recuentos, los tipos de celda y los valores no finitos se cotejan
exactamente. La tolerancia absoluta y relativa de `1e-14` se aplica
solo a resultados de coma flotante finitos en columnas reales. Su
magnitud sigue la comprobación de 5F y permite diferencias de
redondeo de doble precisión. El informe conserva todos los valores
exactos que difieren. La superioridad para X e Y se comprueba en un
OMV de diagnóstico que conserva los miembros de datos del original y
omite sus resultados guardados. Se verifica la igualdad de los datos
al guardar el análisis añadido, aun si falla la comparación del
intercambio.

La reapertura y aceptación final de las copias de retorno en Windows
siguen pendientes de validación por el mantenedor.

### Automatizador permanente Windows

El procedimiento [de ejecución Windows](WINDOWS_AUTOMATIZADOR.md)
cubre la compilación nativa desde SHA explícito, la auditoría con el
R integrado y el modo de intercambio 9D. Sus estados Windows quedan
PENDING hasta la ejecución en la cuenta de validación.

### Cierre de fase 9 y paso a fase 10

La revisión de fase 9 reutiliza los resultados existentes. Las siete
comparaciones automatizadas y las siete pruebas de superioridad Linux se
acumulan a partir de cinco casos previos y dos recalculados. El retorno
Windows se acepta de forma manual en dos actas, con 25 y 10 comprobaciones.
Véanse las huellas, los límites del registro y los FAIL conservados en el
[informe](REPORT.md#cierre-definitivo-de-fase-9).

[Cualificación de los JMO 1.0.1 en Linux y Windows](RELEASE_1.0.1_VALIDATION.md).


## Maintenance 1.0.2 — M3 (2026-12-19)

M3.4-C-R1: 3804 y 3807 aserciones PASS.
46 archivos y 222 bloques por entorno.
0 FAIL, 0 ERROR, 0 WARN.
3 y 1 skips históricos respectivamente.

M3.5-A1: compilación nativa PASS.
M3.5-A2: perfil aislado verificado.
Aceptación manual del mantenedor: 13/13 PASS.

Conservar la validación multiplataforma pendiente.

Expediente: `Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M3.5-B-20261219-150919`.


## Maintenance 1.0.2 — M2 (2026-12-20)

M2 validation accepted within the following scope:

- Native compiler: jmvtools 29.0 / jamovi-compiler 0.3.5.
- Native runtime: jamovi 28.21.0 / R 4.6.0.
- Automatic SVG packaging: PASS.
- Archive integrity: PASS.
- Manual visual acceptance: 5/5 PASS.
- GUI engine init and run: PASS.
- Candidate and installation protection: PASS.

Primary evidence:
- M2.7-G2-20261219-152709
- M2.7-H-20261219-152818
- M2.8-A-20261220-094351
- M2.8-C-20261220-095310

Visual acceptance is supported by maintainer-supplied
screenshots in the project conversation.

Full backward compatibility, statistical qualification
under the new runtime, and cross-platform validation
remain pending for M9.

Future Flatpak commands must explicitly select --system
or --user.

## Maintenance 1.0.2 — M4 (2026-12-20)

Validation verdict: PASS_R_LINUX_NATIVE_BUILD.

| Control | Result |
|---|---|
| Original jmvcore assertions | 3804 PASS |
| Corrected jmvcore assertions | 3807 PASS |
| Historical test block equivalence | 444/444 |
| JavaScript validation groups | 3/3 PASS |
| Native archive integrity | PASS |
| Native resources | 22/22 identical |
| Dependencies | 816/816 identical |
| Ordinary R objects | 124/124 PASS |
| R6 generators | 48/48 PASS |
| S3 method table | PASS |
| Namespace metadata | PASS |
| Total R object equivalence | 174/174 PASS |
| Translations | PASS |
| Candidate transfer | PASS |
| Source package reconstruction | PASS |
| Regression worktree protection | PASS |

Existing test skips, YAML coercion warnings
and Flatpak locale warnings remain documented.

R6 equivalence is structural, not identity of
independently allocated environment references.

The source package retains all 46 testthat
files and contains 136 regular files.

The candidate source package is equivalent to
the experimental package except for its
generated packaging timestamp.

Final interactive and cross-platform
qualification remains pending M9.

Detailed evidence:
M4.3-A-R1-20261220-100724
M4.3-B-R2-20261220-102747
M4.4-20261220-103000

## Maintenance 1.0.2 — M7 (2026-12-20)

Validation scope:
R/Linux comment and NEWS cleanup.

| Control | Result |
|---|---|
| Obsolete commented blocks | 12/12 removed |
| Commented lines | 30 removed |
| Noncomment line equivalence | 4/4 PASS |
| Parsed R equivalence | 4/4 PASS |
| Top-level R expressions | 8/8 identical |
| Historical NEWS entries | 5/5 relocated |
| NEWS literal preservation | PASS |
| NEWS relocation reversibility | PASS |
| Testthat files | 46 |
| Test blocks | 222 |
| Passed assertions | 3804 |
| Failed assertions | 0 |
| Errors | 0 |
| Test warnings | 0 |
| Known skips | 3 |
| Historical test equivalence | 222/222 PASS |

The original jmvcore 28.3 runtime was used.

The three skips reproduce previously documented
upstream limitations.

No corrected-runtime suite or native module
rebuild was required for this comment-only
and NEWS cleanup.

Source-reference line numbers may change.

Final native and cross-platform qualification
remains pending M9.

Detailed evidence:
M7.3-M7.4-20261220-103846


## Maintenance 1.0.2 - M5 closure (2026-12-20)

M5 accumulated qualification is PASS_R_LINUX.

M5.4-R1 executed the complete historical suites:

| Runtime | Files | Blocks | Passed | Failed | Errors | Warnings | Skips |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Original jmvcore | 46 | 222 | 3804 | 0 | 0 | 0 | 3 |
| Corrected jmvcore | 46 | 222 | 3807 | 0 | 0 | 0 | 1 |

M5.4-R3 recovered these results and independently
recomputed 444/444 historical block comparisons and
1332/1332 cross-phase comparisons.

Inherited differential executions:
M5.1: 308; M5.2: 240; M5.3: 480; total: 1028.

These are inherited executions, not new M5.4-R3 runs.

Additional accepted controls:
- 27/27 accumulated technical controls.
- 16/16 previous phase contracts.
- 55/55 schema and translation resources exact.
- 80/80 R files parsed.
- 38/38 YAML files parsed.
- JavaScript interface tests passed using Node.js 24.24.0.
- 19/19 private helper names verified.
- 23/23 non-target private methods exact.
- Candidate and regression protection passed.
- Git whitespace validation passed.

The original and corrected jmvcore environments remain
separate. Existing upstream skips remain unchanged.

Native GUI, OMV and cross-platform qualification are
not implied by this acceptance and remain pending M9.

## M6 definitive closure (2026-12-21)

Integrated historical revalidation:

- Original: 3804 PASS, 3 expected skips.
- Corrected: 3807 PASS, 1 expected skip.
- 444/444 historical blocks exact.
- 0 failures, errors or test warnings.
- 1174/1174 compiled translations.
- 3576/3576 native translation checks.
- 36/36 additional Options checks.
- 192/192 native output checks.
- 48/48 complete analysis executions.
- 912/912 static translation checks.

Native GUI/JMO and graphical qualification deferred to M9.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M6.4-D-20261221-110307

## M8 definitive closure (2026-12-21)

M8 closed by ratified design deferral.

Documentary-only change. Existing statistical qualification remains valid within its accepted scope.

No new statistical tests required for this documentary decision.

All M9 qualification obligations retained.

Evidence: /home/david/Dropbox/saRa_GUI_Validation/maintenance-1.0.2/M8-CLOSURE-20261221-111234


## M11 closure and COD-PUB-01 (2026-12-27)

For focused source tests use pkgload::load_all() and testthat::test_local(). For installed tests use the exact unpacked source archive via SARA_TEST_SOURCE_ROOT; R CMD check can locate 00_pkg_src/saRa. Missing source is an error. Use private R library and temporary directories. Current tooling R 4.6.2, jmvtools 28.4, jmvcore 28.3, testthat 3.3.2, pkgload 1.5.3, yaml 2.3.12; Flatpak user metadata 28.7, active commit subject Version 28.21. Final qualification pending.

Proposed publication-only declaration: add yaml to Suggests because existing and M11 source tests call yaml::read_yaml directly. No minimum version or runtime dependency change. Transfer requires explicit maintainer ratification. Preserve generated native translation resources when present during a native build.

Focused publication evidence: 819 assertions in each of the source and
private installed contexts, 0 FAIL/ERROR/WARN/SKIP. The test-source
locator additionally passes five assertions in a simulated R CMD check
layout. Final full suite and native module qualification remain pending.


---

## Historical record: saRa 1.0.1

The following material records the earlier 1.0.1 release closure and jamovi submission. It is retained for historical traceability and does not supersede the current 1.0.2 status above.


## 2026-12-10 - saRa 1.0.1 final closure

Phase 10 completed. Version 1.0.1 published on GitHub.
Linux and Windows qualification accepted (26/26 manual checks).
jamovi submission confirmed; external review pending.
Audit response sent to Claudia.

See [Phase 10 closure](PHASE_10_CLOSURE.md),
[Release validation](RELEASE_VALIDATION.md) and
[Audit response](../../audit/AUDIT_RESPONSE_1.0.1.md).

The release tag and validated artifacts remain unchanged.
