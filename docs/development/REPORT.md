# Latest technical report

## F3 — cierre técnico ratificado en R/Linux

`F3_CLOSED_R_LINUX_CONDITIONAL` para M4 congelado sobre
`07a3b00c93241579b704f97f7a18d9808fb9d1e3`. El mantenedor ratificó
F3-E-R01–R06 sin observaciones. Se conserva la auditoría
`F3-D5-D6-E-CODEX-20261219-233711` junto con el expediente definitivo
`F3-E-CLOSURE-20261220-001106` en el archivo de validación F3.

- 80 criterios con 7 PASS_R, 70 PASS_R_CONDITIONAL y
  3 PASS_R_ACCEPTED_LIMITATION. Se conservaron las 16 obligaciones y
  las seis limitaciones LOW. No quedan incidencias CRITICAL, HIGH o MEDIUM
  sin resolver.
- La auditoría registró 156 de 156 controles documentales y cuatro
  casos focales D05 satisfactorios. Se conservó la conciliación de once
  controles históricos D4. El cierre documental reutilizó la evidencia
  archivada sin nuevas campañas numéricas.
- OBS-03 y OBS-04 conservan su cierre en el alcance original de R/Linux.
  La aceptación nativa y multiplataforma sigue pendiente. D125 sigue
  provisional. A6 obligatorio, D18 y predicción C9 siguen en sus fases.
- Se aplicó el parche definitivo y se completó la integración documental.
  El cierre quedó registrado en sara-log. El commit firmado y el push
  siguen pendientes de autorización. El traspaso de F4 es documental.

## F3-C.2-E — candidato M4

Candidato local en `feature/regression` sobre
`07a3b00c93241579b704f97f7a18d9808fb9d1e3`. R 4.6.2 y jmvcore 28.3.
Referencias `M3-reference.sha256` y `M4-candidate.sha256` en el expediente
`F3-C.2-E-CODEX-20261219-192157`, conservado en `saRa_GUI_Validation/F3`.

- `R/regression-inference-orthogonal.R` acredita el cálculo directo de
  energía y funcionales sobre ejes retenidos, ortogonales y diádicos.
  Las expansiones conservan exponentes, cancelaciones y ceros exactos.
- Las medidas globales evalúan F y las colas por separado. Se corrigieron
  12 recintos de p en Walsh y seis certificados históricos de p/log-p en
  `near_perfect_30`. Se verificaron las 36 probabilidades unitarias exactas.
- La normalización jerárquica verifica la identidad de datos y QR y las
  tres energías transportadas. D65 autorizó 60 magnitudes recuperadas en
  20 contextos. Los 27 controles incompatibles retuvieron sus 81 bloqueos.
- D1 conservó sus 144 extremos certificados. D2 reprodujo los 108
  resultados históricos, 864 funcionales y 972 contextos de permutación.
  Se mantuvieron el rango efectivo y la admisión de funcionales.
- 17.978 aserciones focales, incluidas 162 nuevas, y 12.452 históricas
  superadas. Se conciliaron T01–T56 con 440 huellas de 27 expedientes
  ratificados y se reejecutaron 6.888 controles F2 de OLS, D65 y residuos.
- 7.289 controles dirigidos y de conciliación superados, con 1.395
  recuperaciones y 21 reparaciones entre 10.815 registros de magnitudes.
  Los recuentos se registran por batería y pueden compartir escenarios.

`E_M4_CANDIDATE_PASS` en R/Linux. El candidato conserva las limitaciones
I20, I52 e I65, la política de rango F1 y los presupuestos C9. El expediente
detalla los casos sin recuperación y las obligaciones nativas y de revisión.

## F3-A.1 — aceptación consolidada · 18 de diciembre de 2026

<!-- F3-A.1-R9-CLOSURE -->

F3-A.1: **PASS condicionado en R/Linux**, ratificado
expresamente por el mantenedor.

- I01–I10 y extensión N11 aceptados en el alcance evaluado.
- 21.145 controles superados sin duplicar reejecuciones.
- Cero fallos, errores o advertencias de test.
- Tres omisiones históricas de jmvcore 28.3 conciliadas.
- F3-A1-OBS-03 y OBS-04: MEDIUM, OPEN, bloqueantes de F3-C.
- F3-A1-OBS-05: seguimiento de recursos D125.
- F3-A.2 autorizada.
- Commit local autorizado; push no autorizado.
- Se mantienen todas las obligaciones de aceptación nativa.

[Acta de aceptación](1.1.0/F3_A1_ACCEPTANCE.md).


## F3-A.1 · Medidas globales de ajuste

18 de diciembre de 2026. Base `e2d42d456ab5f674b7dc72c90d123245166d6684`;
HEAD, seguimiento y referencia remota coincidieron antes de editar.
Candidato local en `feature/regression`, identificado por el diff y los SHA-256
del expediente. [Código](../../R/regression-fit-measures.R) ·
[Pruebas](../../tests/testthat/test-regression-fit-measures.R).

`.saraRegressionFitMeasures()` consume el ajuste F1-C y la declaración de
intercepto F2 o una declaración interna comprobada sobre el diseño retenido.
Calcula la TSS a partir de la respuesta original mediante expansiones. Propaga
recintos de RSS, incluidos los certificados R03-C.3, a cocientes, raíces y
criterios gaussianos. El F global utiliza D65 para el nulo canónico sobre las
mismas filas. Conserva los permisos D65 y los recintos de ganancia. RSS fuera
del rango binario64 permite derivadas representables cuando hay partes resueltas.

| Criterio | Resultado |
|---|---|
| I01–I08, medidas ordinarias, intercepto, rango, factores y criterios gaussianos | PASS |
| I09, degeneración, ganancia pequeña, pérdida de resolución y bloqueo D65 | PASS |
| I10, Rmpfr de 256 y 512 bits, RSS extrema y RMSE subnormal | PASS |
| Pruebas focales y referencias F3.0-A archivadas | PASS, 556 aserciones en 7 casos y 14 cotejos adicionales |
| No regresión pertinente de F1-C/F2 | PASS, 6.665 aserciones en 115 casos de 12 archivos |
| Conservación exacta del ajuste recibido | PASS, identidad de serialización en los escenarios comprobados |
| Revisión del candidato y cualificación amplia | PENDING |

R 4.6.2, testthat 3.3.2, pkgload 1.5.3, jmvcore 28.3 y
Rmpfr 1.1.3. Cero fallos, errores, advertencias de testthat u omisiones en las
ejecuciones finales. La sesión de no regresión registró un aviso ambiental
de `timedatectl` al imprimir `sessionInfo()`. El expediente conserva una
tanda focal intermedia con fallo de validación del catálogo al comparar
índices con nombres. La comparación final usa posiciones sin nombres.

El presupuesto D125 usa el planificador F2 con estimaciones provisionales
para la validación del QR y el espacio efectivo. Se aplicaron tolerancias
de cotejo de `1e-8` para medidas ordinarias y `1e-5` relativo para F y p.
Los recintos conservan los errores de entrada y aritmética. La cualificación
de extremos de `pf()` fuera de los casos ejecutados queda pendiente.

Observación del código heredado D65. El cribado de incrementos ortogonales
forma productos cruzados de columnas escaladas. Con nulo de rango cero el
cribado abarca el diseño retenido completo. La llamada F3 usa la comparación
ratificada. Si se exige eliminar también ese cribado heredado, las alternativas
son comprobar pares de columnas sin almacenar la matriz de productos o revisar
la ruta de verificación QR en un lote autorizado de D65.

Expediente externo en `saRa_GUI_Validation/F3/F3-A.1-e2d42d4`.
La suite integral histórica, los escenarios I11–I80 y la aceptación nativa
quedan fuera de esta ejecución focal.

## F2-F y F2-G · 17 de diciembre de 2026

Candidato productivo `0f8ab5caaa91aafd85da5cbc50e037a3c85d8bd1`.

F2-F obtiene PASS-R/Linux: 17 baterías independientes,
24083/24083 controles, 12452/12452 aserciones
permanentes y 86/86 comprobaciones de ratificación.

F2-E conserva los 56/56 escenarios PASS-R y
4915/4915 controles contractuales.

No se han confirmado nuevos defectos productivos
HIGH/MEDIUM durante la auditoría.

OBS-01 se propone para seguimiento en F5.
D125 mantiene carácter provisional.

F2-G completa el cierre documental y el traspaso
a F3. El mantenedor acepta F2 en R/Linux y autoriza
el commit documental y el push de feature/regression.

[Acta](1.1.0/PHASE_F2_CLOSURE_1.1.0.md) ·
[Auditoría](1.1.0/PHASE_F2F_AUDIT_RATIFICATION_1.1.0.md).

## Cierre R03-D y R03-E · 17 de diciembre de 2026

R03-D superó la auditoría técnica en R/Linux sobre `0f8ab5c`. Se verificó la identidad del candidato con las 12.452 aserciones de R1 y los 144/144 controles experimentales de G1. Se revisaron la prioridad ordinaria, D65 y las comprobaciones del presupuesto de R02 y C.3. Las estimaciones de recursos son provisionales y el pico real de memoria queda pendiente de medición.

R03-E registró T50 como `PASS-R`, con 46/46 controles y métricas idénticas. F2-E alcanza 56/56 escenarios y 4.915 controles registrados. F2-F queda pendiente.

## T50-R1 — Validación experimental de la expansión

17 de diciembre de 2026. PASS experimental en R/Linux.

La reproducción del adaptador original G1 dio 140/144 controles.
Los cuatro incumplimientos correspondían a dos expectativas
estructurales de T50, reproducidas en A0 y C0.

El spline natural de cuatro grados de libertad conserva su
identidad como base funcional durante la expansión. T50 genera
cinco componentes estructurales, dos explícitos y tres automáticos.
La matriz resultante contiene quince columnas, incluido el
intercepto, y tiene rango trece en ambos conjuntos.

Una copia experimental del adaptador corrigió exclusivamente
las dos expectativas estructurales. Se obtuvieron 144/144
controles satisfactorios, incluidos 46/46 de T50 y 98/98 de
T48/T49. Las métricas numéricas conservaron identidad con R1.

Se verificaron los controles estructurales adicionales, los
manifiestos originales y la integridad de las referencias.

Expediente externo T50-R1-r9ZkassX.
SHA-256 del manifiesto
`e1e887aba7b2263ba0f2ceb7e8c243b0df11f575375a12a5fd9397680028b0a0`.

T50 permanece OPEN-R03-C3, pendiente de auditoría global R03-D
y aceptación formal R03-E. F2-E continúa abierta.

## F1-C-R03-C.3 R1 — Validación de la procedencia en D65

PASS técnico local para el diff sobre `5b45bc0`. La revisión R03-C3-REV
mostró que D65 aceptaba procedencia escalar de sigma² y un estado
ordinario previo `ok` con motivo ausente. El primer caso lanzaba una
excepción y el segundo devolvía permisos `NA`. Las dos mutaciones
equivalentes de RSS también se aceptaban. El validador ahora comprueba el
esquema, el estado ordinario previo y su coherencia con el valor recuperado.
Las cuatro mutaciones devuelven `invalid_fit` por la entrada habitual.
[Validador](../../R/regression-estimability.R) ·
[Prueba D65](../../tests/testthat/test-regression-residual-integration.R).

En T50-A0 se verificó la identidad de la salida completa de D65
con y sin recuperación, con numerador elegible, denominador ordinario
indisponible e inferencia jerárquica deshabilitada. La prueba permanente
de A0/C0 cubre las 57 consultas observadas y 22 nuevas, el control R02
desactivado, diseño y ajuste, avisos, permisos y reapertura del contexto.
El bloque histórico de R03-B conserva sus 390 aserciones aisladas.
[Prueba de predicción](../../tests/testthat/test-regression-functional-admission.R).

La suite oficial dio 12.452 PASS en 722 grupos. Coinciden los 720 grupos
previos del candidato C.3 con 12.027 aserciones y se añaden 425. Cero
fallos, errores, avisos u omisiones. Se reejecutaron 98/98 controles
registrados T48/T49 y 60 cotejos de identidad. G1 original dio 140/144,
con los cuatro fallos de expansión preexistentes de T50. Los restantes
4.771 controles registrados son evidencia histórica del candidato anterior.
El expediente `F1-C-R03-C3-R1-20261217-161543Z` conserva el diff y los
resultados. T50 sigue `OPEN-R03-C3`, F2-E abierta y R03-D en espera.

## F1-C-R03-C.3 — Integración productiva de certificados

PASS técnico local en R/Linux sobre `5b45bc0`. El contexto del constructor
activa C.1/C.2 después de las resoluciones ordinarias del ajuste, con el
diseño retenido en orden de pivote y las filas efectivas del mismo ajuste.
Se consumen candidatos individuales únicamente desde
`precision_insufficient`. El certificado conserva las cotas de los valores
recuperados. D65 conserva la energía ordinaria y su representación escalada.
La base inferencial conserva sus estados y permisos.
[Ajuste OLS](../../R/regression-ols.R) ·
[Pruebas de integración](../../tests/testthat/test-regression-residual-integration.R).

| T50 | Base | Candidato C.3 |
| --- | --- | --- |
| A0, rango 13 y 8 gl | 10/21 residuos disponibles. RSS y sigma² con `precision_insufficient`. | 21/21 residuos disponibles. RSS `3.6886630388436266e-10` y sigma² `4.6108287985545332e-11`, ambos `ok`. |
| C0, rango 13 y 23 gl | 36/36 residuos. RSS `1.1060838186621689e-06` y sigma² `4.809060081139865e-08`, ambos `ok`. | Identidad con la base. |

El recorrido G1 original dio 139/144 en la base y 140/144 con C.3. El
cotejo residual A0 pasó. Persistieron dos fallos de estructura por
conjunto de datos en `unique_expansion_components` y
`explicit_components_count`. Las predicciones y su disponibilidad
mantuvieron identidad. La estimación de bytes de la evaluación A0 pasó de
1.002.008 a 997.392 al contabilizar el objeto de ajuste resultante.

La suite oficial dio 12.027 aserciones en 720 grupos y 52 archivos.
Los 715 grupos históricos coinciden con la aceptación independiente de C.2
(11.925 aserciones). Los cinco grupos nuevos aportan 102 aserciones.
Cero fallos, errores, avisos u omisiones. Se reejecutaron los 4.869
controles registrados de los 55 escenarios y se cotejaron por identificador
y control. T48/T49 conservan 60 identidades con sus artefactos sellados.
El directorio externo `F1-C-R03-C3-20261217-155143Z` conserva la evidencia.
T50 sigue `OPEN-R03-C3` y F2-E sigue abierta.

## F1-C-R03-C.2 — Certificación aislada de energía residual

PASS técnico local para el candidato sin commit sobre `0942015`.
[Especificación](1.1.0/F1C_R03_RESIDUAL_ENERGY_1.1.0.md).
En A0 se certifican RSS `3.68866303884363e-10` y sigma²
`4.61082879855453e-11` como candidatos. En C0 se conserva la prioridad
ordinaria. Los 57 certificados C.1, las 11 propuestas residuales A0 y
las 79 predicciones R03-B mantienen paridad exacta.

- 11925/11925 aserciones en 715 grupos y 51 archivos. Se añaden 136
  aserciones C.2. Los 709 grupos previos coinciden con la base y la
  aceptación independiente de C.1. Cero fallos, errores, avisos u omisiones.
- 39 cotejos del resultado completo de C.1. Se reproducen los 312
  archivos por escenario y cuatro tablas de la aceptación de C.1.
  El oráculo C.2 verifica 34 referencias exactas retenidas, 19 recintos
  de amplitud y 26 recintos de RSS o sigma².
- Se conserva la reserva de C.1. Los perfiles de asignación de R
  verifican la admisión estricta por encima de la reserva y el rechazo
  en el límite. Son mediciones de asignación, sin estimación del pico
  del proceso.

Expediente externo `F1-C-R03-C2-20261217-103010Z`. Pendiente de revisión
independiente. El núcleo carece de llamadas productivas. Las fronteras
fuera del dominio cualificado conservan la ruta ordinaria. C.3 requiere
autorización separada. T50 sigue abierto.

## F1-C-R03-C.1 — Certificado aislado de residuos

PASS técnico local para el candidato sin commit sobre `2c6e1de`.
[Especificación matemática](1.1.0/F1C_R03_RESIDUAL_CERTIFICATE_1.1.0.md) y
núcleo aislado en `R/regression-residual-certificate.R`.

- 57/57 candidatos T50 superan el margen puntual y el oráculo racional.
  A0 ofrece 11 propuestas sobre residuos ausentes. Los otros 46 valores
  ordinarios tienen prioridad. Máxima razón de decisión 0.00352084
  y margen mínimo respecto al umbral 0.99647916.
- En 25 escenarios aislados, el oráculo obtuvo 240 objetivos exactos y
  verificó 165 recintos por fila. Se preservaron las decisiones ante
  cancelación, pérdida de escala, geometría de rango numérico, identidad
  alterada y presupuesto insuficiente.
- 11789/11789 aserciones en 709 grupos y 50 archivos. Los 704 grupos
  previos coinciden con la base y la aceptación independiente de R03-B.
  Sin fallos, errores, avisos u omisiones. Los ajustes completos, la
  comparación y las rutas de predicción observada y nueva de T50 son
  idénticos a la base.

Expediente externo `F1-C-R03-C1-20261217-095053Z`. Pendiente de revisión
independiente. El núcleo carece de llamadas desde el ajuste ordinario.
La energía, la elegibilidad inferencial y la integración se revisarán en
fases separadas. T50 sigue abierto.

## F1-C-R03-B — Predicción certificada

PASS técnico local para el candidato sin commit sobre `cec2f88`. La
admisión de R02 acepta gamma retenida con `precision_insufficient`
coherente. Se conserva el certificado dual y el formato del contexto.
[Contrato](1.1.0/F1C_R03_CERTIFIED_PREDICTION_1.1.0.md).

- 79/79 predicciones T50 certificadas con referencia racional exacta
  (57 observadas y 22 nuevas). Ambos ajustes conservan rango 13. Dos
  consultas sintéticas de frontera también superaron el oráculo.
- 11704/11704 aserciones en 704 grupos y 49 archivos de regresión en R,
  incluidas 487 nuevas de R03 y las 169 de R02. Los 699 grupos previos
  coinciden con la base. Cero fallos, errores, avisos u omisiones.
- Comparación diferencial de 53 ajustes y 1996 consultas. Las únicas
  recuperaciones naturales de la campaña son las 79 de T50. Los 1855
  cotejos de campos del ajuste fuera del contexto opcional son idénticos.
- Reejecución R02: 6780/6780 controles de integración, 20/20 de integridad,
  88/88 de presupuesto monobloque y 158/158 multibloque. F1-C.5h-RV:
  43/43 etapas para R01 y 43/43 para R03, con 2139/2142 aserciones
  literales y 2142/2142 tras las tres adjudicaciones históricas en cada
  corrida. No se añadió ninguna adjudicación.

Expediente externo `F1-C-R03-B-20261217-091908Z`. Pendientes revisión
independiente y cualificación nativa. Para la aceptación manual, comprobar
los dos bloques de T50, los perfiles nuevos y sus advertencias de
extrapolación, y que los estados de residuos y RSS de A0 coincidan con
la base. T50 permanece abierto por la resolución de residuos y RSS.

## GIT-F2A0 — Preparación del constructor

**12 de diciembre de 2026 · PASS de incorporación documental local.**
En `feature/regression`, HEAD, `origin/feature/regression` y remoto
coinciden en `b4fb46ed95996f8f6bbd42851b57d78360a58c07`. F1-C quedó
definitivamente cerrada, consolidada y publicada en ese commit. El árbol
inicial estaba limpio salvo el ignorado preexistente `R/.Rhistory`.
Se verificó la identidad de los 38 archivos de R y los 75 archivos de
pruebas, incluidas las diez suites F1-B/F1-C. No se repitieron sus campañas.

El expediente `F2-A0-preparation-20261212` y la copia local coinciden.
Pasaron 24/24 huellas finales. Se incorporaron literalmente D76–D125
(50 decisiones, 115 acumuladas D11–D125), el contrato con su adenda,
la matriz T01–T56 y los dos scripts vigentes. Git 2.34.1, Python 3.13.9,
GNU coreutils 8.32 y R 4.6.2.

Se reprodujo el FAIL histórico de v1 en T06. Con el comparador v2
a `1e-9` pasaron 27/27 referencias originales y con la adenda 15/15.
Dos ejecuciones por batería produjeron RDS idénticos entre sí y a los
archivados. Las 42/42 referencias parciales cubren preliminarmente el
75 % de los 56 escenarios. Faltan T14, T21–T29, T38–T40 y T45.

F2-A0 obtiene PASS de preparación funcional y metodológica. Siguen
pendientes la cualificación F2-A1, la implementación, los 56 cotejos
productivos y la aceptación integrada en jamovi. El inventario tecnológico
preliminar está preparado. El piloto sigue sin ejecutar y P01–P18 y
la representación propuesta requieren ratificación específica.

`GIT-F2A0-20261212-b4fb46e` conserva la evidencia externa para revisión
antes de cualquier operación de consolidación o publicación.
[Contrato](1.1.0/F2_BUILDER_CONTRACT_1.1.0.md) ·
[Cierre y huellas](1.1.0/PHASE_F2A0_CLOSURE_1.1.0.md) ·
[Reproducción](1.1.0/VALIDATION_1.1.0.md#referencias-de-f2-a0)

Los estados de Git y autorizaciones que siguen corresponden a cada entrega.

## F1-C.6 — Cierre técnico del motor OLS

**PASS definitivo en R puro, 12 de diciembre de 2026.** El mantenedor
ratificó 5h, 5h-RV y 5i, aceptó INFO-01 de 5i como no bloqueante y
autorizó el cierre documental. F1-C queda cerrada técnicamente.
La consolidación Git sigue pendiente de autorización expresa en
`feature/regression` sobre `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
No se inició F2.

Se verificaron los 20 manifiestos externos y las 354 huellas del
candidato antes del cierre. El SHA-256 de `FINAL.sha256` es
`79cab5640998863d9e54d056f25e000c38c4789ac0ae54c32bfb8202eca42f78`.
El código y las pruebas conservan la identidad aceptada. El expediente
externo `F1-C.6-20261212-4f1983c` separa las actualizaciones documentales,
el diff desde HEAD y la propuesta de consolidación.

| Evidencia reutilizada | Resultado ratificado |
|---|---|
| 5h-RV | 2139/2142 literales y 2142/2142 con tres adjudicaciones previas. Las nueve expectativas de 5c pertenecen a las suites. |
| No regresión | 6427/6427 en diez suites y 71 grupos, 991/991 de 5e, 40/40 recuperaciones, 1362/1362 D71, 226/226 recintos, 149/149 referencias de B. Los 787/787 predicados locales conservan su alcance literal. |
| Reproducibilidad | 162 archivos idénticos entre las dos corridas, 43 checkpoints y 114 archivos comparables idénticos a 5f-RV. |
| 5i | Siete testigos resueltos mediante seis recuperaciones y una protección, más dos protecciones QR. 73/73 comparaciones, 219 recintos, 120 fracciones, 95 evaluaciones de 59 sondas, 34 aproximadas bloqueadas y 23 rechazos deliberados. |

Las familias se solapan. F1-C.6 verificó las matrices archivadas sin
repetir las campañas. El dictamen final registra 0 CRITICAL, 0 HIGH,
0 MEDIUM, 0 LOW y 1 INFO. Las funciones privadas presuponen términos
completos y divisores positivos. No se halló una vía desde ajustes válidos.
Los futuros productores deben distinguir certificado ausente de expansión
vacía y validar los divisores. Los márgenes de 1/16 y 1/32 son técnicos.
F3 conserva la decisión inferencial y el bloqueo de anidamientos aproximados.

[Acta y matriz D36–D75](1.1.0/PHASE_F1C_CLOSURE_1.1.0.md) ·
[Aceptación](1.1.0/F1C_ACCEPTANCE_1.1.0.md#aceptación-final-de-f1-c6) ·
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md)

Los apartados siguientes son informes históricos de cada lote.

## F1-C.5h — Representación subnormal en comparaciones

**PASS exclusivo de F1-C.5h, 12 de diciembre de 2026.** Rama
`feature/regression`, base `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
Se verificaron las 353 huellas de B y las 433 de F1-C.5g. La reproducción
previa confirmó tres ganancias incorrectas y cuatro correcciones con signo.
Los avisos de rango de P_row4 y P_cancel4 pertenecían al arnés.
Expediente `F1-C.5h-20261212-4f1983c` en Dropbox. Prefijos SHA-256 de
`R/regression-compare.R` y `test-regression-comparison-cells.R`
`8f434e3ec889` y `fa4ceb7a3804`, respectivamente.

Con extremos subnormales distintos, las expansiones disponibles permiten
decidir la celda mediante productos cruzados contra el punto medio.
Se conserva el signo y se redondea la suma efectiva por separado. En
dos ganancias y cuatro correcciones el módulo pasa de 2 a 1 mínimo
subnormal. En QR sin certificado, el caso negativo, el empate y el
vecino superior conservan amplitud resuelta y recintos. La ganancia,
delta y diferencia quedan ausentes con `representation_uncertain`.
Se bloquean el numerador y la jerarquía. Las aproximadas siguen bloqueadas.

| Comprobación focalizada | Resultado |
|---|---|
| Campaña de F1-C.5g | 20 comparaciones y 6 signos repetidos. 61 filas ajenas reutilizadas. Los 787 predicados locales conservan su alcance original. |
| Pruebas nuevas | 338/338 en 5 grupos frente a 62 fallos sobre B. Fraction confirma 23 comparaciones y 24 fronteras. El arnés rechaza cinco alteraciones. |
| Nueve suites históricas | 6089/6089 en 66 grupos. Se repitieron 5559 de siete suites y se verificaron 530 de diseño y OLS sin cambios. Sin errores, avisos ni omisiones. |
| F1-C.5e y B | 991/991 por clave, incluidas 8 cotas QR condicionales. Dos gamma aparte. Confirmación 8+8 y referencias 149/149. Pendiente y consulta de tiny46 protegidas, ganancia exacta 10 × 2⁻⁹². |
| RV | 40/40 recuperaciones idénticas, D71 1362/1362 y recintos 226/226. |

En Linux con R 4.6.2 y testthat 3.3.2, la mediana de la comparación
ortogonal en el empate pasó de 1,6 a 2,2 ms y la ordinaria se mantuvo
en 1,4 ms. Son mediciones acotadas con ajustes preparados. El candidato
local queda pendiente de revisión, sin consolidar ni iniciar otros lotes.

## F1-C.5f-B — Representación residual, respuestas subnormales y QR

**PASS exclusivo de F1-C.5f-B, 12 de diciembre de 2026.** Rama
`feature/regression`, base `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
El mantenedor aceptó A para los dos HIGH. Se comprobaron sus 352 huellas
y se reprodujeron los nueve fallos en los tres MEDIUM autorizados.
Expediente `F1-C.5f-B-20261212-4f1983c` en Dropbox. Prefijos SHA-256
de `R/regression-ols.R`, `R/regression-compare.R`,
`R/regression-estimability.R` y `test-regression-representation.R`
respectivamente `f43a36561634`, `777b985b3930`, `14752f679437` y
`3ef0edd97ad7`. Diseño y ocho suites anteriores intactos.

F1C5E-03 separa la incertidumbre de proyección del redondeo de energía,
norma y salida. En ms1 sigma² y en mr1 RSS valen 2⁻¹⁰⁷⁴. Sin cola se
mantiene el subdesbordamiento en los empates respectivos. F1C5E-04 evita
escalar ceros por una potencia infinita. En micro la mejora es cero
certificado y en microplus es positiva fuera de rango. Ninguna comparación
habilita inferencia. F1C5E-05 rechaza con `invalid_fit` los QR incompletos
o no finitos y separa el rango estructural LAPACK del efectivo D62.

| Comprobación | Resultado |
|---|---|
| F1-C.5e por clave | 991/991, incluidos los 25 HIGH y 9 MEDIUM. Pasan 985 filas literales, de las que 2 son adicionales. Se comprueban las 8 cotas QR condicionales originales. |
| Confirmación | 8/8 ajustes y 8/8 puntos. Pendiente 2⁻⁴⁶ protegida, mejora exacta 10 × 2⁻⁹². |
| R 4.6.2, testthat 3.3.2, pkgload 1.5.3 | 5458 + 631 en 66 grupos, sin fallos, errores, avisos ni omisiones. |
| Selección RV y resolución | 40/40 recuperaciones idénticas. C17/C18/C28 152/152, D71 1362/1362, D59 48/48, ajustes perfectos y variantes 33/33, hallazgos 39/39, adjudicaciones 8/8 y recintos 226/226. |
| Ampliación independiente | 149/149 con fracciones, incluidos 37 controles que rechazan radio nulo. |

El piloto detectó reciclaje de vectores y una entrada que repetía un
empate. Se corrigieron sin cambiar expectativas. Las medianas de tiempo
dependen del orden de carga. El control de ms1 pasó de 0,70 a 1,70 ms.
El alcance es focalizado. El candidato queda local, sin consolidar y
pendiente de revisión. F1-C.5f-RV, F1-C.5g, F1-C.6 y F2 siguen sin iniciar.

## F1-C.5f-A — Certificación de proyecciones y ceros ordinarios

**PASS exclusivo de F1-C.5f-A, 12 de diciembre de 2026.** Rama
`feature/regression`, base `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
El árbol inicial coincidía con las 351 huellas de F1-C.5e. Se reprodujo
su FAIL byte a byte. Expediente `F1-C.5f-A-20261212-4f1983c` en Dropbox.
El código local de `R/regression-ols.R`, `R/regression-estimability.R`
y la suite `test-regression-projection-certificates.R` tiene huellas
SHA-256 que empiezan por `232c9c36649a`, `bfce70d56673` y `6e98ae9eaeb2`.
Se mantienen el diseño, la comparación y las siete suites históricas.

F1C5E-01 aplica la cota de proyección a toda la solución pertinente.
Los bloques separados conservan su prueba estructural. Para una
dirección nula y rango hasta cuatro se comprueba por expansión el
punto frente a X y B cuando el cálculo ordinario queda sin resolver.
El testigo devuelve −2⁻⁵² y −1. La confirmación pasa 8/8 ajustes y
8/8 puntos. El barrido da 48 puntos resueltos, 24 ceros certificados
y 48 protecciones por precisión. F1C5E-02 verifica un denominador
común por ortogonalidad exacta. La búsqueda acotada preserva el
bloqueo de la pendiente 2⁻⁴⁶ y la mejora exacta 10 × 2⁻⁹².

| Comprobación | Resultado |
|---|---|
| 991 claves de F1-C.5e | 957 → 982 PASS. Se recuperan 9 y 16 de los HIGH. |
| Oráculo literal del candidato | 976/985, incluidas dos cotas nuevas de gamma. Se comprueban aparte las ocho cotas QR originales que salen del filtro por cambio de método. |
| Pendientes | 5 incumplimientos de F1C5E-03, 2 de 04 y 2 de 05. |
| R 4.6.2, testthat 3.3.2, pkgload 1.5.3 | 4315 + 1143 PASS, 62 grupos, sin fallos, errores, avisos ni omisiones. |
| Selección de RV | 152/152 en C17, C18 y C28. Las 40 recuperaciones coinciden con RV. D71 1164 + 198, recintos 226/226, hallazgos 39/39. |
| Ampliación | 20 rotaciones con rangos 2–6 y 36 ajustes con escalas combinadas, ganancia nula y vecinos positivos. |

En el sondeo acotado, medianas en ms por operación, el ajuste
ordinario pasa de 0,63 a 0,73. En el perfecto con unidades 12 pasa
de 5,50 a 29,50 y en los grupos de 5,25 a 42,75. La consulta
amplificada pasa de 1,20 a 5,90. Coste adicional al verificar
resultados antes ausentes o erróneos. F1-C sigue abierta. Sin
aceptación exhaustiva, cambios de inferencia ni publicación.

## F1-C.5b — Productos y estados numéricos

**PASS focalizado para F1C4-03, F1C4-04 y F1C3-04.** El mantenedor
aceptó F1-C.5a y autorizó F1-C.5b. La rama sigue en
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b` con cambios locales.
Expediente `F1-C.5b-20261212-4f1983c` en Dropbox. Incluye la copia
exacta del candidato y el diff respecto a F1-C.5a.

F1C4-03 pasa de 0 disponible a −2^996. F1-C.5a ya recuperaba el
ejemplo aislado F1C4-04 en 2^-700. F1-C.5b protege también los
soportes acoplados con pérdida y conserva valores independientes.
Las consultas sobre objetos incompletos o sobre una solución
materializada incompatible con las partes internas devuelven
`invalid_fit`. F1C4-02 conserva la recuperación de A1 y A2.

R 4.6.2, BLAS y LAPACK 3.10.0, testthat 3.3.2 y pkgload 1.5.3.
Pasaron 157/157 F1-B, 373/373 OLS, 132/132 estimabilidad y
comparación, 1613/1613 F1-C.5a y 252/252 nuevas. Las 2275 aserciones
previas permanecen idénticas. Cero fallos, errores, advertencias y
omisiones. El sondeo de latencia por lote y las limitaciones de
resolución se registran en el expediente. F1-C.5c queda pendiente
de autorización y F1-C sigue abierta.
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md#12-productos-y-propagación-d72d75)

## F1-C.5a — Resolución numérica por componente

**PASS focalizado de F1C4-02, pendiente de revisión del mantenedor.**
Rama `feature/regression` en `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`
con cambios locales. F1-C.4 obtuvo FAIL y los hallazgos que exceden
F1C4-02 se mantienen abiertos. Expediente
`F1-C.5a-20261212-4f1983c` en Dropbox, con huellas exactas, diff y
reproducción del candidato congelado.

Las transformaciones QR podían perder efectos o producir residuos
espurios finitos pese a un error global compatible con redondeo.
El ajuste ahora verifica la resolución de cada magnitud frente a las
columnas retenidas y recupera casos de soportes disjuntos con
expansiones. A1 pasó de RSS 16 385 y sigma² 5 461,67 a RSS 1 y sigma²
1/3, con los residuos analíticos. A2 pasó de coeficiente −73,90 a
1/3. Un diseño solapado con varianza no resuelta conserva disponible
su coeficiente resuelto y residuos estructurales. La estimabilidad
geométrica y la disponibilidad puntual son estados separados.

R 4.6.2, BLAS y LAPACK 3.10.0, testthat 3.3.2 y pkgload 1.5.3.
Pasaron 373/373 OLS, 132/132 estimabilidad/comparación, 157/157 F1-B
y 1613/1613 aserciones nuevas, con cero errores, fallos, advertencias
u omisiones en las suites. Las tres suites anteriores permanecen
idénticas. La comprobación de rendimiento es descriptiva y focalizada.
El plan posterior distingue F1-C.5b, F1-C.5c, F1-C.5d y F1-C.6.
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md#11-resolución-por-componente-d72-y-d74)
· [Decisiones D66–D75](1.1.0/DECISIONS_1.1.0.md#ratificación-de-la-auditoría-f1-c4)

## F1-C.3 — Aceptación estadística del motor OLS

El 12 de diciembre de 2026 se ejecutó F1-C.3 sobre
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b` tras verificar rama,
seguimiento, referencia viva, 15 archivos del candidato F1-C.2 y 15
huellas del expediente histórico. Solo se actualizó documentación.
Las dos corridas del arnés de R puro produjeron matrices y logs
deterministas idénticos. R 4.6.2, testthat 3.3.2, pkgload 1.5.3 y
BLAS/LAPACK 3.10.0.

| Bloque | Grupos | Aserciones PASS / total |
|---|---:|---:|
| C01–C32 | 32 | 1702/1702 |
| Escalado D59 | 6 | 96/96 |
| Controles históricos D59 | 6 | 66/66 |
| Complementos | 21 | 234/235 |
| Revisiones adicionales E1–E3 | 3 | 24/25 |
| Adenda analítica | 2 | 18/18 |
| No regresión focalizada F1-C.2, OLS y F1-B | 27 | 662/662 |

**Veredicto global FAIL.** En 36 comparaciones con ganancia analítica 0,5
y diferencia cruda de RSS negativa, D65 calculó una mejora geométrica
compatible con 0,5 y devolvió cero en todos los casos. Con δ = 0,9e-7
QR y SVD eligieron rango 1, con diferencia máxima de ajuste 4,50e-8
frente a presupuesto 1e-8. La adenda reprodujo el ángulo entre una
columna QR y la bisectriz SVD sin cambiar el dictamen de la aserción.

El expediente `F1-C.3-20261212-4f1983c` conserva el arnés, las
matrices, los presupuestos, la comparación de rendimiento acotada,
los logs y los diffs documentales. No se modificaron las tolerancias.
Se propone mantenerlas provisionales, revisar la adjudicación de
igual rango con espacios distintos y auditar la regla de D65 ante
una ganancia geométrica resoluble. F1-C.4 requiere autorización.

## F1-C.2 — Estimabilidad y comparación efectiva

El 12 de diciembre de 2026 se ejecutó F1-C.2 autorizada sobre
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`. La referencia viva y la de
seguimiento coincidieron. Se verificaron byte a byte las doce rutas
del candidato F1-C.1 antes de modificarlo.

Con R 4.6.2, testthat 3.3.2, pkgload 1.5.3 y BLAS/LAPACK 3.10.0,
`testthat::test_local` dio 132/132 para D63 y D65 en 10 grupos,
373/373 para el motor en 8 grupos y 157/157 para F1-B en 9 grupos.
Las corridas tuvieron cero fallos, errores, advertencias y omisiones.
Las tres aserciones de identificación provisional de F1-C.1 se
actualizaron para exigir las máscaras evaluadas.

Se reprodujeron ceros aparentes en F1-C.1 por pérdida de una
coordenada de respuesta durante la transformación QR o el escalado
triangular. El motor señala los resultados afectados. La forma dual
recuperó una función subnormal con los efectos retenidos intactos.
Una comparación conservó mejora de RSS igual a 1 con ambos RSS fuera
del rango de double. La prueba cercana al corte confirmó que el
rango QR 2 admite una función que la solución SVD de rango 1 descarta.
Aprobación exhaustiva y revisión de tolerancias se reservan a F1-C.3.
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md#8-consultas-de-estimabilidad-y-evaluación-d63)

## F1-C.1 — Motor OLS con QR

El 12 de diciembre de 2026 el mantenedor ratificó D62–D65 y autorizó
F1-C.1 sobre `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
HEAD, seguimiento y referencia viva coincidieron. El árbol de entrada
reproducía la entrega F1-C.0. Se implementó el motor puro en
`R/regression-ols.R`, con QR efectivo, base fila derivada de R y
estados de ajuste, representabilidad y precisión residual.

Con R 4.6.2, testthat 3.3.2, pkgload 1.5.3 y BLAS/LAPACK 3.10.0,
`testthat::test_local` dio 373/373 aserciones OLS en 8 grupos y
157/157 para F1-B en 9 grupos. Ambas corridas tuvieron cero fallos,
errores, advertencias y omisiones. Se mantuvieron las huellas de
F1-B y del expediente experimental. En el caso predefinido de
discordancia, el rango fue 2 con QR y 1 con SVD normalizada, de
acuerdo con los cortes distintos de D62 y D56.

La identificabilidad se devuelve como pendiente. Consultas, anidamiento
y comparaciones efectivas quedan para F1-C.2. La matriz productiva
C01–C32 y los 66 controles se reservan para F1-C.3. El expediente
`F1-C.1-20261212-4f1983c` conserva logs, código, diff y huellas.
[Contrato de salida](1.1.0/F1C_OLS_CONTRACT_1.1.0.md#7-salida-del-ajuste) ·
[D62–D65](1.1.0/F1C_RATIFICATION_1.1.0.md)

## F1-C.0 — Especificación del motor OLS

El 12 de diciembre de 2026 se verificaron HEAD, seguimiento local y rama
viva de GitHub en `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`, con árbol
inicial limpio. Se cotejó el contrato de identidad de
`R/regression-design.R` y se verificaron las 15 huellas del expediente
experimental. El PASS de F1-B se conserva como evidencia previa.

El sondeo focalizado en R 4.6.2 (BLAS/LAPACK 3.10.0) dio rangos
QR/SVD normalizados de 2/2, 3/3, 3/3 y 8/8 para C11, C12, C29 y C30,
respectivamente. Un barrido mostró desacuerdo 2/1 para una dirección
débil cerca del umbral. El diseño se examinó con dos sondeos focalizados,
sin ejecutar aserciones productivas. `git diff --check` pasó y se
comprobó el espacio en blanco de los tres documentos nuevos. La
aceptación de C01–C32 y D59 queda para F1-C.3 según la planificación
ratificada en F1-C.1.
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md) ·
[Matriz y sondeo](1.1.0/F1C_ACCEPTANCE_1.1.0.md) ·
[Ratificación posterior](1.1.0/F1C_RATIFICATION_1.1.0.md)

## F1-B.5 — Cierre formal

El 12 de diciembre de 2026 el mantenedor aceptó el PASS de F1-B en R
puro y autorizó su cierre y consolidación en `feature/regression` sobre
`ad4824ddd381c469352d5c66457298685433ed85`. El manifiesto de F1-B.4 y
las huellas de código y pruebas se verificaron. El cierre reutiliza
627/627 aserciones de testthat en 36/36 grupos, B01–B24 24/24 y A01–A09
9/9. La cualificación nativa sigue en F6/F8 y F1-C queda pendiente de
autorización independiente. [Documento de cierre](1.1.0/PHASE_F1B_CLOSURE_1.1.0.md)

## F1-B.4 — Corrección y aceptación en R

Sobre el árbol de `feature/regression` en `ad4824d` se reprodujeron
A01–A03 sobre la copia exacta auditada en F1-B.3. MED-01 se resuelve
rechazando la codificación `bytes` en el validador compartido de IDs
antes de comprobar duplicados o aplicar correspondencias. MED-02 se
resuelve admitiendo solo las clases exactas de factor base y factor
ordenado base, también en etiquetas, orden y expansión. Se añadieron
19 aserciones de regresión. [Contrato](1.1.0/ARCHITECTURE_1.1.0.md#contrato-f1-b)

Con R 4.6.2, testthat 3.3.2 edición 3 y pkgload 1.5.3, pasaron 9/9
pruebas adversariales y 627 aserciones de testthat. Se conservaron
las 608 aserciones históricas, con los mismos recuentos por grupo, y
los 27 archivos de comparaciones de F1-B.2 resultaron idénticos byte a
byte. El expediente conserva el B21 original y su variante corregida.
`git diff --check` terminó con código 0 y los dos archivos nuevos
pasaron el chequeo de espacios. El índice quedó vacío.
[Matriz](1.1.0/VALIDATION_1.1.0.md#resultado-de-f1-b4)

Se recomienda el cierre de F1-B tras revisión y autorización del
mantenedor. INFO-01 y el seguimiento obligatorio de F1A-01 y F1A-02
permanecen en F6/F8, junto con la cualificación nativa de mapeo, Output
y pesos.

## F1-B.2 — Aceptación exhaustiva en R

El mantenedor reprodujo las pruebas de F1-B.1 y autorizó la aceptación
sobre el árbol local de `feature/regression`. HEAD, seguimiento y remoto
vivo coincidían en `ad4824ddd381c469352d5c66457298685433ed85`. Las huellas
del núcleo y de sus pruebas focalizadas coincidieron con F1-B.1.
Las comparaciones R se efectuaron sobre ese mismo candidato.

B01–B24 obtuvo **24/24 PASS, 434 aserciones**. La variante corregida de
B21 y los dos complementos añadieron 36 aserciones. Se reprodujeron
las 138 aserciones focalizadas, con **608 PASS en total**, 0 fallos,
0 errores, 0 advertencias y 0 omisiones. Los IDs y las máscaras se
cotejaron contra anotaciones independientes. B21 fue la única discrepancia
del expediente observada, entre la nota y los datos usados. La variante
queda registrada junto al original. [Matriz y alcance](1.1.0/VALIDATION_1.1.0.md#resultado-de-f1-b2)

El expediente de Dropbox contiene contrato y fixtures originales,
oráculos literales, variante B21, adaptador de testthat, ejecutor
`run.sh`, manifiestos SHA-256, matriz TSV, comparaciones por escenario,
estados Git y registros de ejecución. Desde la raíz del checkout, usar
`bash ruta/al/expediente/run.sh directorio_nuevo` con destino fuera del
repositorio. El ejecutor verifica rama, SHA y huellas y aplica
`testthat::test_local` con el filtro focalizado indicado por el mantenedor.
Una segunda ejecución mediante `run.sh` reprodujo la matriz y los 27
archivos de comparaciones byte a byte. `git diff --check` terminó con
código 0. La revisión de espacios de los dos archivos nuevos de F1-B.1
tampoco emitió diagnósticos. El índice quedó vacío.

Se recomienda autorizar F1-B.3 para revisión independiente. F1-B sigue
abierta. La cualificación nativa de mapeo, Output y pesos queda en F6/F8.

## F1-B.1 — Preparación productiva de datos

El 12 de diciembre de 2026 el mantenedor autorizó la implementación
focalizada. El árbol inicial estaba limpio en `feature/regression`, con
HEAD, seguimiento y referencia viva de GitHub coincidentes en
`ad4824ddd381c469352d5c66457298685433ed85`. El acceso SSH directo falló
por resolución DNS y la comparación de GitHub devolvió `identical`,
0 commits por delante y 0 por detrás.

### Contrato interno

- `.saraRegressionPrepare(data, response = NULL, covariates, factors, original_id, active, original_ids = NULL, case_label = NULL, order_by = NULL)`
  recibe un `data.frame` base en orden runtime. El llamador declara la
  unión de predictores requeridos por todos los bloques como dos vectores
  de nombres de columna. `character()` representa un rol sin predictores.
  Las repeticiones dentro de un rol se reducen conservando el primer
  nombre. Los roles de respuesta, covariable y factor son excluyentes entre
  sí. La respuesta y las covariables son enteros o reales sin clase.
  Los factores conservan su clase, incluidos los ordenados. Los roles
  auxiliares admiten columnas lógicas, numéricas, de texto o factores.
- `original_id` y `active` son vectores alineados posicionalmente con
  `data`. Los IDs son texto no vacío o números finitos, únicos y sin
  ausencias. `active` es lógico sin ausencias. Cuando se proporciona,
  `original_ids` contiene el universo completo en orden original, en el
  mismo dominio de IDs e incluyendo todos los del runtime. Las filas del
  universo omitidas por el runtime se contabilizan como filtradas. Sus
  datos y otros motivos quedan fuera de observación.
- `status` vale `ok` si hay muestra de ajuste y `empty_sample` si
  queda vacía. Ambos estados incluyen el resultado completo.
  `incomplete_selection` identifica una respuesta sin seleccionar.
  `invalid_input` identifica errores de contrato mediante `code`,
  `field` y, cuando procede, `column`.
- `masks` contiene `active`, `predictors_valid`, `response_valid`,
  `valid` (predictores y respuesta válidos), `analysis` (activa y
  válida) y `prediction_potential` (activa con predictores válidos),
  todas en orden runtime. `masks$original` usa las filas del universo
  original y vale `NULL` si se desconoce. En ese caso los recuentos
  globales original y filtrado valen `NA`, y el resto se calcula con
  las filas entregadas. `counts$primary` incluye el total para cada
  categoría de D61, con cero para transformaciones en F1-B.
- `rows` se alinea al universo original cuando se conoce y al runtime
  en otro caso. Incluye ID, posiciones original, runtime, analítica y
  diagnóstica, clasificación principal y, si se piden, etiqueta y valor
  auxiliar. Una posición desconocida o inaplicable vale `NA`.
  `exclusions` registra una fila por motivo e ID, incluso si hay varios
  predictores afectados o la fila también está filtrada. Distingue
  `missing` (incluido un nivel `NA` de factor) y `non_finite`
  (`NaN` y ambos infinitos cuantitativos).
- `analysis` y `candidates` llevan `original_id` alineado con sus datos
  tipados en orden runtime. La primera contiene respuesta y predictores,
  la segunda solo predictores. `factor_levels` conserva los niveles
  declarados y los observados en la muestra analítica en orden de
  declaración. Las etiquetas pueden faltar o repetirse. Los nombres de
  fila carecen de función identificadora.
- `diagnostic$runtime_positions` ordena las filas analíticas con orden
  disponible. Sin auxiliar, se usa la secuencia original conocida.
  Con auxiliar, el orden es ascendente, con niveles declarados para
  factores y orden radix para texto. La posición diagnóstica se asigna
  antes de seleccionar las filas analíticas para conservar huecos. Los
  valores auxiliares ausentes o no finitos se conservan en el mapa y
  carecen de posición en esa secuencia. El desempate usa posición
  original cuando se conoce. Si falta el universo, la posición runtime
  da un orden reproducible marcado como `runtime_only`. El tratamiento
  estadístico de huecos y retardos se decide en F4.
- `.saraRegressionExpandRows(values, original_id, target_ids)` recibe un
  vector lógico, numérico, de texto o factor alineado con IDs explícitos.
  Devuelve `status = "ok"`, los IDs de destino y `values` alineados por
  ID con ausencias tipadas fuera de las filas suministradas. Valida ambos
  mapas y rechaza IDs de origen ajenos al destino. La expansión original
  requiere que el llamador suministre el universo conocido como destino.

### Correspondencia y pruebas

D26–D29 se materializan en las máscaras, la muestra común y los dos
registros por fila. D30 queda preparado mediante `counts` para el futuro
Model Fit. D31–D32 se reflejan en la independencia del ajuste respecto al
orden y etiquetas y en la conservación de posiciones. D33 delimita
`candidates` a predictores disponibles. D34 se acepta en F1-B.2. Para D35,
la deduplicación de nombres del mismo rol solo identifica columnas
requeridas, y el análisis de términos y de rango corresponde a F2 y F1-C.
D61 rige la clasificación primaria. La validación de transformaciones
permanece reservada para F2. La preparación es de R base, conserva una
fila por ID y no altera los objetos de entrada.

Código local en [regression-design.R](../../R/regression-design.R) y
[test-regression-design.R](../../tests/testthat/test-regression-design.R).
Se ejecutaron solo las 7 pruebas del archivo nuevo con testthat edición 3,
R 4.6.2, testthat 3.3.2 y pkgload 1.5.3. Versiones instaladas de jmvcore
28.3 y jmvtools 28.4. Resultado final de 138 PASS, 0 FAIL, 0 WARN,
0 SKIP y 0 errores. Las expectativas se escribieron independientemente
del núcleo. El estado Git, incluidos archivos ignorados, fue idéntico
antes y después de la prueba. `git diff --check` terminó con código 0
y la comprobación de espacios de los dos archivos nuevos tampoco emitió
diagnósticos. El índice quedó vacío.

```bash
sara_f1b_tmp=$(mktemp -d) || exit 1
export TMPDIR="$sara_f1b_tmp"
Rscript --vanilla -e 'testthat::test_local(".", filter = "^regression-design$", reporter = "summary", stop_on_failure = TRUE, stop_on_warning = TRUE)' >"$TMPDIR/test.log" 2>&1
```

Se recomienda autorizar F1-B.2 para cotejar B01–B24 con el adaptador de
prueba independiente. F1-B sigue abierta. El contrato nativo y el guardado
por fila se cualificarán en F6/F8.
[Criterios](1.1.0/VALIDATION_1.1.0.md#aceptación-productiva-de-f1-b)

## Evidencia previa de regresión

F1-B.0 consolidó D11–D60 sobre `f29038a8715e051ec94a4cbf6c009dd254ce77a8`. Verificó las 15 huellas del expediente y separó la evidencia experimental de la aceptación productiva. [Evidencia y criterios](1.1.0/VALIDATION_1.1.0.md#evidencia-experimental-del-11-de-diciembre-de-2026)

F1-A.5 registra PASS automatizado y manual de A1–A6 para el prototipo Linux sobre `77c3dbe445464a7a40e3aaefdccfd993659b6cc5`. Se verificaron los guardados manuales y se conservaron las incidencias para las fases del candidato. [Informe de cierre F1-A](1.1.0/PHASE_F1A_CLOSURE_1.1.0.md)

El expediente de regresión independiente recoge la evidencia y el [cierre de Fase 0 de 1.1.0](1.1.0/PHASE_0_CLOSURE_1.1.0.md).

F0-RF resolvió las cuatro incidencias de F0-R sobre la base `7a19230cc6533e07d1911bd227f31f29b16dbe9a`. El cierre documental queda preparado para autorización de commit y push. [Correcciones y verificación](1.1.0/PHASE_0_CLOSURE_1.1.0.md#revisión-y-corrección-documental)

## 6D — Rechazos de distribuciones y mensajes gráficos

Base `459edb646c4dd8de8d1e3269b62684e5eb95c7a1`, con checkout limpio y HEAD, seguimiento y remoto coincidentes en `task/6-presentation`. El checkpoint valida parámetros activos y listas al inicializar las dos distribuciones. Ante rechazo se ocultan las salidas y se conserva la condición nativa localizada, incluido el código cuando existe. Las salidas activas vuelven al corregir la entrada o cambiar a una familia válida. La media Normal `NaN` conserva las rutas históricas de tablas y gráficos.

El pie de distribución usa el ancho del dispositivo y las métricas de su fuente. Se conservan el contenido localizado, la precisión de las cifras y los saltos explícitos. El diseño reserva la altura del pie multilínea. Los avisos de Lorenz, Q-Q, normalidad y grupos vacíos usan también el ancho disponible. El esquema versionado, las opciones, los IDs y los catálogos permanecen intactos.

R local 4.6.2 con jmvcore 28.3 dio 328 PASS en seis archivos focalizados. R integrado 4.5.0 con jmvcore 2.7.12 dio 35 PASS en la regresión 6D. Ambos recuentos tuvieron cero fallos, advertencias y omisiones. La nueva prueba verifica el rechazo y la recuperación con ID de análisis, además del texto completo de t(1) en EN/ES/CA a 900 y 340 px. La compilación, equivalencia estricta, GUI y OMV del checkpoint quedan pendientes de la corrida Linux. La aceptación manual corresponde al mantenedor. [Validación local](VALIDATION.md#6d--rechazos-y-ancho-de-los-mensajes-gráficos)

## 6C — Cierre técnico

ChatGPT Módulo saRa confirmó `6C-local-r7` para `459edb646c4dd8de8d1e3269b62684e5eb95c7a1` con 39 PASS, 0 FAIL, 0 pendientes y equivalencia numérica estricta. La aceptación visual se aplaza al cierre acumulado de fase 6.

Incidencias instrumentales resueltas en los commits `0c78938` (título desde el YAML de análisis), `ea97b7d` y `c101e68` (campos continuos sin `trimLevels` ni metadatos de niveles, preservando los campos categóricos), `4df5cbb` (selección del análisis reabierto por ID y títulos nativos) y `459edb6` (restauración del par completo de Wilcoxon). La incidencia funcional de visibilidad ordinal se corrigió en `b7298a7`.

## 6C — Visibilidad de la tabla ordinal reconstruida

Base `0c78938e56380efba2ba91dbdba2c4e8191f6a62`, con HEAD, seguimiento y referencia remota coincidentes en `task/6-presentation` y checkout limpio al inicio. En `6C-local-r2` pasaron build, contratos, equivalencia numérica y `en-numSummary`. El diagnóstico de Dropbox `en-ordSummary-t4utfge0/diagnostico-timeout.json` muestra el título correcto y la tabla `indicesord` con las etiquetas N, Median, Min y Max, sin variables.

`.initIndicesTableOrd()` añade la tabla nueva después de que jmvcore evalúe el predicado de visibilidad de la tabla original. La sustitución quedaba visible y creaba cuatro columnas de etiquetas. El checkpoint aplica `setVisible(FALSE)` al reemplazo y regresa antes de crear columnas si no hay variables. Conserva el esquema, las opciones, los IDs y la ruta con selección. La revisión de reemplazos de tablas de primer nivel confirmó que Normalidad y Wilcoxon ya fijan explícitamente la visibilidad cuando falta la selección requerida.

La regresión con un ID de análisis reprodujo cuatro fallos en el código base en ambos runtimes (visibilidad y columnas al abrir y al retirar la selección). Tras el cambio, las pruebas de estados 6C, almacenamiento ordinal y títulos reconstruidos dieron 60, 59 y 33 PASS por runtime, sin fallos, avisos ni omisiones. R local 4.6.2 con jmvcore 28.3 y R integrado 4.5.0 con jmvcore 2.7.12. Git 2.34.1, jmvtools 28.4, metadatos Flatpak 2.7.27 y ejecutable jamovi 2.7.30.0. El candidato queda pendiente de build y recorridos GUI/OMV locales y de aceptación manual en jamovi. Se mantiene el oráculo GUI. [Validación local](VALIDATION.md#6c--estados-y-reapertura-en-jamovi)

## 6C — Estados de selección y notas de normalidad

El checkpoint que contiene este informe implementa F6-05 y F6-06 sobre `1cfb823`. Los predicados nativos de resultados condicionan tablas y gráficos a la selección y a las opciones activas. Wilcoxon aplica la comprobación de pares completos a todas sus salidas y omite filas de pares parciales. Normalidad reconstruye la tabla para evitar notas en caché y agrega la explicación de parámetros estimados sólo a celdas KS con p-valor finito. Conserva los diagnósticos de las pruebas fallidas. Las distribuciones mantienen sus salidas iniciales y el rechazo de parámetros queda en F6-07.

R 4.6.2 y jmvcore 28.3. Las pruebas focalizadas dieron 46 PASS para los estados de 6C y 59 PASS para las notas de normalidad, con 0 FAIL, 0 WARN y 0 SKIP. La captura numérica del candidato se ejecutó en R local y pasaron `bash -n`, `--help` y `git diff --check`. Compilación, comparación contra 6B y recorridos GUI/OMV pendientes en Linux. El checkpoint queda pendiente de aceptación manual en jamovi. [Validación local](VALIDATION.md#6c--estados-y-reapertura-en-jamovi)

## 6B — Confianza efectiva y mensajes de Lorenz

El mantenedor comunicó el dictamen independiente favorable de 6A y autorizó su cierre técnico. La corrida registró 33 PASS, 0 FAIL y 0 pendientes en 3 min 28 s, sobre `8bc8c6b` con el automatizador `19a48ca`. Se cotejaron los manifiestos de los 373 artefactos. La aceptación visual se reserva para la revisión acumulada.

Se corrigieron «Desviación estándar geométrica» y «Desviació estàndard geomètrica». El contrato de 6B exige esas cadenas por separado en los PO y los catálogos compilados. El formateador de confianza aplica el redondeo de R al texto, retira ceros finales, conserva valores pequeños en notación científica y aumenta precisión para impedir mostrar como 100 % una confianza inferior. Wilcoxon toma el nivel efectivo del mismo cálculo de DescTools que produce los límites. Los gráficos conservan sus datos y coordenadas. Lorenz envuelve cada línea del mensaje por separado y conserva el motivo localizado.

El mantenedor aceptó para 1.0.1 el formato nativo de las celdas numéricas y autorizó publicar el avance `76a8a1d`. La decisión conserva los valores, tipos, exportación y OMV. Las reglas de presentación se mantienen en el texto de confianza, los títulos y las etiquetas gráficas donde son aplicables. [Decisión F6-03](DECISIONS.md#f6-03--formato-numérico-nativo-en-101)

**Cobertura de F6-04.** La prueba focalizada de Wilcoxon distingue una mediana ausente (`NA`) y verifica la nota localizada cuando no hay observaciones completas. La prueba de celdas nativas distingue `NA`, `NaN` e infinitos con signo. La ruta de resultados de rangos conserva el valor indefinido y la nota de causa cuando se conoce. Los contrastes de Lorenz verificaron por separado valores negativos, suma cero y ausencia de observaciones, con el encabezado en una línea distinta del motivo. El recorrido GUI comprueba los límites no acotados de Mann–Whitney y captura los tres estados de error de Lorenz en EN/ES/CA.

La revisión independiente de `6B-local-r2` confirmó 12 PASS, 0 FAIL y 0 pendientes para `1cfb823699e6b7fc8c8d0be00aeaaa45625be61c`. El selector de Mann–Whitney buscaba «Group median confidence intervals» y se corrigió a «Median CIs», la etiqueta de `umw.u.yaml`. Un arranque del escritorio aislado de Wilcoxon terminó con código 134 y se recuperó al reanudar la corrida. El cierre técnico mantiene la limitación F6-03 y aplaza la aceptación visual hasta el cierre acumulado de fase 6.

El automatizador valida la traducción aprobada, compara el esquema exacto y los resultados numéricos de los métodos exacto y bootstrap, y captura los estados de Mann–Whitney, Wilcoxon y Lorenz en EN/ES/CA. La compilación JMO y la GUI se verificaron en la terminal Linux. La evidencia de esa corrida se conserva para el cierre acumulado. [Validación local](VALIDATION.md#6b--verificación-híbrida-de-presentación)

## 6A — Capitalización, nomenclatura y ayuda

Base `769dbf3` de `maintenance/1.0.1`, rama `task/6-presentation`. Las modificaciones de ejecución del módulo se limitan a metadatos de texto de YAML, catálogos y nueve cabeceras nativas regeneradas. Los títulos de tablas y gráficos usan title case en EN en el alcance revisado, mientras que los controles mantienen sentence case. Se distinguen, por ejemplo, `Median Confidence Intervals` y `Median confidence intervals`. Se normalizaron Goodman–Kruskal, Somers’ d y Theil’s U. El cuadrado de Spearman se rotula como ρ al cuadrado y conserva `spearmanR2`. Se explicita que f es el mayor de las dos probabilidades direccionales de superioridad, se aclara la ayuda de SP50/SP80 y se corrigió la prueba indicada para los pares de Wilcoxon.

Se compararon los 38 YAML con mantenimiento. Hubo deltas de texto en 16 archivos. Coincidieron IDs, opciones, tipos, valores por defecto, visibilidad, expresiones y estructura. Los dos catálogos nativos quedaron en 593 claves traducidas cada uno, con 29 altas y 31 bajas. Se conservó la traducción de todas las claves comunes. `msgfmt --check-format` pasó en ambos idiomas. R 4.6.2, jmvtools 28.4 y jmvcore 28.3. La preparación nativa aislada detectó jamovi 2.7.30 y reprodujo las cabeceras byte a byte, incluidos los espacios de fin de línea del generador. Pasaron 40 aserciones focalizadas en R y diez pruebas Python de infraestructura GUI.

El ejecutor GUI de 6A reutiliza fixtures, CDP y oráculos numéricos de los recorridos ordinal y Wilcoxon de fase 5. El build local, la GUI y la reapertura del OMV quedan pendientes de la verificación híbrida. El checkpoint se publica para revisión independiente. [Comandos y comprobaciones](VALIDATION.md#6a--verificación-híbrida-de-presentación)

### Automatizador de aceptación 6A

La revisión independiente de `8bc8c6b01a26f49a4b28986cd6b69b1a68724da0` fue favorable. `ejecutar_6A.sh` fija ese árbol e invoca desde una sola entrada el build aislado, la integridad de esquemas y ayudas, la comparación numérica por ID y los recorridos GUI y OMV. Se reutilizan los checkpoints de 5F, el capturador CDP y los escenarios y evidencias de fase 5. Las ayudas se comprueban en el JavaScript y los catálogos compilados. El módulo instalado queda protegido y se compara por huellas antes y después.

Pasaron tres pruebas nuevas del ejecutor, diez pruebas de infraestructura GUI, los comandos de ayuda y sintaxis, el cotejo con las definiciones nativas de la preparación anterior y la comparación R exacta de nueve fixtures pequeños. La compilación JMO y las sesiones gráficas se reservan para la terminal local. [Ejecución y cobertura](VALIDATION.md#6a--verificación-híbrida-de-presentación)

## Aceptación de fase 5 — recorridos automatizados

El candidato es `b2cc623448ab14a7256addb43ddb59c27601a5e0`. La preparación partió de `task/5-refactoring` limpia en `8eea3976225cb0a59e103fdddd107473b7fb14d1`, igual a la referencia de seguimiento. La consulta SSH al remoto vivo no se pudo resolver por DNS.

`ejecutar_aceptacion_5.sh` reutiliza los escenarios CDP bivariantes y Wilcoxon, el oráculo archivado de distribuciones y el escenario archivado de categorías con reapertura del OMV. Verifica el JMO instalado y las entradas históricas, conserva capturas y huellas por bloque y genera el dossier HTML. Con Python 3.13.9 pasaron las diez pruebas de infraestructura GUI y la prueba dedicada de reanudación, fallo y detección de alteración. Pasaron la sintaxis de los tres lanzadores, dos preparaciones consecutivas con el JMO y los archivos reales, y `git diff --check`. La corrida GUI en ES registró PASS en 5A–5C y timeout en 5D. La inspección visual y la aceptación permanecen pendientes. [Protocolo](GUI_VALIDATION.md#validación-visual-y-manual-conjunta-de-5a5e)


En 5D el log registra el rechazo localizado. El predicado rechazaba cualquier `backgroundImage` no vacío, incluido `none`, que es el valor asignado por el cliente instalado cuando retira el recurso. El escenario 5D.3 sólo considera activos los fondos `url(...)`. El ejecutor recupera ese criterio y la estabilidad del estado original. La espera de pintura sigue en la captura. Si vence un plazo, quedan el PNG y un JSON con el estado del DOM, el mensaje, las celdas que siguen pobladas y las direcciones de recursos activos. El intento original carece de un estado posterior al error para comprobar las tres condiciones en esa corrida.

Se verificaron los 75 artefactos de 5A–5C contra sus manifiestos. Dos preparaciones sobre una copia de la salida conservaron `resultados.json` byte a byte. Pasaron la prueba de reanudación existente y un chequeo focalizado con el estado archivado y fallos simulados por separado para mensaje, celdas y gráficos. La reanudación conserva la identidad original y registra por separado la corrección del ejecutor. Pendiente la comprobación GUI de 5D y 5E desde la terminal local.

La reanudación en ES confirmó 5D PASS. El intento `5E-rks58ru8` caducó al buscar «Datos categóricos». El protobuf del OMV contiene el análisis `saRa/catSummary` con el título de resultados «Análisis univariado de datos categóricos». La reapertura archivada de 5E.3 esperaba las tablas y cotejaba el análisis guardado con protobuf. El ejecutor selecciona ahora el contenedor `catSummary`, comprueba el panel `saRa-catSummary` y valida el título localizado por separado. Ante timeout conserva el PNG y el estado CDP si la página está disponible y registra la fase y la indisponibilidad de CDP si el arranque no llegó a exponerla.

Verificados los 93 artefactos de 5A–5D. Dos preparaciones sobre una copia conservaron el resumen JSON por bloque byte a byte. El chequeo focalizado simuló selección por ID, rechazo de título inesperado y diagnóstico con y sin CDP. Sólo queda ejecutar 5E en la terminal Linux y revisar el dossier.

La ejecución final en ES verificó los cinco bloques y sus 167 artefactos, con 5 PASS y 0 FAIL. El mantenedor comunicó 11 PASS y 4 FAIL visuales. Se cotejaron las 12 capturas de estado ordinal de inicio y retirada de GUI-2 bajo su manifiesto fijado, el ZIP 5D.3 y los PNG completos de t recuperada. La comparación confirma dos incidencias preexistentes. Se propone cierre condicionado, pendiente de decisión expresa, y seguimiento de los cuatro FAIL en F6-05 y F6-08. El código funcional de `b2cc623` queda intacto. [Desglose y referencias](GUI_VALIDATION.md#resultado-final-comunicado-por-el-mantenedor)

### Cierre condicionado e integración

ChatGPT Módulo saRa emitió dictamen favorable sobre `a4120f9edd7926d88964a3b798b6ba5793139e9f`. El mantenedor aprobó el cierre condicionado por equivalencia funcional y gráfica y la integración, conservando 11 PASS y 4 FAIL visuales. Los cuatro FAIL se trasladan a F6-05 y F6-08. La rama de mantenimiento y su referencia viva partían de `2b1d7b7`, ancestro del checkpoint revisado. La rama de trabajo y su referencia viva coincidían en `a4120f9`. Pasaron `git fsck --connectivity-only --no-dangling` y la comparación del árbol funcional con `b2cc623`. La integración avanzó por fast-forward.

## Instalación para la aceptación manual y aprobación de fase 6

El mantenedor comunicó que ChatGPT Módulo saRa aprobó `940dec632759bb62d460148b9c9f6843a0b381f2` y ambos bloques preparatorios. HEAD, seguimiento y remoto vivo coincidían y el árbol estaba limpio. Autorizó instalar el JMO de `b2cc623` en jamovi Linux y registrar las precisiones del inventario de fase 6.

Se copió el módulo anterior `b8f0774` fuera del directorio activo, se cotejó la copia con su origen y se verificó un manifiesto de 881 archivos. El primer intento con `jmvtools::install()` rechazó el JMO precompilado por no hallar un `DESCRIPTION` de proyecto y se comprobó que la instalación anterior seguía intacta. La interfaz nativa `flatpak run --unshare=network org.jamovi.jamovi --install` terminó con código 0. El registro incluye mensajes de cierre `ConnectionLostException`. La comprobación posterior verificó los 881 archivos instalados byte a byte contra el JMO, con versión 1.0.0 y build `b2cc623448ab14a7256addb43ddb59c27601a5e0`. Los 57 archivos del kit seguían coincidiendo con el manifiesto.

Se prepararon las instrucciones para 15 revisiones visuales y cinco recorridos interactivos del mantenedor. La instalación verificada no acredita ninguna de esas comprobaciones. Se registraron las precisiones aprobadas de terminología, capitalización, formato numérico y estados iniciales. La implementación de fase 6 y la integración siguen pendientes de autorización. [Instrucciones](GUI_VALIDATION.md#validación-visual-y-manual-conjunta-de-5a5e) · [Inventario aprobado](PHASE_6_INVENTORY.md)

## Preparación manual de fase 5 e inventario de fase 6

El mantenedor comunicó la aprobación de `8f6ac5735021d8526bfc6144bf0426a904d5e6f6`, del protocolo conjunto 5A–5E y del plan general de fase 6. El checkout inicial estaba limpio y HEAD, seguimiento y remoto vivo coincidían. La preparación reutilizó el JMO `b2cc623448ab14a7256addb43ddb59c27601a5e0` con SHA-256 `44243e01ff858aec7d43f7ef9d5eb764c255d36e4f77ba0dc4ea01b0daf4f145` y coincidencia del `build-hash` interno. El generador local verificó los ZIP de 5B–5E y los elementos usados del manifiesto GUI-2. Produjo 15 fixtures, dossier A4 de siete páginas, hoja de 20 comprobaciones sin calificar, PNG seleccionados, mapa de diferencias de Pie para ambos temas y lanzador.

Se verificaron los 57 archivos del manifiesto al guardar en la carpeta sincronizada. SHA-256 del manifiesto `211d20d1c69765aee912bc19d03c8298a2c002520b0d8d973e580cb1f4b279eb` y del dossier `465be70543e5a45af9eb8c081ffaac0accb8b0e4dc9d06e2aac9e4b75a4d26fb`. Se cotejaron 20 IDs únicos y 15 fixtures y se comprobó que el lanzador rechaza un módulo ausente. La apertura real y la puntuación quedan pendientes del mantenedor con una instalación autorizada. [Kit en Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation/aceptacion-fase-5)

El inventario F6-01–07 identifica rutas, funciones, IDs, traducciones actuales y propuestas, reglas de presentación numérica y los doce estados iniciales inferidos de esquemas y código, con evidencia de interfaz donde ya existe. Se propone reutilizar los oráculos, comparadores y checkpoints de 5F en la terminal Linux. La revisión de los criterios específicos precede a la autorización de implementación. [Inventario](PHASE_6_INVENTORY.md)

## 5F — Cierre técnico y equivalencia acumulada

El mantenedor comunicó la aprobación de ChatGPT Módulo saRa tras revisar directamente en Dropbox la ejecución de `68984e91034c9e0187de31c69f82a811d2974270`. Autorizó cerrar 5F y la fase 5 por equivalencia automatizada para `b2cc623448ab14a7256addb43ddb59c27601a5e0`, frente a `2b1d7b7bde308fbfab6b3565c09aa25b73f27fe3`. Al documentar el cierre, HEAD, seguimiento y remoto vivo coincidían en `68984e9` y el árbol estaba limpio. El diff entre el candidato funcional y el checkpoint de ejecución conserva el árbol funcional.

Se cotejó `5F-local/identidad.json` y el SHA-256 de los 136 archivos de los 15 manifiestos. La corrida principal reutilizó las tres unidades de 5F.1 y completó las otras doce en 6 min 2 s según `progreso.log` (07:51:57–07:57:59 UTC). Las seis unidades de equivalencia estricta coincidieron en ambos runtimes. La preparación reprodujo el R versionado y comparó árboles de salida idénticos. Los catálogos extraídos conservaron las 595 entradas de cada idioma ES/CA y sus traducciones. Pasaron las comprobaciones de Node, Python y Bash.

| Suite | Referencia PASS | Candidato PASS | FAIL | WARN | SKIP |
| --- | ---: | ---: | ---: | ---: | ---: |
| R local 4.6.2 y jmvcore 28.3 | 3403 | 3620 | 0 | 0 | 3 |
| R integrado 4.5.0 y jmvcore 2.7.12 | 3401 | 3618 | 4 | 3 | 0 |

Las incidencias de ambas suites coincidieron con las firmas históricas. Respecto a 5E.2, la diferencia de un PASS en cada suite corresponde al archivo del chequeo estático, que pasó de 143 a 142 aserciones focalizadas al ampliar la cobertura. Los resultados completos, capturas, comandos y manifiestos se conservan en `5F-local`. El resumen generado registra el estado previo a la aprobación técnica y se preserva como evidencia de ejecución. [Evidencias en Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation/5F-local)

El flujo híbrido permitió ejecutar las comprobaciones costosas fuera de Codex y revisar posteriormente los resultados a partir de los checkpoints. No se repitieron suites ni matrices para este cierre documental. Se mantienen las diferencias de renderizado de Pie y las incidencias históricas. Quedan pendientes la inspección visual humana, la aceptación manual y una autorización separada para integrar. [Validación conjunta](GUI_VALIDATION.md#validación-visual-y-manual-conjunta-de-5a5e) · [Plan de fase 6](NEXT_TASK_REVIEW.md#fase-6--terminología-y-presentación)

## 5F — Preparación de la ejecución híbrida

La preparación partió de `d801122be3b247b83ca5b2245600b11124917735`, con HEAD, seguimiento y remoto vivo coincidentes y árbol limpio. El software que auditará el ejecutor es `b2cc623`. Los cambios de pruebas se limitan a `test-categorical-plot-theme.R`. El chequeo recorre el AST de los siete archivos de implementación de fase 5, conserva los dos puntos de entrada anteriores y tiene controles para una exportación inexistente, `:::`, `getFromNamespace` y un helper omitido. La comprobación de despacho dinámico verifica las exportaciones estadísticas que se usan en las distribuciones.

Comprobaciones rápidas en Codex: 142 PASS, 0 FAIL, 0 WARN y 0 SKIP en el archivo focalizado de cada runtime. La captura acumulada focalizada 5A–5C coincidió estrictamente en R local para 75 estados de tablas, dos orientaciones ordinales y 12 escenarios Wilcoxon. El ensayo del ejecutor verificó los archivos de evidencia, límite de fase, reanudación tras un fallo simulado y rechazo de un checkpoint alterado. Se comprobaron la sintaxis Bash y la ayuda del lanzador. Los resultados completos de 5F quedan pendientes de la ejecución local. [Protocolo y comandos](VALIDATION.md#ejecución-híbrida-local-de-5f)

## 5E — Aceptación automatizada

El mantenedor comunicó la aprobación técnica de ChatGPT Módulo saRa de `5bd42c5` y de 5E.3 en `b5910f5`. Autorizó cerrar 5E para `b2cc623` por equivalencia automatizada con el criterio de 5A–5D y publicar la planificación de 5F. Al verificar el encargo, HEAD, seguimiento y remoto vivo coincidían en `b5910f5c5ac70380ffd91aab4826003b09fc663c`, el árbol estaba limpio y el remoto de mantenimiento apuntaba a `2b1d7b7`. El SHA-256 de la copia sincronizada de la evidencia 5E.3 coincidió con el registrado. Esta entrega es documental y reutiliza las validaciones anteriores.

Se conservan los 51 pares de Pie con diferencias de renderizado, reproducidas también dentro de cada build, la diferencia del viewport ES fuera de los resultados y las incidencias históricas. La inspección visual humana y la aceptación manual en jamovi siguen pendientes. [Validación y evidencia](GUI_VALIDATION.md#5e3--gráficos-categóricos-en-jamovi) · [Plan de 5F](NEXT_TASK_REVIEW.md#5f--auditoría-integrada-de-la-fase-5)

## 5E.3 — Recuperación y validación gráfica

Al reanudar, HEAD, seguimiento y remoto vivo de `task/5-refactoring` coincidían en `7f319e5d8718f5deb1cd58618212cab237de13f3` y el árbol estaba limpio. Se verificaron los SHA-256 de los ZIP de 5E.2 y de compatibilidad, los 12 archivos del manifiesto de compatibilidad y la igualdad de la prueba archivada con la versión de `5bd42c5e9965522595f479a59e8ab86d1fdcb542`. Se reutilizaron los resultados de ambas suites completas. El diff entre `b2cc623` y el checkpoint sólo incluye la prueba y documentación.

El historial conservaba la preparación de ambos builds, el descubrimiento de controles, la corrección del escenario inicial, las capturas parciales del piloto EN y el lanzamiento de la matriz. Los worktrees registrados en rutas temporales ya no existían. No se encontraron los JMO ni las capturas 5E.3 de aquella ejecución en temporales o en Dropbox. Se recuperaron el fixture y los scripts del historial y se reconstruyeron sólo los JMO necesarios desde los commits fijados. El primer intento CA de la reanudación agotó la espera tras reponer la selección en la referencia. La repetición CA esperó la confirmación de cada transferencia, mantuvo los mismos oráculos y completó ambos temas y builds. Se archivó también el intento inicial.

Los 39 estados comparados coincidieron. Coincidieron 204 de 255 pares de PNG completos. Las 51 diferencias de Pie se localizaron en el render y se observó el mismo patrón al repetir cada build por separado, con ambos temas. Se verificaron las reaperturas del OMV sintético y pasaron 10 pruebas unitarias de la infraestructura gráfica. La revisión técnica fue aprobada posteriormente. La aceptación manual en jamovi sigue pendiente. [Protocolo, resultados y evidencia](GUI_VALIDATION.md#5e3--gráficos-categóricos-en-jamovi)

## 5E.2 — Cierre de la incidencia de portabilidad de pruebas

El mantenedor aprobó condicionalmente la equivalencia funcional documentada en `5043619` y autorizó corregir las pruebas. `5bd42c5e9965522595f479a59e8ab86d1fdcb542` modifica exclusivamente `test-5e1-categorical-plots.R`. Comprueba la disponibilidad de `Image$mode` en la instancia y en el constructor, exige `raster` donde existe y registra su ausencia verificada en jmvcore 2.7.12. Mantiene el acceso de prueba a `renderFun` y `clearWith`, además de las aserciones de opciones, dimensiones, registro y estado. Para imágenes sin estado, comprueba el retorno directo `FALSE` del callback y que el wrapper nativo no escriba un PNG, aunque su contrato de retorno sea distinto entre versiones. El código funcional sigue siendo el de `b2cc623`.

| Suite completa del commit de pruebas | PASS | FAIL | WARN | SKIP |
| --- | ---: | ---: | ---: | ---: |
| R local 4.6.2 y jmvcore 28.3 | 3621 | 0 | 0 | 3 |
| R integrado 4.5.0 y jmvcore 2.7.12 | 3619 | 4 | 3 | 0 |

Las incidencias coinciden por ubicación, mensaje y naturaleza con las históricas de la referencia. Los dos errores de prueba por `Image$mode` desaparecieron. Se cumplió la condición de aprobación y quedó habilitada 5E.3 según la autorización del mantenedor.

Dropbox confirmó `/saRa_GUI_Validation/evidencia-5E.2-compatibilidad.zip`, de 20 601 bytes, identificador `id:78abixtvlbgAAAAAAA3umg`. SHA-256 `72cc2dae58c3e8c3810922fabeaff8cc1e036a9c80f76b613575bedd10f83553`. Contiene la prueba, las suites, los registros de referencia, el comparador y el manifiesto verificado. [Carpeta de evidencias](https://www.dropbox.com/home/saRa_GUI_Validation)

## 5E.2 — Auditoría de equivalencia de gráficos categóricos

El mantenedor aprobó la revisión independiente de `b2cc623` y `86dd04c` y autorizó 5E.2. HEAD, seguimiento y remoto vivo coincidían en `86dd04c625f9dae5f0f627078e68048b580741b5`. Árbol de trabajo limpio y mantenimiento en `2b1d7b7`. Las exportaciones fijaron la referencia `6c5e44e39e90d0a94ba5cedfefbec56a0f8703ee` (árbol `dd0bfc1e7b00092bcf1459fbc937ee81dce8c17c`) y el candidato `b2cc623448ab14a7256addb43ddb59c27601a5e0` (árbol `22ce42ac5004d8959f0cf6805c605c9b651a21b1`). El candidato conserva ese SHA.

### Comparación y oráculos

| Evidencia | Resultado dentro de cada runtime |
| --- | --- |
| Matriz original | 24/24 escenarios y 45/45 resultados de callbacks exactos. Incluyen 30 PNG completos y 15 resultados sin imagen, con control externo de la semilla. Los cuatro RDS locales de 5E.1 se reprodujeron byte a byte. |
| Transiciones reconstruidas | 9/9 estados exactos. Se comprobó retención de opciones, independencia de barras y Lollipop, retirada y recuperación de variables y ausencia de estados obsoletos. |
| Tablas ampliadas | 15/15 configuraciones exactas en EN/ES/CA. Se verificaron conteos y denominadores, odds infinitos en la categoría única, distinción entre `Missing` literal y NA, y moda, VR, Blau, Teachman e IQV. Se comprobó el empate de moda, la nota respectiva y el efecto de `NCat` en el oráculo. Se incluyeron gráficos desactivados, frecuencias desactivadas y selección reordenada. |
| Capas ampliadas | 90/90 configuraciones exactas. Se comprobaron los datos de capas de 60 gráficos construidos y 30 resultados sin gráfico, en tres idiomas y con temas nativos y paletas jmv/SPSS. Los oráculos comprobaron recuentos, posiciones, porcentajes, acumulados, paletas, geometrías, etiquetas y combinación de tema. |

La comparación usó `identical(num.eq=FALSE, single.NA=FALSE)`. Los controles negativos rechazaron errores compartidos, ausencia de estado donde se esperaba un gráfico, niveles permutados y porcentajes con denominador que incluye NA. En la matriz ampliada local se registró la misma advertencia de depreciación de `element_rect(size=...)` en el tema SPSS de jmvcore en ambos árboles. En integrado la matriz ampliada no emitió avisos. Los cuatro helpers se comprobaron en los dos runtimes. Usan API R pública y las exportaciones `dplyr::mutate`, `dplyr::lead` y `dplyr::if_else`. El acceso a `image$.__enclos_env__$private` y la semilla de `ggrepel` se mantienen en el instrumento de prueba.

### Suites e incidencias separadas

| Ejecución | PASS | FAIL | WARN | SKIP |
| --- | ---: | ---: | ---: | ---: |
| R local, referencia | 3492 | 0 | 0 | 3 |
| R local, candidato publicado | 3621 | 0 | 0 | 3 |
| R integrado, referencia | 3490 | 4 | 3 | 0 |
| R integrado, candidato publicado | 3492 | 6 | 3 | 0 |
| R integrado, copia del candidato con adaptación de prueba | 3619 | 4 | 3 | 0 |

**Selección vacía preexistente.** En ambos runtimes, ambos árboles reprodujeron `invalid 'row.names' length` en datos presentes con selección vacía. La entrada de control sin datos llegó al estado válido sin gráficos. La suite local conservó el skip por pérdida de filas en `test-interface-dependencies.R:254:13` y los skips de caché de notas en `test-jmvcore-footnote-cache.R:42:5,71:5`. La integrada conservó el fallo de selección vacía en `test-interface-dependencies.R:263:5`, los tres de caché en `test-jmvcore-footnote-cache.R:45:3,74:3,75:3`, y los avisos `no non-missing arguments to min; returning Inf` en `test-audit-review.R:88:3` y dos veces en `test-translation-output.R:1287:13`. Se cotejaron por mensaje, ubicación y naturaleza.

**Compatibilidad de pruebas pendiente.** Los dos errores nuevos de la suite publicada corresponden a `test-5e1-categorical-plots.R:85:13,112:9`. jmvcore 2.7.12 carece de `Image$mode` y del parámetro de constructor correspondiente, y da `'mode' does not exist in this results element`. En ambos runtimes se comprobó la presencia de `.renderFun` y `.clearWith` y se verificaron sus valores. La copia de auditoría registró explícitamente la ausencia de `mode` solo en 2.7.12 y comprobó `raster` donde existe. En imágenes vacías el wrapper de 2.7.12 devuelve `TRUE` aunque el callback devuelva `FALSE`. La captura exige ausencia de PNG y el oráculo de capas verifica directamente el `FALSE` del callback. La adaptación quedó fuera del candidato publicado y permitió ejecutar las 129 aserciones nuevas en integrado. Queda para revisión y autorización la corrección versionada de esa prueba. [Incidencias históricas](KNOWN_ISSUES.md)

### Preparación nativa y archivo

R local 4.6.2 con jmvcore 28.3, ggplot2 4.0.4.9000 y ggrepel 0.9.8. R integrado 4.5.0 con jmvcore 2.7.12, ggplot2 3.5.2 y ggrepel 0.9.6. La preparación nativa y la extracción de catálogos se ejecutaron en copias aisladas de los dos árboles. Los R generados coincidieron con sus respectivos árboles y los directorios generados `build` coincidieron entre ellos. Los esquemas versionados, cabecera generada, API y catálogos quedaron idénticos entre commits. Se verificaron las 595 entradas y traducciones por idioma ES/CA contra sus PO. Los controles EN usaron los textos fuente y ES/CA los catálogos compilados de 5D.3. La prueba JS de selectores pasó con Node 16.14.2.

Dropbox confirmó `/saRa_GUI_Validation/evidencia-5E.2.zip`, de 1 696 708 bytes, identificador `id:78abixtvlbgAAAAAAA3ueQ`. SHA-256 `d8317e31b39d6d55bd4904efd8ea9e77c562bd974a1f34e34d389f522fe0cdb1`. Se verificó el manifiesto de 88 archivos. El paquete contiene los scripts, registros de ambas suites integradas del candidato, RDS, entradas de traducción y comandos de reproducción. [Carpeta de evidencias](https://www.dropbox.com/home/saRa_GUI_Validation)

La auditoría de `5043619` no detectó regresiones del producto y dejó registrada la incidencia de portabilidad en la suite integrada de `b2cc623`. La corrección posterior `5bd42c5` resolvió la incidencia y recibió aprobación técnica. [Cierre de la incidencia](#5e2--cierre-de-la-incidencia-de-portabilidad-de-pruebas)

## 5E.1 — Equivalencia inicial de gráficos categóricos

El mantenedor aprobó el plan de `6c5e44e39e90d0a94ba5cedfefbec56a0f8703ee` y autorizó 5E.1. Al iniciar coincidieron HEAD, referencia de seguimiento y GitHub en ese commit, con árbol limpio y mantenimiento en `2b1d7b7`. El candidato funcional es `b2cc623448ab14a7256addb43ddb59c27601a5e0`. La referencia se exportó, se ejecutó y se guardó junto con su manifiesto antes de editar la fuente.

- `.initPlots()` registra las cinco imágenes mediante una especificación local ordenada. Conserva propietario de opciones, orden, nombres, dimensiones 600 × 600, callbacks y `clearWith`. `.preparePlots()` comparte el recuento por columna entre sectores, anillos, Lollipop y Pareto. Se conservaron la ruta `table(data[var])` de barras, el orden de escritura de estados, el acceso indexado a las variables y las estructuras de datos específicas. El cotejo de fuente verificó la identidad de los renderizadores, las tablas y el cálculo de índices. Los temas, las paletas, geometrías, esquemas, catálogos y API pública son los del commit de referencia.
- En **24 escenarios** de R local coincidieron exactamente el registro y los estados de imagen, incluidos tipos, clases, atributos, valores y orden. Se cubrieron selección vacía, dos variables válidas y una sin datos, selección invertida, niveles declarados vacíos, factor ordenado, columna de texto, filas cero, más de nueve niveles, empates y modos de frecuencia independientes. Los datos incluyen Unicode, espacios y etiquetas literales como `Counts`, `Percentages`, `Missing` y `Mode`.
- Coincidieron **45 resultados de callbacks** en EN/ES/CA, incluidos **30 PNG completos** y **15 retornos vacíos**. Se ejecutó el despacho registrado de jmvcore en orden inverso de variables y callbacks. Los gráficos de cada pareja de variables fueron distintivos y los resultados vacíos retornaron `FALSE` sin imagen. El banco de pruebas fijó la semilla de `ggrepel` al renderizar y registró el estado aleatorio final. Tres repeticiones de sectores con la misma semilla reprodujeron la captura. La semilla de producción se conservó.
- Otros **nueve estados** reconstruidos con las mismas opciones reprodujeron la retirada y restitución de variables, la activación de sectores y la independencia de los modos de barras y Lollipop. La selección vacía con datos presentes reprodujo la condición preexistente `invalid 'row.names' length` de jmvcore 28.3. La entrada de control vacía sí alcanza la inicialización sin imágenes. La reconstrucción en R deja pendiente el ciclo de una instancia abierta en jamovi.
- Los oráculos fijaron recuentos, orden, porcentajes y posiciones independientemente de los helpers. Detectaron la inyección de un error compartido, un estado ausente, un orden permutado y un denominador que incluye NA. Las capturas referencia/candidato son idénticas con `identical(num.eq=FALSE, single.NA=FALSE)` y byte a byte. El SHA-256 de cada RDS principal es `276658fe956297da00e36af75c5b73eddf6f07cd60dfbc8896eb3acc2761dc0d`.
- Las pruebas dedicadas dieron **129 PASS**. Ocho archivos focalizados dieron **1156 PASS, 0 FAIL, 0 errores, 0 WARN y 1 SKIP** conocido de selección vacía de jmvcore 28.3. Entorno R 4.6.2, jmvcore 28.3, ggplot2 4.0.4.9000, ggrepel 0.9.8 y testthat 3.3.2. No se detectaron diferencias funcionales dentro de la equivalencia inicial.
- Dropbox confirmó `/saRa_GUI_Validation/evidencia-5E.1.zip`, 790 602 bytes, identificador `id:78abixtvlbgAAAAAAA3uOA`. SHA-256 `8c97389509e3ab9fb3580c08cc221c0f48aec2b06fb389df3391a21f7e745d5f`. El manifiesto de 21 archivos se verificó antes del empaquetado. El ZIP contiene scripts, registros, catálogos de entrada, RDS y comandos de reproducción. [Carpeta de evidencias](https://www.dropbox.com/home/saRa_GUI_Validation)

El mantenedor aprobó 5E.1 tras revisar `b2cc623` y `86dd04c`. La auditoría 5E.2 se documenta arriba. Queda pendiente la validación del cliente. Para la aceptación manual, comprobar en EN, ES y CA que al añadir dos variables el gráfico de cada una mantiene su orden y leyenda, que el nivel vacío conserva su comportamiento y que alternar frecuencias de barras y Lollipop afecta solo al gráfico seleccionado. Retirar y reponer una variable debe retirar y restaurar sus resultados según el contrato observado. [Plan y criterios](NEXT_TASK_REVIEW.md#5e--inicialización-y-preparación-de-gráficos-de-categorical-data)

## 5D — Aceptación automatizada

El mantenedor aprobó documentalmente la revisión independiente de `68a6c461f160d0020088c8365e5b66a9541113d9` y cerró 5D por equivalencia automatizada para `02520b6de0b5f7c490092a00f492523ba244c396`. Se mantienen la evidencia de 5D.2 y 5D.3, el registro de la condición genérica de media Normal `NaN`, y las incidencias históricas de ambas suites. La inspección visual humana y la aceptación manual en jamovi siguen pendientes. [Evidencia gráfica](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

## 5E — Revisión del alcance

El inventario de fase 5 sitúa 5E en `.initPlots()` y `.preparePlots()` de `catSummary`. La inspección en `68a6c46` confirmó cinco constructores de imagen y dos rutas de recuento distintas, `table(column)` y `table(data[var])`. El plan propone examinar el registro común de imágenes y compartir únicamente los datos intermedios que preserven los tipos, atributos, orden y estados de imagen. Los renderizadores y el cálculo de las tablas son referencias de validación. Se verificaron rama, HEAD, seguimiento y remoto vivo, y mantenimiento seguía en `2b1d7b7`. La tarea fue de inspección y planificación documental. [Plan de 5E](NEXT_TASK_REVIEW.md#5e--inicialización-y-preparación-de-gráficos-de-categorical-data)

## 5D.3 — Equivalencia gráfica de distribuciones continuas

El mantenedor aprobó la revisión independiente de 5D.2 en `e7caa28a4fe72add3942066f41a46692042ca266` y autorizó la validación gráfica. Al inicio coincidieron HEAD, referencia de seguimiento y referencia viva en GitHub. Mantenimiento estaba en `2b1d7b7`. Se cotejaron `8818d5a` y `02520b6` en seis perfiles desechables EN/ES/CA y en otros seis perfiles para reabrir los OMV. El build de referencia representa el código inmediatamente anterior a 5D.1 porque `8818d5a..a34022f` solo contiene documentación e infraestructura de pruebas.

La ejecución final obtuvo **33/33 estados estructurados y 165/165 pares de imágenes exactos**, incluidos **135/135 gráficos completos**. Los oráculos numéricos comprobaron las tablas de las seis familias, 180 títulos numéricos en recursos PNG, infinitos, soporte de la Uniforme y la masa fuera de las ventanas de t y F. El rechazo localizado con gráficos activos limpió las celdas y retiró los recursos de imagen. Los grados de libertad inválidos se conservaron al pasar a Normal. Volver a t reprodujo el rechazo y restaurar el valor válido recuperó tablas y gráficos. La reapertura reprodujo las tablas, los cinco gráficos y el contenido del análisis guardado en cada ejecución. El índice transitorio del análisis pasó de 2 a 0 y se excluyó explícitamente de la comparación protobuf.

En el primer recorrido, un viewport ES se capturó antes de que terminara de llegar el gráfico al alternar a Normal. Tras exigir los cinco PNG decodificados y vigentes también para ese estado, la matriz repetida obtuvo igualdad exacta en todos los viewports. Se archivaron la comparación anterior, los mapas y las capturas correspondientes. No se detectaron regresiones funcionales en el alcance auditado. La condición genérica de media Normal `NaN` se registra como preexistente por la evidencia de 5D.2 y queda fuera de las correcciones de esta fase. [Procedimiento, hashes y evidencias](GUI_VALIDATION.md#5d3--distribuciones-continuas-en-jamovi)

## 5D.2 — Auditoría de equivalencia en R

El plan publicado en `0afdc6e20fb090414cb869aa40c0a65da900fbef` recibió aprobación independiente y autorización de ejecución. Al inicio coincidieron HEAD, seguimiento y referencia viva de `task/5-refactoring`, con árbol limpio. Referencia anterior a 5D.1 `a34022f2c1659ef7b6e2d3c1a7ee9e270f7f8dcc` y candidato `02520b6de0b5f7c490092a00f492523ba244c396`. Se utilizaron exportaciones de ambos commits y el entorno instalado.

### Corrección de la matriz y oráculos

- Las ocho capturas directas ES/CA heredadas instanciaban el análisis sin datos. Con un `data.frame()` vacío se obtuvieron las seis tablas esperadas y los dos rechazos localizados. Se verificaron los nombres de distribución, la fila de probabilidad y el código `invalid_distribution_parameters` con los catálogos compilados de 5C. La captura incluye el código y las clases observados. Normal y la plantilla de probabilidad pueden tener el mismo texto que el original según el catálogo.
- Se retiraron las 18 secuencias agrupadas que acumulaban 54 errores del script. Las sustituyen las **21 secuencias y 63 estados** del guion específico, con los mismos seis parámetros, tres valores límite por parámetro y tres casos adicionales para la Uniforme. Comprueban valor retenido, resultado válido, rechazo de la familia afectada y retorno al resultado válido original. Se reutilizan las opciones y se reconstruye la instancia en cada estado.
- Los controles de las capturas distinguen una tabla o gráfico válido de un rechazo esperado por mensaje y clase. La inyección de un error compartido y de un éxito inesperado ante un caso de rechazo hace fallar los controles. El oráculo numérico también detecta deliberadamente el redondeo de una supervivencia Poisson de aproximadamente `4.13e-21` a cero.
- En cada runtime coincidieron con `identical(num.eq=FALSE, single.NA=FALSE)` las **25 capturas directas corregidas, los 63 estados y los 77 casos de gráficos**. El total histórico sigue siendo **165** con la matriz corregida. Ahora las ocho coincidencias que antes eran errores del instrumento verifican las salidas previstas. Dentro del total, la media Normal `NaN` conserva la condición genérica de R preexistente `missing value where TRUE/FALSE needed`. Se contabiliza como paridad de condición conocida, no como rechazo de dominio válido. Los otros **164** casos alcanzan el resultado o rechazo de dominio previsto.
- Los oráculos llaman directamente a `stats` con argumentos propios para Normal, t, χ², F, Exponencial, Uniforme, Binomial, Poisson, Binomial negativa, Geométrica e Hipergeométrica. Contrastan cinco series de tablas y cinco del evaluador compartido por familia, **110 series por commit y runtime**, con extremos de ambas colas, probabilidades 0 y 1, supervivencia directa y cuantiles superiores. Coincidieron con el oráculo y entre commits. El extremo infinito de F conserva los `NaN` y advertencias numéricas de la referencia. La suite existente comprueba también el uso de Poisson con un parámetro binomial inválido retenido y el rechazo al activar Binomial.

### Suites completas

| Entorno | Referencia | Candidato |
| --- | --- | --- |
| R 4.6.2 y jmvcore 28.3 | 3487 PASS, 0 FAIL, 0 WARN, 3 SKIP | 3492 PASS, 0 FAIL, 0 WARN, 3 SKIP |
| R integrado 4.5.0 y jmvcore 2.7.12 | 3485 PASS, 4 FAIL, 3 WARN, 0 SKIP | 3490 PASS, 4 FAIL, 3 WARN, 0 SKIP |

Los cinco PASS adicionales son de `test-continuous-table-tails.R`. En R local coincidieron los tres skips de selección vacía y caché de notas en `test-interface-dependencies.R:254:13` y `test-jmvcore-footnote-cache.R:42:5,71:5`. En R integrado coincidieron el fallo de selección vacía de `test-interface-dependencies.R:263:5` y los tres de caché nativa de `test-jmvcore-footnote-cache.R:45:3,74:3,75:3`. Las tres advertencias integradas conservaron el mensaje `no non-missing arguments to min; returning Inf` en `test-audit-review.R:88:3` y dos veces en `test-translation-output.R:1287:13`. La salida de las suites fue 0 en local y 1 en integrado por esos cuatro fallos históricos. [Incidencias conocidas](KNOWN_ISSUES.md) · [Antecedente 5C.2](#5c2--auditoría-de-equivalencia-de-wilcoxon)

### Fuente, preparación nativa y evidencias

- Git 2.34.1, jmvtools 28.4, devtools 2.5.2, testthat 3.3.2 y yaml 2.3.12. Flatpak indica versión de metadatos 2.7.27 y asunto 2.7.30. El compilador encontró jamovi 2.7.30. Node 16.14.2 de jmvtools ejecutó satisfactoriamente la prueba de selectores existente.
- `jmvtools::prepare()` y `jmvtools::i18nUpdate()` terminaron en las dos copias aisladas. Los R regenerados coincidieron con sus respectivos árboles versionados y los dos árboles generados bajo `build` coincidieron entre ellos. Los YAML, cabeceras R, metadatos y definición discreta versionados son idénticos entre los commits. En ambos, las 595 claves y traducciones por idioma ES/CA extraídas coinciden semánticamente con los PO versionados. Las capturas comprobaron los textos de origen EN y las salidas localizadas ES/CA en R. La validación del cliente corresponde a 5D.3.
- Dropbox confirmó `/saRa_GUI_Validation/evidencia-5D.2.zip`, 7 617 671 bytes, identificador `id:78abixtvlbgAAAAAAA3s5g`. SHA-256 `c737b4cd5541d9c7bba70e62071cc81ba6494417c02f8a312a832d7168389b6d`. Contiene guiones, instrucciones de reproducción, registros, códigos de salida, capturas RDS, catálogos de entrada y manifiesto interno verificado. [Carpeta de evidencias en Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation)
- La auditoría no detectó regresiones en su alcance. El candidato conserva el mismo SHA. La revisión independiente de 5D.2 fue aprobada en `e7caa28`. Se autorizó y ejecutó 5D.3. El mantenedor aprobó 5D.3 en `68a6c46` y cerró 5D por equivalencia automatizada. La inspección visual humana y la aceptación manual siguen pendientes. [Plan y límites](NEXT_TASK_REVIEW.md)

## 5D.1 — Distribuciones continuas

- HEAD, seguimiento y remoto coincidían en `a34022f`, con árbol limpio. Mantenimiento estaba en `2b1d7b7` y la rama GUI en `b353c63`.
- El candidato `02520b6` comparte la especificación de las seis familias y las funciones de evaluación con los gráficos. `.run()` conserva la validación de tablas y separa la escritura de parámetros, probabilidades y cuantiles. Se mantienen los argumentos de R, `lower.tail=FALSE`, los identificadores, las notas, los mensajes, los esquemas y los catálogos. La validación y la parametrización de las familias discretas se conservan.
- Capturas aisladas en R 4.6.2, jmvcore 28.3 y testthat 3.3.2. Coincidieron con `identical(num.eq=FALSE, single.NA=FALSE)` las **25 capturas directas de tablas y errores**, los **63 estados de cambio de familia** y los **77 casos de gráficos**. La matriz incluye los extremos de ambas colas, datos no válidos y advertencias, parámetros inactivos inválidos, límites de representación, datos de las capas y mensajes en EN, ES y CA. Los cambios de familia retienen el valor inválido al reutilizar las opciones y reconstruir la instancia de R, y reproducen la aceptación, el rechazo y la recuperación exigidos por F4E.4-05. Los scripts, las capturas RDS y los registros quedan fuera del repositorio.
- Ocho archivos de pruebas específicas dieron 894 PASS, 0 FAIL, 0 WARN y 0 SKIP. La regresión nueva protege la supervivencia y el cuantil superior cuando redondear el complemento haría perder precisión. Las advertencias de la matriz de entradas límite coinciden con la referencia.
- Pendientes 5D.2, 5D.3 y la aceptación manual en jamovi. Para revisar manualmente el candidato, alternar las seis familias, introducir valores extremos y comprobar los cuantiles y las notas del gráfico. Cambiar de familia con un parámetro inactivo inválido y volver a activarlo para confirmar el rechazo localizado y la recuperación al restaurar un valor válido.

## 5C — Aceptación técnica y automatizada

ChatGPT Módulo saRa aprobó la revisión independiente de 5C.3 y el mantenedor cerró 5C por equivalencia automatizada bajo el criterio aplicado en 5A y 5B. El candidato funcional es `8818d5a` y el checkpoint gráfico es `a34022f`. La inspección visual humana y la aceptación manual en jamovi siguen pendientes.

## 5C.3 — Validación gráfica automatizada de Wilcoxon

Tras la aprobación independiente de 5C.2 se compararon `497e15d` y `8818d5a` en seis perfiles aislados en EN, ES y CA. Los 36 estados estructurados y los 57 pares de imágenes coincidieron exactamente. Los nueve PNG de gráficos completos incluyen tres con intervalos exactos y seis bootstrap, reproducidos con la semilla fija del helper de producción. Se verificaron F4E.4-02, F4E.4-03 y F4E.5-03. Pasaron diez pruebas Python. Véanse la identidad de los builds, la evidencia y la lista de revisión manual pendiente en [validación gráfica](GUI_VALIDATION.md#5c3--wilcoxon-en-jamovi).

## 5C.2 — Auditoría de equivalencia de Wilcoxon

Al retomar la auditoría, HEAD, el seguimiento y GitHub coincidían en `43bb0e7`, con árbol limpio. El candidato funcional es `8818d5a` y la referencia anterior al refactor es `958aa3e`. Se reutilizaron las 44 comparaciones y las 481 aserciones específicas de 5C.1 en R local.

| Comprobación | Resultado |
| --- | --- |
| Equivalencia en R integrado 4.5.0, jmvcore 2.7.12 | **44/44 exactas**, incluidos tipos de celda, notas, estado de gráficos y estado final del generador aleatorio. El mismo aviso de resta de factores ordenados apareció en ambas capturas. |
| Suite completa en R local 4.6.2, jmvcore 28.3 | **3487 PASS**, 0 FAIL, 0 WARN, 3 SKIP conocidos. |
| Suite completa en R integrado | **3485 PASS**, 4 FAIL, 3 WARN, 0 SKIP. Coinciden los mensajes y las ubicaciones de las incidencias de 5B.2. |
| JavaScript y Python | Evidencia previa de **34/34** y **8/8** reutilizada tras confirmar la identidad de los archivos de cada prueba y su infraestructura. |
| Catálogos ES y CA | **595/595** claves y traducciones por idioma en una nueva extracción, idénticas a los PO versionados. |

Se ejecutaron los scripts de captura de 5C.1 sobre copias aisladas y se compararon con `identical(num.eq=FALSE, single.NA=FALSE)`. Para los casos bootstrap se conservó la semilla 14031 y se usaron 499 réplicas. Las ejecuciones integradas usaron Rscript por consola en Flatpak.

Ambas suites registran 15 PASS nuevos de Wilcoxon y ocho comprobaciones menos en el chequeo estático de `test-categorical-plot-theme.R`, que recorre el cuerpo de `.run()`. La auditoría compensó ese cambio de alcance recorriendo el archivo completo, incluidos los helpers. Las 23 llamadas con espacio de nombres coincidieron en ambos commits y las ocho funciones distintas son exportaciones públicas. La reconstrucción y el callback, los esquemas, las opciones, los identificadores y los catálogos versionados se conservaron. Los scripts, las capturas y los logs de auditoría se conservan fuera del repositorio.

Quedan pendientes la validación gráfica de 5C.3 y la aceptación manual en jamovi. Se mantiene la lista de comprobaciones manuales de 5C.1.

## 5C.1 — Descomposición de Wilcoxon

- Git 2.34.1 confirmó el árbol limpio y la coincidencia entre las referencias locales, de seguimiento y remotas en `958aa3e` (refactorización), `2b1d7b7` (mantenimiento) y `b353c63` (GUI).
- El candidato `8818d5a` separa la selección para eliminación listwise, los estadísticos T, z, p y correlación de rangos, la escritura de tablas, las notas y el estado de los gráficos. Conserva los helpers de intervalos de mediana, Hodges–Lehmann y gráficos, y el orden de las llamadas al bootstrap. La reconstrucción y localización de tablas en `.init()` y el callback de renderizado permanecen idénticos a la base.
- Captura de referencia previa a la edición en R 4.6.2, jmvcore 28.3, DescTools 0.99.60 y boot 1.3.32, con copias aisladas de `958aa3e` y `8818d5a`. Coincidieron 44/44 estados mediante `identical(num.eq=FALSE, single.NA=FALSE)`. Se registraron tablas, columnas, valores y tipos de celdas, notas, estado de gráficos y estado final del generador aleatorio. Las notas R6 se compararon por clave, texto y marca de inicialización.
- La matriz contiene 24 combinaciones de eliminación, hipótesis, intervalos exactos o bootstrap y visibilidad de la tabla de medianas, más ocho casos de borde y opciones y 12 estados de retirada y restauración en sesiones con títulos EN, ES y CA. Los pares contienen empates, ceros, ausentes, casos insuficientes e incompletos. Para repetir el bootstrap se restaura la semilla 14031 por caso y se usan 499 réplicas. El aviso de resta entre factores ordenados se reprodujo en ambas capturas. La comparación detectó una coerción intermedia de medianas enteras a doble y la versión final conserva el tipo de cada celda.
- Las pruebas específicas de Wilcoxon, títulos reconstruidos y traducciones en testthat 3.3.2 dieron 481 PASS, 0 FAIL, 0 WARN y 0 SKIP. Dos regresiones fijan el bootstrap con solo gráficos (pares válidos, orden e intervalos) y los tipos de las celdas de mediana. Se verificaron los literales traducibles, los esquemas y las correcciones F4E.4-02, F4E.4-03 y F4E.5-03.
- Pendientes 5C.2, 5C.3 y la aceptación manual en jamovi. Para la revisión manual, seleccionar dos pares con ausentes en filas distintas, alternar listwise y per-analysis y comparar T, z, p, tamaños del efecto e intervalos con la referencia. Retirar y restaurar los pares en EN, ES y CA y verificar la visibilidad, el título, las notas y los gráficos.

## 5B — Aceptación técnica y automatizada

ChatGPT Módulo saRa aprobó la revisión independiente de 5B.3 y el mantenedor cerró 5B por equivalencia automatizada bajo el criterio aplicado en 5A. El candidato funcional es `497e15d` y el checkpoint gráfico es `958aa3e`. La revisión se apoya en la auditoría de R y la comparación gráfica automatizada documentadas abajo. La inspección visual humana y la aceptación manual en jamovi siguen pendientes.

## 5B.3 — Validación gráfica automatizada de la asociación ordinal

Tras aprobarse la revisión independiente de 5B.2, se compararon `35f5be7` y `497e15d` en seis sesiones aisladas en EN, ES y CA. Los 45 estados estructurados coincidieron, incluidos los cinco recuentos de pares, los ocho índices y las notas. Coincidieron los 18 PNG completos de barplot, heatmap y alluvial y sus 18 vistas de pantalla. De los 90 pares de imágenes, 82 fueron exactos. Los otros ocho difirieron en cinco píxeles por imagen del icono de búsqueda. Se archivaron los originales y los mapas. Pasaron ocho pruebas Python. Véanse la identidad de los builds, la evidencia y la lista de revisión manual pendiente en [validación gráfica](GUI_VALIDATION.md#5b3--asociación-ordinal-en-jamovi).

## 5B.2 — Auditoría de equivalencia estadística

Tras la aprobación independiente de 5B.1 por ChatGPT Módulo saRa, el mantenedor autorizó 5B.2 y su publicación. Al inicio, Git 2.34.1 confirmó el árbol limpio y la coincidencia de las referencias locales, de seguimiento y remotas en `58751ea` (refactorización), `2b1d7b7` (mantenimiento) y `b353c63` (GUI). Las diferencias entre el candidato funcional `497e15d` y `58751ea` son documentales.

| Comprobación | Resultado |
| --- | --- |
| Equivalencia en R integrado 4.5.0, jmvcore 2.7.12 | **125/125** contra `35f5be7`: 30 casos ordinales, 75 estados de contingencia y 20 configuraciones gráficas. |
| Suite completa en R local 4.6.2, jmvcore 28.3 | **3480 PASS**, 0 FAIL, 0 WARN, 3 SKIP conocidos. |
| Suite completa en R integrado | **3478 PASS**, 4 FAIL, 3 WARN, 0 SKIP. |
| JavaScript y Python | **34/34** aserciones con Node 16.14.2 y **6/6** pruebas Python. |
| Catálogos ES y CA | **595/595** claves y traducciones por idioma. La extracción de jmvtools 28.4 coincidió con ambos PO versionados. |

Se reutilizaron el script y los fixtures de 5B.1 en copias aisladas de 5A y del candidato. Las dos capturas de R integrado coincidieron byte a byte y con `identical(num.eq=FALSE, single.NA=FALSE)`. La auditoría conservó la comparación específica de 5B.1 en R local como evidencia previa. El R integrado se ejecutó por consola en el mismo despliegue Flatpak documentado en GUI-2 (metadatos 2.7.27 y lectura histórica del ejecutable 2.7.30).

La comparación de fuente confirmó las fórmulas de los cinco recuentos de pares y los ocho índices, los identificadores, las condiciones y textos de las notas y el conjunto de literales traducibles. El esquema generado de Ordinal Data, los YAML de análisis, resultados e interfaz y los catálogos versionados son idénticos a 5A.

Las dos suites sumaron 18 PASS frente a 5A, todos en la regresión ordinal de 5B.1. Los tres SKIP locales son los mismos casos de selección vacía y caché de notas de jmvcore 28.3. En R integrado se reprodujeron los cuatro fallos de `test-interface-dependencies.R:263` y `test-jmvcore-footnote-cache.R:45,74,75`, y los tres avisos de `test-audit-review.R:88` y `test-translation-output.R:1287` (dos). Coincidieron los mensajes y las ubicaciones con el registro de 5A.

El punto de control sigue pendiente de la validación gráfica automatizada 5B.3 y de la aceptación manual en jamovi. Se mantiene la lista de comprobaciones manuales de 5B.1.

## 5B.1 — Punto de control de asociación ordinal

- Git 2.34.1. Al inicio, el árbol de trabajo y el índice estaban limpios salvo archivos ignorados preexistentes. Las referencias locales, de seguimiento y remotas coincidían en `2b1d7b7` (mantenimiento), `3059f21` (refactorización) y `b353c63` (GUI). El merge `2ff81e5` conserva la documentación de ambas ramas e incorpora los archivos de `tests/gui/e2e` de `b353c63`. Comparado con `35f5be7`, solo difiere en documentación e infraestructura GUI. Pasaron seis pruebas Python, la comprobación de sintaxis Bash y `git diff --check`.
- En `497e15d`, `.run()` conserva las validaciones y usa una sola tabla de recuentos para frecuencias y asociación. Los helpers separan cálculo de pares e índices, escritura de tablas, notas y preparación de recuentos y ejes en los tres callbacks. El código de renderizado, los identificadores, los literales traducibles y los catálogos se conservaron.
- Capturas en copias aisladas de `35f5be7` y del candidato en R 4.6.2, jmvcore 28.3 y testthat 3.3.2. Con `identical(num.eq=FALSE, single.NA=FALSE)` coincidieron 30 casos ordinales (tablas, celdas, notas y rechazos), 75 estados de contingencia del fixture 5A y 20 configuraciones de barplot, heatmap y alluvial (datos, etiquetas y capas calculadas). Los casos incluyen empates, ausentes, niveles vacíos, ejes invertidos, constantes y selecciones de índices. Las seis pruebas de archivo específicas de R sumaron 451 aserciones aprobadas, con 0 fallos, advertencias o saltos. La nueva regresión fija los cinco recuentos de pares y los ocho índices a precisión completa usando el fixture con empates, ausentes y niveles vacíos.
- Pendiente de aceptación manual en jamovi. En una futura sesión aislada, seleccionar dos variables ordinales con empates, ausentes y niveles no observados, activar los ocho índices, intercambiar los ejes y comprobar tablas y notas frente a 5A. Probar después una variable constante y restaurarla, y activar los tres gráficos por separado en ambas orientaciones. Deben conservarse los valores definidos, las notas de índices indefinidos y la presentación en EN, ES y CA. Este bloque se verificó en R local y deja la auditoría completa para una etapa posterior.

## GUI-0 — Desktop GUI feasibility

Existing evidence for Numerical Data on saRa 1.0.0 build `b8f0774` documents seven captured states, including selection, removal, restoration and restarts in ES, CA and EN. The selected and restored table snapshots are byte-identical. The locale checks used the synthetic fixture and verified N=480 and the same counts. The review matched all 14 original PNG and JSON hashes and identified visual capture limitations in states 04–07. See [GUI validation](GUI_VALIDATION.md) for the pilot, scope, limitations and implementation proposal.

## 5A — Shared contingency-table constructor

The maintainer approved the independent review of `2b1d7b7` and authorized 5A only. The maintenance checkout and live SSH reference matched `2b1d7b7bde308fbfab6b3565c09aa25b73f27fe3`. The work branch `task/5-refactoring` was created from that commit with a clean tree. El candidato funcional es `35f5be7`. Véase el registro de aceptación automatizada de GUI-2.

- **Scope** — Original audit item 20 and historical A26 distinguish earlier calculation helpers and nominal dispatcher work from outstanding result construction. Both bivariate constructors built the same row label column, measure-label columns, per-level columns, totals and incomplete-selection placeholders. Both also built the same one-variable row grid. The nominal table alone includes expected counts, the `.total[exp]` key and an extra term in the count-label visibility expression.
- **Structure** — Both initializers call `.saraInitContingencyTable()` in [contingency-tables.R](../../R/contingency-tables.R). The metric definitions drive column order, type, format, visibility and totals from one place. The helper adds each text placeholder column once when measures are off and a column variable is present. It derives row keys directly from the selected variable's levels or the existing placeholder keys. The nominal caller opts into expected counts. Calculation, population, association and plot paths stay with their respective analyses. The shared univariate frequency helpers retain their separate table model.
- **Reference comparison** — Captured 75 before/after states independently in local R and bundled R using the fixture in [test-5a-contingency-tables.R](../../tests/testthat/test-5a-contingency-tables.R). It reuses analysis instances across five selections (empty, row only, column only and both orientations), toggles the individual measures, enables all and returns to observed counts. The fixture has intentionally ordered levels, missing observations and unused levels on each axis. The capture records public table and column properties, row keys, cell values and annotations, and the analysis error flag. Exact `identical()` comparison passed for all 75 states in each runtime. The new persistent tests assert schema keys, placeholders, empty margins, observed and expected values, the three percentage bases and totals. The prior translation test now calls the common constructor and asserts the translated synthetic total, literal data label and nominal-only expected-count label.
- **Validation** — Local R 4.6.2 with jmvcore 28.3 and bundled R 4.5.0 with jmvcore 2.7.12 both passed 357 focused assertions, with zero failures, warnings and skips. The full local suite gave 3462 PASS, 0 FAIL, 0 WARN and the same 3 SKIP. The full bundled suite gave 3460 PASS, 4 FAIL, 3 WARN and 0 SKIP, with the same failure and warning locations as 4E.6. Both suites gained 59 passing assertions. Node 16.14.2 passed all 34 JavaScript assertions. Native catalogue extraction matched all 595 keys and translations per ES/CA catalogue. The package metadata, YAML, JS and PO files are identical to the baseline.
- **Handoff** — La evidencia corresponde al candidato de la rama de trabajo y a la base `2b1d7b7`.

To reproduce the reference comparison, use isolated source copies of `2b1d7b7` and `35f5be7`, and use the same test file from `35f5be7` with both. Run the following in a fresh R process for each source copy, with the matching runtime's libraries. Write each capture outside the checkout and compare the two objects with `identical(readRDS(before), readRDS(after), num.eq=FALSE, single.NA=FALSE)` in that runtime.


```r
pkgload::load_all()
fixture <- new.env()
fixture$test_that <- function(...) NULL
sys.source(test_file, fixture)
saveRDS(fixture$.contingencyMatrix(), capture_path, version=2)
```

## GUI-2 — Equivalencia automatizada del candidato 5A

Tras la aprobación técnica de ChatGPT Módulo saRa, el mantenedor aceptó 5A por equivalencia automatizada y autorizó incorporar la infraestructura de `b353c63` a `task/5-refactoring`. Antes de 5B.1, la comparación de Git con `35f5be7` confirmó que solo cambiaron la documentación de desarrollo y las pruebas de infraestructura GUI. La inspección visual humana y la aceptación manual siguen pendientes.

La matriz de los builds `b8f0774` y `35f5be7` pasó 12/12 sesiones funcionales, estadísticas y lingüísticas en EN, ES y CA. Los 42 pares de estados estructurados y los seis ciclos OMV coincidieron. Pillow obtuvo 52/57 pares de PNG exactos y localizó las cinco diferencias restantes en el suavizado de los iconos. Las tablas coincidieron píxel a píxel. Véase [GUI-2](GUI_VALIDATION.md#gui-2--equivalencia-gráfica-de-5a) para los hashes, las evidencias y la aceptación visual y manual pendiente.

## GUI-1 — Infraestructura gráfica reutilizable

Implementada en [tests/gui/e2e](../../tests/gui/e2e/README.md), en `task/gui-validation` desde `2b1d7b7`. Numerical Data sobre `b8f0774` completó dos series EN/ES/CA con seis sesiones independientes, 24 estados y tres comparaciones exactas del DOM entre series. Las capas funcional, estadística y de internacionalización pasaron en las seis sesiones. La evidencia PNG/JSON/HTML y el PDF están fuera del repositorio. La revisión visual, la aceptación manual y la ejecución de los escenarios bivariantes preparados siguen pendientes. Véase [validación gráfica](GUI_VALIDATION.md) para el inventario, las versiones y los resultados.

## 4E.6 — Phase 4 closure, 2026-12-03

The maintainer accepted `b8f0774c5adccbb6e140b1aa72f67ab93317bca6` on Linux with 6 PASS, 0 FAIL, 0 NA and no incidents. OR-EN, OR-ES, OR-CA, W-EN, W-ES and W-CA all passed. The maintainer also approved the independent ChatGPT Módulo saRa review.

Before integration, the clean work branch, its tracking ref and the live SSH ref matched at `510b79243865d8c511dce255f14f98b3720f5324`. Its parent is the accepted code commit and the only differences are development documents. The local, tracking and live maintenance refs matched at `3b1e0bf9cf67805d39f101d8ecf7692aedbcf7a5`. After confirming ancestry, `git merge --ff-only` advanced `maintenance/1.0.1` to `510b792`. The integrated tree was compared with the accepted code across all paths outside `docs/development`. The accepted saRa 1.0.0 archive SHA-256 remains `e435ed2204001925de196361a3b8fd866bf4670f97a19a0f1a4aa2183af7fb7c`, its build metadata identifies `b8f0774`, and all 881 installed files matched it byte for byte. The accepted build and installation were reused.

| Check | Post-integration result |
| --- | --- |
| Local R 4.6.2, jmvcore 28.3 | 3403 PASS, 0 FAIL, 0 WARN, 3 SKIP. Same locations for the narrow upstream skips. |
| Bundled R 4.5.0, jmvcore 2.7.12 | 3401 PASS, 4 FAIL, 3 WARN, 0 SKIP. Failure and warning locations matched the accepted candidate. |
| JavaScript, bundled Node 16.14.2 | 34/34 PASS. |
| YAML and i18n | Parsed 12 analysis, 12 result and 12 UI YAML files. Native catalogue extraction matched 595/595 keys and translations per ES/CA catalogue. The installed archive also contains 595 keys per locale. |

The four bundled failures are the empty-selection assertion in `test-interface-dependencies.R:263` and the footnote-cache assertions in `test-jmvcore-footnote-cache.R:45,74,75`. The three warnings are the minimum-of-empty-input warnings from distribution plot checks at `test-audit-review.R:88` and twice at `test-translation-output.R:1287`. The local skips are the documented jmvcore 28.3 empty-selection case and two cache cases. Local jmvtools is 28.4, devtools 2.5.2, testthat 3.3.2 and yaml 2.3.12. The accepted installation uses Flatpak deployment metadata 2.7.27, jamovi executable 2.7.30.0 and native compiler detection 2.7.30.

### Whole-phase audit

| Phase | Evidence at closure |
| --- | --- |
| 4A — Inventory | The development roadmap records the inventory complete. Closure checked the 12 analysis/result/UI schema sets and reviewed the later per-analysis 4E inventory evidence. |
| 4B — Dependencies | Setup and saved-option changes at `b6c7584`, followed by the audited 4E.2B binding and scalar corrections at `191a961`. The maintainer accepted 23/23 manual checks in 4E.2D. F4E-01–04 are resolved. |
| 4C — Layout | Multilingual changes at `1580ed8` were followed by the 4E.3 visual check on `ff82ebe`. The maintainer accepted 36/36 checks across the 12 analyses in EN/ES/CA. |
| 4D — Frequency updates | At `5f91c10`, 10/10 filtering and weights checks and 6/6 OMV/locale checks passed. The 1183/1183 helper checks are automated evidence. No GUI speedup was demonstrated and F4-08 remains open. |
| 4E — Global audit and correction | 4E.4B recorded 14 maintainer grades and five screenshot-based technical assessments. 4E.5F scored 18 PASS and 3 FAIL, 4E.5H scored 4 PASS and 1 FAIL, and 4E.5I closed the remaining title finding with 6/6 PASS. |

The final disposition is recorded in [Known issues](KNOWN_ISSUES.md). F4E.4-01–05, F4E.4-07 and F4E.5-01–03 are resolved. F4-08 panel scrolling, F4E.4-06 explicit ordinal admission in Categorical Data, F6-01–07 terminology and presentation including initial analysis states, the published and proposed jmvcore issues, and the phase 9 cross-platform audit all remain open. The earlier GUI evidence was reviewed for closure. The newly run checks were the post-integration automated checks above.

### Phase 5 — Read-only inventory of long functions

The original [audit item 20](../../audit/JAMOVI_AUDIT_RESPONSE_2026-11-27.md) records work already done in numeric helpers, ordinal summary and the nominal dispatcher. The [historical A26 finding](../../audit/history/pre-consolidation-2026-11-27/AUDIT_TRACKER.md) records the remaining analysis-specific decomposition. The spans below are inclusive source lines at `b8f0774`, including comments and whitespace. They describe the current responsibilities and existing tests for a future phase 5 review.

| Area | Current function and size | Responsibilities and existing coverage |
| --- | --- | --- |
| Wilcoxon | [`.run()` in wilcoxt.b.R](../../R/wilcoxt.b.R#L12-L218), 207 lines | Complete-pair selection, missing-data policy, test and interval dispatch, rank results, notes and plot state. Rank and interval helpers already exist. See the Wilcoxon HL and 4E pair-lifecycle tests. |
| Bivariate contingency/frequency builder | [Nominal `.FREQSTable()`](../../R/bivcat.b.R#L157-L342), 186 lines, and [ordinal `.FREQSTable()`](../../R/bivord.b.R#L174-L351), 178 lines | Both construct frequency schemas, total columns and incomplete-selection layouts. Expected counts and the related visibility rules are nominal-specific. Preserve table keys and empty-level behavior. See nominal refactor, categorical table visibility and bivariate output tests. |
| Ordinal association | [`.run()` in bivord.b.R](../../R/bivord.b.R#L20-L171), 152 lines | Frequency population and plot preparation precede concordance/discordance, tie handling, association measures and their explanatory notes. `.saraWilson()` is already shared. See ordinal association notes, audit statistics and bivariate output tests. |
| Continuous distributions | [`.run()` in contvars.b.R](../../R/contvars.b.R#L21-L170), 150 lines | Active-family validation and repeated density, cumulative, survival and quantile dispatch populate the result tables. `.saraDistribution()` already serves the plot path. Existing coverage includes active/inactive options, boundaries and display windows. |
| Categorical summary | [`.preparePlots()`](../../R/catsummary.b.R#L239-L381), 143 lines, and [`.initPlots()`](../../R/catsummary.b.R#L110-L191), 82 lines | Initializes five plot types and prepares their frequency data, geometry and ordering. The frequency table already delegates to shared helpers. Existing tests cover categorical plot ordering, themes, palettes and frequency tables. |

The inventory is complete. Refactoring has not started.

## 4E.5H — Reduced manual validation on Linux

The maintainer reported 4 PASS, 1 FAIL and 0 NA for candidate `9731cee`. MX-G1, MX-G2, OR-G2 and OR-G3 passed. OR-G1 failed solely because the title `Statistics` remained in English when the interface was set to Spanish or Catalan. The maintainer validated F4E.5-01 and F4E.5-02 and opened F4E.5-03 at low priority.

## 4E.5I — Localized titles for reconstructed tables

The clean `task/4e-edge-cases` checkout, its tracking ref and the live SSH ref matched at `7dc4680f6302d5ec580a020a45b7a082880ab80d` before editing. The corrected code is `b8f0774`.

- **Cause and scope** — jmvcore localizes the original result tree during analysis initialization before running saRa's initialization method. The generated `ordSummaryResults` and `wilcoxTResults` constructors supply English schema titles. The replacement tables are added later and retain those titles. The new tests reproduced both defects in ES and CA, and the same eight assertions failed against the actual installed `9731cee` catalogues in bundled R. The correction calls the public `self$translate()` and `setTitle()` on the fresh tables, with the title from each generated schema. The existing catalogue entries, calculations and result schemas are preserved.
- **R tests** — Local R 4.6.2 with jmvcore 28.3 and bundled R 4.5.0 with jmvcore 2.7.12 both gave 117 PASS, 0 FAIL, 0 WARN and 0 SKIP in the three focused files. The 33 new assertions cover both replacement tables in EN/ES/CA at startup and after storage or pair changes. The full local suite gave 3403 PASS, 0 FAIL, 0 WARN and the three existing SKIP, versus 3370 PASS at `9731cee`. The full bundled suite gave 3401 PASS, 4 FAIL, 3 WARN and 0 SKIP, versus 3368 PASS with the same four failures and three warnings at `9731cee`. The affected bundled assertions and warning locations matched the baseline.
- **JavaScript and internationalization** — Node 16.14.2 passed all 34 assertions. Native catalogue extraction matched the 595 keys and translations per ES/CA catalogue. The two titles use existing keys.
- **Build and installation** — The Flatpak metadata reports 2.7.27, the executable reports 2.7.30.0 and jmvtools detects 2.7.30. Native preparation reproduced the tracked R headers. The saRa 1.0.0 build reused the existing dependency cache and produced archive SHA-256 `e435ed2204001925de196361a3b8fd866bf4670f97a19a0f1a4aa2183af7fb7c`. Both compiled catalogues are byte-identical to `9731cee`. Installation exited successfully with engine shutdown messages including `ConnectionLostException`. All 881 installed files matched the archive byte for byte. The installed module with actual EN/ES/CA catalogues passed all 33 title regression assertions with 0 FAIL, 0 WARN and 0 SKIP.

### Manual checklist used for 4E.5I

Use the Linux module with build `b8f0774`. In each locale, open Ordinal Data with an integer ordinal, enable general statistics and Range, then switch the column to text and back. Open Wilcoxon with a complete pair and enable the main result table. Remove and restore that pair in the same analysis. Check both table titles before and after each change and record PASS/FAIL/NA.

| Locale | Ordinal Data | Wilcoxon |
| --- | --- | --- |
| EN | Statistics | Wilcoxon T test and effect sizes |
| ES | Estadísticos | Contraste T de Wilcoxon y tamaños del efecto |
| CA | Estadístics | Contrast T de Wilcoxon i grandàries de l’efecte |

## 4E.5F — Manual validation on Linux, 2026-12-03

The maintainer reported 18 PASS, 3 FAIL and 0 NA for candidate `dd271ad`.

| Analysis | PASS | FAIL | NA |
| --- | ---: | ---: | ---: |
| Wilcoxon | 5 | 0 | 0 |
| Mixed Data | 4 | 0 | 0 |
| Mann–Whitney | 5 | 0 | 0 |
| Distributions | 4 | 0 | 0 |
| Ordinal Data | 0 | 3 | 0 |

Mixed Data included PASS for MX04 with an unused level. The maintainer also reported blank plots when there were no valid grouped observations (F4E.5-01). All three Ordinal Data checks failed on the same missing statistic labels (F4E.5-02). Calculations and preference retention during storage changes behaved as expected.

## 4E.5G — Corrective candidate and automated evidence

The starting branch `task/4e-edge-cases` was clean, and local HEAD, the tracking ref and the live SSH ref matched at `307068767ccc6854ac1366635212e601fb6ca410`. This was the documentation commit following code candidate `dd271ad`. The two code commits are `1e7bcbf` (Mixed Data) and `9731cee` (Ordinal Data). The candidate build uses `9731cee`.

- **Mixed Data (F4E.5-01)** — Initialize the selected image states and render a translated message when the plot input contains no finite numeric value with valid group membership. The three image callbacks cover histogram, density, normal curve, box plot, violin, data points and Q-Q. The normal curve groups only observed plot rows. Tests render all seven options with zero rows, all-missing groups, nonoverlapping valid numeric and group values, and observed groups with an unused level.
- **Ordinal Data (F4E.5-02)** — Before editing, a public jmvcore table probe returned `"Range"` with row-first creation and `NULL` with column-first creation. The new label assertions also reproduced the failure against the original analysis. Create the row before adding the first eligible column and retain the existing translation and result population paths. Tests check all 23 enabled statistic labels, including percentile and inner range, plus values, notes, visibility, preference retention and direct R behavior.
- **R tests** — Focused tests in local R 4.6.2 with jmvcore 28.3 and bundled R 4.5.0 with jmvcore 2.7.12 each gave 224 PASS, 0 FAIL, 0 WARN and 0 SKIP. The full local suite gave 3370 PASS, 0 FAIL, 0 WARN and 3 existing SKIP (baseline 3216 PASS). The full bundled suite gave 3368 PASS, 4 FAIL, 3 WARN and 0 SKIP (baseline 3214 PASS, 4 FAIL, 3 WARN and 0 SKIP on `dd271ad`; earlier comparator `3b1e0bf` had 3021 PASS with the same failures and warnings). The bundled failures are the known empty-selection assertion and three native footnote-cache assertions. The warnings are the existing empty-minimum warnings in distribution plots. Each full suite gained 154 passing assertions.
- **Toolchain and i18n** — Git 2.34.1, OpenSSH 8.9p1, jmvtools 28.4, devtools 2.5.2, testthat 3.3.2 and yaml 2.3.12 locally. Node 16.14.2 passed all 34 JavaScript assertions. Native catalogue extraction matched the 595 keys and translations per locale in the tracked ES and CA files. There were no missing or obsolete messages and no fuzzy entries. EN is the source language.
- **Build and local installation** — Flatpak metadata reports 2.7.27, the jamovi executable reports 2.7.30.0 and native jmvtools detection reports 2.7.30. The native build reused the existing dependency cache, produced saRa 1.0.0 with build `9731cee` and left the generated R headers identical to the tracked files. The generated module YAML adds the build hash. Compiled ES and CA catalogues have the same 595 keys and the exact new translations. The archive SHA-256 is `634c03f9138587641ec6577af6d0a685c7aa971f18a396112e8a987ebf8cbbbe`. The install command exited successfully and logged a desktop bus warning. The first file comparison ran before installation had settled. The repeated comparison verified all 881 installed files byte for byte. The installed package passed the same 224 focused assertions with zero failures, warnings and skips. The maintenance branch remains at `3b1e0bf`.

### Reduced manual validation for 4E.5G

Open the Linux candidate with build `9731cee` in the module metadata. Record the jamovi executable version, locale and PASS/FAIL/NA. Keep each analysis instance open during the transitions.

| Check | Actions and expected results |
| --- | --- |
| MX-G1 | Use a numeric column `score` with values 1, 2, 4, 5, 7, 9. Use a nominal grouping column `group` with declared levels A, B and C and all observations missing. Enable histogram, density, normal curve, box plot, violin, data points and Q-Q one at a time, then together. Each requested image displays the message for the selected variable and grouping variable. Repeat in EN, ES and CA. |
| MX-G2 | In the same analysis, fill `group` with A, A, A, B, B, B, leaving C unused. Each requested plot shows valid data for A and B. Clear the group values again and verify the explanatory images return. |
| OR-G1 | Use an integer ordinal with scores 0, 2 and 9. Enable the statistics, including Range and IQR. Verify that every displayed statistic has a label, including dynamic percentile and inner range labels when selected. Range is 9 and IQR is 4.5. Repeat the label check in EN, ES and CA. |
| OR-G2 | In the same analysis, change the ordinal from integer to text while retaining its labels. General statistics keep their labels and results, numeric-only statistics disappear and the saved Range and IQR selections return when the column is restored to integer. |
| OR-G3 | While the first ordinal uses text storage, add a second integer ordinal with scores 0, 4 and 10. Range and IQR labels are visible, their values for the numeric ordinal are 10 and 5, and their cells for the text ordinal are unavailable with the relevant explanation. Restore integer storage for the first ordinal and verify the original values and labels return, with the text-only explanation cleared. |

## 4E.5A–E — Original candidate and pre-validation evidence

Base `3b1e0bf9cf67805d39f101d8ecf7692aedbcf7a5` on `task/4e-edge-cases`. The base, its tracking reference and live GitHub agreed before branching. The working tree was clean.

- **4E.5A, Wilcoxon (`c50a3fb`)** — Listwise deletion only uses variables from complete pairs. Recreate the primary table from its generated schema with fresh cells using public result APIs. Retain user notes and hide the table when no complete pair remains. A reused-analysis regression covers partial removal, full removal and re-addition with different tie counts. Local R 4.6.2 and jmvcore 28.3 passed 618 focused assertions, including 25 new ones. Bundled R 4.5.0 and jmvcore 2.7.12 passed the 25 new assertions with the installed native libraries. Both runs had zero failures, warnings and skips. Pending manual jamovi acceptance.
- **4E.5B, Mixed Data and Mann–Whitney (`12e3dd1`)** — Declared empty groups use the existing empty numeric summary, producing N=0 and missing statistics. Empty group grids are safe, grouping metadata is refreshed on initialization, and plots with no complete grouped observations have no state. Mann–Whitney uses two separate notes with EN/ES/CA text, clearing each when disabled. Local focused run yielded 954 PASS, 0 FAIL, 0 WARN and one existing jmvcore 28.3 skip. Bundled R yielded 46 PASS, 0 FAIL, 0 WARN and 0 SKIP on the new regressions. Pending manual jamovi acceptance.

- **4E.5C, distributions (`4f9ad60`)** — Removed the unconditional option bounds for family-specific parameters. The existing active-family checks remain in the R result and plot paths, and shared input bounds and parameter types and defaults remain in the generated options. Native preparation changed only the two expected generated R files. The focused run gave 695 PASS, 0 FAIL, 0 WARN and 0 SKIP in local R. Bundled R gave 98 PASS, 0 FAIL, 0 WARN and 0 SKIP for the new cases. Pending manual jamovi acceptance.

- **4E.5D, Ordinal Data (`ee779cb`)** — In jamovi sessions, numeric-only summaries and plots use stored scores and rebuild statistics when eligibility changes. In mixed selections the numeric cells remain valid and text cells are unavailable. Plain ordered factors supplied through the R API keep their existing behavior. Local focused run yielded 654 PASS, 0 FAIL, 0 WARN and 0 SKIP. Bundled R gave 24 PASS, 0 FAIL, 0 WARN and 0 SKIP on the new regressions. Node 16.14.2 passed all 34 assertions, including 12 added for Range and IQR preference retention. Pending manual jamovi acceptance. [jamovi data handling](https://dev.jamovi.org/tutorial/tuts0202-handling-data/) · [Engine factor conversion](https://github.com/jamovi/jamovi/blob/main/engine/engine/readdf.cpp)


- **4E.5E, complete audit** — Candidate source `dd271ad30f9b3c0f8cc5e9442685fd296917af93`. The initial full local run found an existing direct-call fixture that needed the previous default argument preserved. After restoring that default, all 36 testthat files yielded 3216 PASS, 0 FAIL, 0 WARN and the three existing version-specific skips. Bundled R full-suite comparison yielded 3021 PASS on `3b1e0bf` and 3214 PASS on the candidate, with the same four FAIL and three WARN in each. The four failures are the known empty-selection assertion and three native footnote-cache assertions. The warnings are the same three empty-minimum warnings in distribution plot checks. The skips remain scoped to local jmvcore 28.3. All 193 new assertions passed in the bundled suite and again against the installed package with no failures, warnings or skips.
- **JavaScript and internationalization** — Bundled Node 16.14.2 passed all 34 assertions. Native catalogue extraction matched the 594 translated keys and translations per locale in the tracked ES/CA files, with no missing or obsolete messages and no fuzzy entries. Both compiled catalogues have the same 594 keys, including the two new notes. EN remains the source language.
- **Build and local installation** — Native compiler for Flatpak jamovi 2.7.30.0 and R 4.5.0 reused the existing dependency cache, with no dependency or version changes. Generated R matched the tracked headers. The generated module YAML added the explicit build hash. SHA-256 of `saRa_1.0.0.jmo` is `86f91ea02a76d05a39900edd3dc0802f9c16c5a1f7bfac0c715c699584b2bbe8`. The install command exited 0 with engine shutdown messages including `ConnectionLostException`. All 881 installed files matched the verified archive byte for byte. `maintenance/1.0.1` remains at `3b1e0bf`.

### Manual acceptance checklist for 4E.5

Use the Linux jamovi candidate whose module metadata lists build `dd271ad`. Record the dataset, jamovi version and PASS/FAIL for each action. Preserve each analysis instance during the edit-and-restore checks.

1. **Wilcoxon listwise.** Select `NumericLow` and `NumericMedium` and enable listwise deletion. Add `AllMissing` to either slot in a second pair. T=714.5, z=-18.25 and p<.001 should remain. Completing the second pair should apply ordinary listwise deletion. Removing the extra pair should restore the baseline.
2. **Wilcoxon notes.** Start with a pair that has four ties. Remove one of two selected pairs, then all pairs. Verify old tie notes disappear, the empty main table is hidden, and adding a valid pair shows only its current notes.
3. **Mixed Data.** Group `NumericLow` by nominal `AllMissing` with A/B levels. Check the empty-group counts, missing statistics and effects, and absence of stale plots. Restore `Group` and verify valid effects and plots return. Include an unused level alongside an observed one.
4. **Mann–Whitney.** Toggle the two effect indicators independently, together and off again. The active notes and their translations should follow the options in EN, ES and CA. Check that the statistic values stay the same at identical settings.
5. **Distributions.** Enter negative t degrees of freedom and switch to Normal. Enter negative Binomial trials and switch to Poisson. Valid results should return without resetting stored invalid input, and the original family should reject that input when reselected.
6. **Ordinal Data.** With Range and IQR on, change a selected column with numeric-looking labels from numeric storage to text and back. Check text-only and mixed selections with a second numeric ordinal. Numeric results disappear for the text-only selection, the mixed selection keeps numeric results with unavailable text cells, and the stored preferences and results return on restoring numeric storage.

The maintainer performs manual acceptance. F4E.4-06 remains a design decision. F4-08 and the separately documented upstream issues remain open. F6-05 through F6-07 remain in the roadmap.


## 4E.4B — Manual validation and technical follow-up (2026-12-03)

**Manual evidence and attribution** — Linux on `1c64713c35a2caa467adb78a19aa8505e3eaa564`. The maintainer explicitly graded the initial 14 checks. Five subsequent checks were documented by screenshots and reviewed technically with ChatGPT Módulo saRa. The previous report recorded an aggregate of 10 PASS and 9 FAIL for all 19 observations. That aggregate is historical and cannot be attributed to the maintainer as 19 explicit grades. The available handoff does not give a separate PASS/FAIL breakdown for the initial 14. In the technical assessment, M02 is functionally acceptable: Ordinal Data rejects a column changed from ordinal to nominal and recovers after restoring the ordinal setting. The R probe reproduced the controlled nominal rejection.

**Technical checks** — The local branch, tracking ref and live GitHub ref matched at the start, with a clean checkout. The installed module matched all 881 files in the accepted archive. In an isolated source copy, used R 4.6.2 with jmvcore 28.3, jmvtools 28.4, testthat 3.3.2 and yaml 2.3.12. The Flatpak probe used installed saRa, R 4.5.0 and bundled jmvcore 2.7.12. The executable version of the audited deployment is 2.7.30.0 as recorded previously, and its Flatpak metadata reports 2.7.27. The 26 focused R scenarios in each runtime returned 17 values and nine errors, including expected rejections and the known empty-selection failure. These are probe outcomes independent of the manual scores. A separate Wilcoxon table probe reproduced the four-tie footnote after row removal in both runtimes. Seven existing focused test files yielded 272 PASS, 0 FAIL, 0 WARN and the original three 28.3 skips. The full suite, module build and installation were outside this documentation batch.

### Technical assessment and proposed 4E.5 scope

| Finding | Severity and origin | Manual observation and technical evidence | Proposed scope |
| --- | --- | --- | --- |
| F4E.4-01 | Medium, saRa | `NumericLow` grouped by nominal `AllMissing` with declared levels A and B raises `subscript out of bounds`. Selecting `Group` restores results. Both R runtimes reproduce the error with synthetic data. In `bivmix.b.R`, the group grid includes declared levels but an empty group has no statistic list to index in `.populateIndicesTableNum()`. | Propose `N=0` for empty groups and missing values for statistics that cannot be computed. Handle zero-row/no-level input separately from declared empty groups. Review effect sizes and plot state for missing, sparse and valid groups. Preserve effects and plots for valid data and the existing quiet behavior for incomplete selections. |
| F4E.4-02 | High, saRa | `NumericLow` and `NumericMedium` give T=714.5, z=-18.25 and p<.001. Adding `AllMissing` in a half-filled second pair under listwise deletion makes the first pair NaN. Removing it restores results. In both R runtimes the synthetic first statistic is finite alone, becomes NaN with the half-filled pair under listwise deletion and stays finite per analysis. In `wilcoxt.b.R`, columns are collected before the incomplete-pair check. | Collect the variables for listwise deletion only from fully defined pairs. Preserve the treatment of all complete pairs, their order, and existing per-analysis behavior. |
| F4E.4-03 | Medium, saRa result visibility with a reproduced jmvcore limitation | Removing all pairs clears rows but leaves the table and four-tie footnote. The result YAML clears on `pairs` and the table visibility depends only on result options. Public `Table$deleteRows()` left the actual four-tie footnote with zero rows in both runtimes. A bare table reproduced the cached footnote after `setRow()` and `deleteRows()`. Hiding the table left the cache intact. A fresh no-pair call with zero-row data hit the upstream selection helper before result initialization, so it did not exercise the GUI transition. | Prioritize stale footnotes. Trace result clearing and repopulation on removing all pairs and a subset. Use supported result lifecycle APIs to prevent obsolete footnotes from reappearing, and check visibility in the empty state. Hiding an empty table alone is insufficient if an obsolete note returns later. Keep the upstream issue and skip conditions intact. |
| F4E.4-04 | Low, saRa | The combined probability-of-superiority and rank-biserial note appears with both options off. `umw.b.R` sets it unconditionally. All four combinations reproduced identical text in both R runtimes. | Give `pSup` and `rankCorr` independent keyed notes and clear each when its option is off. Keep the current descriptions of the comparison direction and sign convention. Update ES and CA translations through native extraction. |
| F4E.4-05 | Medium, interaction of saRa declarations with native option validation | Entering negative t degrees of freedom blocks switching to Normal. Entering a negative Binomial trial count blocks switching to Poisson. Public analysis calls, generated options and standalone `OptionNumber` / `OptionInteger` checks reproduced rejection in both runtimes. The YAML bounds apply before the distribution-specific R validators run. | Move only distribution-specific constraints that reject inactive values to validation of the active family, preserving field types, defaults and unrelated bounds where feasible. Verify that every relocated check is enforced for active input on table and plot paths, with no silent coercion, clamping or reset. |
| F4E.4-06 | Pending design decision, saRa selection policy | A selected nominal column remains after switching to ordinal, although ordinal columns cannot be added from the supplier. The nominal JavaScript supplier filters available items only. Categorical Data accepts an ordered factor via R in both runtimes. | Compare offering ordinal variables explicitly with consistently enforcing nominal eligibility for persisted selections. Review saved analyses and the intended interpretation before choosing. No implementation in the proposed fixes batch. |
| F4E.4-07 | Medium, saRa metadata, computation and result visibility | Numeric-to-text storage disables Range and IQR while preserving selections, but numeric results remain in the session. JavaScript uses storage type. On a fresh R call in both runtimes, the header guard omits Range for words but IQR still appears as unavailable. With an ordered factor lacking storage metadata and levels `0/2/9`, the R fallback computes Range=9 and IQR=6.75. Explicit character-valued metadata yields no numeric result in that probe. In mixed selections the numeric column retains its values and the text column gets unavailable cells. | Align numeric eligibility at the client, calculation and result lifecycle. Establish which runtime metadata survives the GUI conversion and clear stale output on data changes. Preserve intentional R behavior for plain ordered factors pending a compatibility decision. Suppress numeric-only results for text-only selections, retain numeric results and unavailable text cells for mixed selections, and restore output from the saved preferences on numeric conversion. |

### Regression tests and acceptance for 4E.5

| Finding | Automated regression | Manual acceptance in the same jamovi session |
| --- | --- | --- |
| F4E.4-02 | Extend paired rank and HL fixtures with a half-filled pair in each direction and complete-pair controls. Compare statistics, sample inclusion and CI inputs for listwise and per-analysis modes. Assert joint complete-case selection when all pairs are complete. | Repeat the reported pair edit. T=714.5, z=-18.25 and p<.001 remain unchanged while the second pair is incomplete. Completing that pair applies ordinary listwise deletion. |
| F4E.4-03 | Extend result lifecycle tests with four ties, partial removal, full removal and re-addition with different ties. Assert the visible result and notes, with a separate native cache probe. | Remove and re-add pairs. Old tie counts disappear, current tie counts are correct, and the empty table behavior matches the approved scope. |
| F4E.4-01 | Extend interface dependency and mixed-effect tests for all-missing groups with declared levels, no-level/zero-row data, one observed group, partial unused levels and valid groups. Check counts, unavailable statistics, effect sizes and plot callbacks plus recovery. | Switch AllMissing to Group and back with effects and plots active. Empty groups show N=0 and unavailable statistics as approved. No generic exception or stale effect/plot. |
| F4E.4-04 | Extend superiority and translation tests with all four option combinations, on/off transitions and both installed translations. Assert exact active notes and unchanged statistic values. | Toggle either option or both. Each note appears only for its option and is correct in EN, ES and CA. |
| F4E.4-05 | Extend distribution boundary tests and option-schema checks with active/inactive pairs, both switch directions, boundaries, other parameter families and unchanged numerical references for valid inputs. Check that the stored invalid value survives switching. | Reproduce t to Normal and Binomial to Poisson. Valid families calculate immediately, the invalid input is still present when returning, and the active error is clear and recoverable. |
| F4E.4-07 | Extend the Range and selector tests to cover numeric, text, mixed, numeric-looking labels, explicit metadata and metadata changes. Assert both value and visibility for numeric-only outputs and that preferences survive conversion. | Convert a selected ordinal column to text and back with Range/IQR enabled, alone and in a mixed selection. Inapplicable results disappear or show unavailable in mixed selections, and valid results return when numeric storage is restored. |

Order the work in small batches, with F4E.4-02 and F4E.4-03 first. Run focused regressions in both R runtimes where possible, then the full validation protocol before candidate acceptance. Functional implementation and statistical or compatibility decisions await explicit approval. F4-08, native footnote and other upstream issues remain open. F6-05 initial result states, F6-06 irrelevant normality notes and F6-07 distribution error presentation are tracked in the [Roadmap](ROADMAP.md).

## 4E.4 — Preliminary automated audit (2026-12-02)

- **Code and runtime** — Audited `ff82ebe171632974d36aca389121fb944390abf3` on `maintenance/1.0.1`. Local HEAD, tracking and live GitHub refs matched, and the checkout was clean. The historical branch matched `191a961` locally and remotely. All 881 installed files matched the approved archive. Ran source probes in Git 2.34.1's isolated archive with R 4.6.2, jmvcore 28.3 and yaml 2.3.12. Ran the same R matrix against installed saRa in the active Flatpak with R 4.5.0 and explicitly selected the bundled jmvcore 2.7.12. Flatpak metadata reports 2.7.27.
- **Existing coverage reused** — Reviewed the 32 testthat files by scope, focusing on interface dependencies, frequency ranges and tables, rank analyses, normality and distribution boundaries, plus the 22 existing JavaScript supplier assertions. Used accepted 4D filtering, weighting and OMV coverage, 4E.2D UI bindings and 4E.3 visual validation. The full suite and the accepted checks were not rerun.
- **YAML** — 12/12 analysis schemas passed cross-checks of analysis, interface and result names, empty selector defaults, single-slot targets and paired slots. Both distribution panels have no variable selector and map each listed distribution to a radio control, with Normal and Binomial as their respective defaults.
- **JavaScript** — 86 focused assertions passed with bundled Node 16.14.2 and control doubles. Checked nominal supplier idempotence, ordinal measure/storage type changes, dependent percentile and plot controls and retention of selections and toggle values.
- **R** — 53 calls per runtime across all 12 analyses, with 35 returns and 18 errors in each. These counts describe observed outcomes, including the Wilcoxon incorrect return below. Of the 18 errors, 10 were the same upstream empty-selection error, two were the Mixed Data defect and six were guarded rejections (no complete observations, unordered variables, unsupported infinity or one observed Mann–Whitney group). No warnings were emitted. The matrix covered empty and partial arguments, one complete observation, self-selection, all-missing or zero-row input, incomplete pairs, distribution defaults and fresh valid calls after edge cases. Two additional local probes confirmed input rejection for zero Normal scale and out-of-range Binomial probability. Fresh calls exercise the R entry point. The manual checklist covers recovery within a live analysis.

### Functional findings

| Finding | Severity | Reproduction and origin |
| --- | --- | --- |
| F4E.4-01 | Medium | Reproduced in both R runtimes. In Mixed Data select a valid numeric column and a factor with declared levels but every value missing, or pass a zero-row dataset with both columns selected. saRa raises `subscript out of bounds` in `.populateIndicesTableNum()` while indexing group statistics. A fresh call with an observed group returns. GUI exposure and same-session recovery await confirmation. |
| F4E.4-02 | High | Reproduced in both R runtimes. In paired Wilcoxon with listwise deletion, use a complete pair and add a half-filled pair whose selected column is all missing. The first pair has a finite statistic alone and NaN with the half-filled pair. saRa gathers columns from all pairs before listwise deletion and skips incomplete pairs later. Observed through the R entry point. Whether a half-filled row is submitted during a jamovi session remains to be checked. |
| Known empty selection | Medium in the public R path | Reproduced on both jmvcore versions in all 10 variable-based calls with an explicitly empty selection. Standalone `jmvcore::select(iris, character())` produces the same `invalid 'row.names' length` error, independently of saRa. GUI session impact is unverified. Keep the existing 28.3 test skip scope. |

The two saRa implementation files are identical between `05f04b2` and `ff82ebe`. F4-08, native footnote issues and the other upstream limitations remain in [Known issues](KNOWN_ISSUES.md). The Wilcoxon help text that says “t-test” is a terminology issue already in phase 6. The loss of observations in 4E.4-02 is a functional issue. The 4E.4B observations above supersede the pending GUI questions in this preliminary record.

### Checklist prepared before 4E.4B

1. **Empty to valid and back.** In each of the 10 variable-based analyses, open with nothing selected, add a valid selection, remove the last required input, then re-add it in the same instance. Check for a usable waiting state, no engine error or stale results, and restored results. For the two distribution panels, clear the currently selected distribution's required numeric field and restore it. Check the client handles the temporary blank and refreshes the results.
2. **Live variable metadata.** With Nominal and Ordinal Summary open, change a selected column's measurement type in the data editor. Compare the supplier and selection shown by jamovi. For a selected ordinal column, change numeric storage to text and back and verify the dependent controls update, retaining saved option values when available again.
3. **Mixed Data.** With an analysis already producing results, switch to a grouping factor whose labels exist but whose values are all missing, then restore the valid group. Record the displayed error or empty state and whether the same analysis recovers.
4. **Paired Wilcoxon.** With listwise deletion selected and one valid pair, add an all-missing numeric variable to one slot of a second pair. Check whether jamovi submits the half-filled row and changes the first pair's statistic. Remove the half-filled row and check recovery. Record the effect before and after the edit.

Record Linux jamovi version, action and PASS/FAIL/NA. For unexpected results, record the input, message and recovery behavior. Visual, translation and numerical checks already accepted in earlier phases do not need repeating.

## 4E.2B integration and 4E.2D acceptance (2026-12-02)

- **Code reference** — `maintenance/1.0.1` advanced by fast-forward from `05f04b24e73ff88e7478a50a3079b7771d8fc4d8` to `191a9618464aa23d0f506fb97208b535d72fd13a`. Before integration, candidate and maintenance refs matched their corresponding tracking and live GitHub refs. The work tree was clean. The historical branch `task/4e-ui-dependencies` points to the accepted candidate.
- **Manual jamovi acceptance** — The maintainer reported 23/23 PASS in Linux with no incidents. Preparation and synchronization 2/2, Mann–Whitney 4/4, Wilcoxon 4/4, Bivariate Categorical 4/4, Bivariate Ordinal 5/5, and EN/ES/CA and statistical results 4/4. The maintainer also approved the independent ChatGPT audit and authorized integration. The reported totals are grouped by check area. Dataset and individual observations were not supplied in the acceptance summary.
- **Post-integration tests** — `devtools::load_all(); devtools::test()` on an isolated archive of the integrated commit passed 3023 assertions across 32 testthat files with 0 failures, 0 warnings and 3 known jmvcore 28.3 skips (empty selection row count and stale footnotes after `setRow()` and `deleteRows()`). The frequency-selector script passed its 22 assertions with bundled Node 16.14.2. Both commands exited 0. `git diff --check 05f04b2 191a961` passed. Full logs stayed outside the checkout.
- **Environment** — R 4.6.2, jmvcore 28.3, jmvtools 28.4, testthat 3.3.2, devtools 2.5.2, yaml 2.3.12, Git 2.34.1 and OpenSSH 8.9p1. Active Flatpak deployment metadata still reports 2.7.27. The executable and bundled jmvcore readings below come from the candidate preparation. The pre-validation comparison verified all 881 installed files against the candidate archive.

### Resolved findings

| Finding | Resolution |
| --- | --- |
| F4E-01 | Quoted ambiguous YAML scalars `n`, `N` and `.`, including the three approved additional result titles. The corresponding UI identifiers were already quoted. Native generation preserved the literals and generated R results. |
| F4E-02 | Restored the final LF in `bivcat.u.yaml`, `discvars.u.yaml` and `testnorm.u.yaml`. |
| F4E-03 | Mann–Whitney and Wilcoxon enable the replicate field with Bootstrap and either a median interval or the corresponding plot. The accepted manual checks cover nested controls and retained values. |
| F4E-04 | Bivariate Categorical and Bivariate Ordinal enable row and column orientation for their applicable plots. The accepted manual checks cover each plot and retention when disabled. |

F4-08 and the upstream issues remain open in [Known issues](KNOWN_ISSUES.md).

## 4E.3 — Visual consistency accepted

Parsed all 12 UI YAML files and reviewed the multilingual layout reference `1580ed8`. The installed ES and CA catalogues have identical sets of 593 message keys. On 2026-12-02 the maintainer accepted visual validation on Linux at `ff82ebe`. All 36 analysis-locale checks passed across the 12 analyses in EN, ES and CA, with no incidents or further visual corrections required.

| Source observation | Visual checklist used for preparation |
| --- | --- |
| Bivariate Categorical and Bivariate Ordinal group Cells, Statistics and Plots in collapsible panels. Bivariate Numerical and Mixed Data group Statistics and Plots. | Compare spacing, heading hierarchy and wrap in comparable Statistics and Plots groups. Check the orientation controls in the panels where they apply. |
| Numerical Summary, Ordinal Summary and Mixed Data place dependent fields below their controls following the multilingual layout work in `1580ed8`. | Check indentation and usable input widths with each dependent field visible. Compare the abbreviated frequency labels where available. |
| Mann–Whitney and Wilcoxon use expanded layouts with parallel interval groups. Mann–Whitney has a UI override of `Median CIs`; Wilcoxon takes the full title from `wilcoxt.a.yaml`. | Compare alignment, wrapping and readability of the interval label, method, width and replicate controls. Record actual behavior before proposing any wording or layout change. |
| Categorical Summary, Continuous and Discrete Distributions, and Normality Tests use different panel headings suited to their controls. | Check heading and control alignment and ensure translated labels remain readable as the panel narrows. |

## 4E.2B — Candidate preparation evidence (2026-12-01)

- **Code evaluated** — Candidate source on `task/4e-ui-dependencies`, based on `maintenance/1.0.1` at `05f04b24e73ff88e7478a50a3079b7771d8fc4d8`. At start, local HEAD, maintenance tracking ref and live maintenance ref matched. The tracked and untracked work tree was clean. Existing ignored paths remained present.
- **Toolchain** — Git 2.34.1, OpenSSH 8.9p1, R 4.6.2, jmvcore 28.3, jmvtools 28.4, yaml 2.3.12, testthat 3.3.2 and devtools 2.5.2. Bundled Node 16.14.2. Flatpak metadata 2.7.27, jamovi executable 2.7.30.0 and jmvtools runtime detection 2.7.30. The jamovi runtime includes R 4.5.0 and jmvcore 2.7.12.
- **Tests** — Maintenance reproduction across 31 testthat files yielded 2985 PASS, 0 FAIL, 0 WARN and 3 SKIP. The candidate across 32 files yielded 3023 PASS, 0 FAIL, 0 WARN and the same 3 local jmvcore 28.3 skips. All 38 dedicated checks passed. The frequency-selector test passed 22 assertions. An isolated check of the installed jamovi client's binding parser passed all 40 Boolean combinations across the six generated controls.
- **Native preparation and i18n** — Baseline and candidate generated identical R and prepared package assets. Generated UI JavaScript differed only in the six intended `enable` properties. The compiler preserved `n`, `N` and `.` as literal strings. The three existing UI identifiers were already quoted. Native catalogue extraction matched between baseline and candidate. The compiled ES and CA catalogues contain the same 593 message keys each.
- **Build and local installation** — Built with the native compiler for Flatpak R 4.5.0 using the existing dependency cache. The verified archive and module metadata report saRa 1.0.0. SHA-256 of `saRa_1.0.0.jmo` is `73fd23e0153a7ef7a40716b515de4ad126a3b249084bf9db16efc2e3cf4697f7`. All 881 installed files matched the archive byte for byte.
- **Files modified** — Three analysis YAML files (bivmix, numsummary, ordsummary), two result YAML files (umw, wilcoxt), six UI YAML files (bivcat, bivord, discvars, testnorm, umw, wilcoxt), `tests/testthat/test-4e-ui-dependencies.R` and development handoff documents. Generated artifacts stayed outside version control.
- **Incidents** — Native preparation needed scoped Flatpak access. The initial focused test used the Mann–Whitney option name for Wilcoxon and was corrected to assert its existing `ciMethodps` identifier. The install command exited successfully and logged desktop bus and engine shutdown messages, including `ConnectionLostException`. Installation was verified by comparing all installed files with the archive. R tests and native binding checks provide automated coverage. The maintainer accepted the GUI checks on 2026-12-02.
- **Coordination** — SSH authentication and direct GitHub reading from ChatGPT Módulo saRa were verified and accepted in Phase 0C.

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

## Fases 7 y 8 — Auditoría lingüística ES/CA

Candidato funcional en el commit que incorpora este informe,
en `task/7-8-linguistic-audit`, sobre `a3371562165501889ebd90819773cbc31c22aea9`.
El cambio funcional se limita a `jamovi/i18n/{es,ca}.po` y a la ayuda inglesa
de la prueba U de Mann–Whitney en `jamovi/umw.a.yaml`.

| Idioma | Claves | Traducciones modificadas |
| --- | ---: | ---: |
| ES | 593 | 82 |
| CA | 593 | 88 |

El [inventario](PHASE_7_8_INVENTORY.json) recoge la clave inglesa, traducción
anterior y nueva y motivo de cada cambio, además de la clave inglesa anterior
de la ayuda corregida. El [glosario](TERMINOLOGY.md) incluye los términos
reservados de regresión. El oráculo de fase 6 se actualiza para la desviación
típica geométrica. Se conserva el formato numérico nativo.

Comprobaciones focalizadas en Codex con Python 3.13 y R 4.6.2. Pasaron 3 pruebas
del nuevo control, 4 de 6A, las comprobaciones de formato gettext de los dos
catálogos, la sintaxis Bash y `git diff --check`. La extracción nativa aislada
con jmvtools 28.4 confirmó las 593 claves y sus traducciones por idioma.

La preparación completa, la compilación, la equivalencia numérica y los
recorridos GUI/OMV quedan pendientes de la ejecución Linux de
[`ejecutar_7_8.sh`](../../ejecutar_7_8.sh). Pendientes revisión independiente y
aceptación manual en jamovi.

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

## 9A — Incidencia de reproducibilidad

Cambio de infraestructura en `task/9-final-audit` desde
`4c57bf5f55ce89d3afff1f7692f542f4b91491b7`. El candidato funcional sigue
en `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`. El comparador se encuentra en
[`scripts/9`](../../scripts/9).

La comprobación de solo lectura de los JMO archivados en `9-local-r2` dio FAIL
binario. Los SHA-256 en orden de compilación fueron
`7cb5be4e04759a438e2cb617576a2e351ae64d75e4dffef95ac5f43f362e1469` y
`504c4cf6fe97aaca7c9d0e27551c9f710d33ca5052938a9b2f7f93327009fbaa`.
Coincidieron 875 de 881 archivos, con seis diferentes y cero altas o bajas.
El comparador verificó las seis diferencias bajo el criterio propuesto.
R deserializó 175 objetos y verificó 125 comparaciones estrictas, 48
generadores R6, los dos objetos internos del namespace y las 53 referencias a
entornos. Las fechas de Built fueron 18:43:19 y 18:43:36 UTC del 2026-12-07.

Pasaron seis pruebas Python y diez comprobaciones R focales con Python
3.13.9 y R 4.6.2. Se comprobó la entrada `./ejecutar_9.sh --help`.
La nueva corrida es `./ejecutar_9.sh --salida "$HOME/Dropbox/saRa_GUI_Validation/9-local-r3" --hasta 9A`.
Quedan pendientes esa corrida, la revisión independiente, la aprobación del
criterio y la equivalencia funcional de 9B y 9C.

## 9B — Diagnóstico de la suite integral

Las dos suites locales sin límite de `9B-diagnostico-r1` obtuvieron 3741 PASS,
14 FAIL, 0 WARN y 3 SKIP. Referencia `a3371562165501889ebd90819773cbc31c22aea9`,
candidato `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8` y automatizador inicial
`0cf126f48819a314ed708ec8406350884ce9e01c`.

| Nº | Aserción original | Diagnóstico y corrección |
| ---: | --- | --- |
| 1 | Contingencia, línea 66, visibilidad ordinal | F6-05 usa un predicado en los resultados ordinales. El fixture creaba los resultados con selección vacía y después asignaba las opciones directamente. Se siembran ambas selecciones en el constructor para el caso visible. Los estados de selección incompleta y las comprobaciones de niveles vacíos, orden y valores permanecen. La retirada y recuperación nominal se comprueban en el fixture y la recuperación ordinal consta en `retirada.json` y `recuperado.json` de `6C-local-r7`. |
| 2 | Auditoría, línea 198, inicialización | F6-06 reconstruye la tabla para limpiar notas en caché. El mock entregaba una lista de opciones al constructor nativo. La prueba usa ahora `testnormOptions`, `testnormClass` y callbacks de cabecera y datos. Comprueba que init termine sin error y con cero filas. |
| 3 | Auditoría, línea 206, x/A | El mock omitía `private$.tests` y la ejecución no calculaba Shapiro–Wilk. La clase real ejecuta el test y mantiene la comparación independiente con `shapiro.test()` para x/A. |
| 4 | Auditoría, línea 206, x/B | La misma omisión dejaba vacía la celda x/B. Se mantiene la comparación independiente para ese grupo. |
| 5 | Auditoría, línea 206, y/A | La misma omisión dejaba vacía la celda y/A. Se mantiene la comparación independiente para ese grupo. |
| 6 | Auditoría, línea 206, y/B | La misma omisión dejaba vacía la celda y/B. Se mantiene la comparación independiente para ese grupo. |
| 7 | Auditoría, línea 214, x sin agrupación | Se retira la opción mediante el ciclo de análisis real, se consulta la tabla reconstruida y se compara con Shapiro–Wilk sobre los datos restantes. |
| 8 | Traducción, línea 754, NaN | El mock omitía el test activo. Con `private$.tests` configurado, se conserva la aserción NaN para la constante. |
| 9 | Traducción, línea 756, nota de celda | El mismo mock impedía emitir el diagnóstico. F6-06 restringe la nota metodológica KS y conserva la nota diagnóstica localizada. Se verifica su anclaje en la celda. |
| 10 | Traducción, línea 760, texto enviado al traductor | Se conserva la comprobación de la única traducción del diagnóstico. F6-07 se refiere a rechazos de parámetros de distribuciones. |
| 11 | Traducción, línea 1716, conjunto de notas EN | F6-03 prescribe 98.44% en texto y conserva los valores numéricos internos. Se actualiza el texto esperado. |
| 12 | Traducción, línea 1724, nota por celda EN | Se actualiza el mismo porcentaje y se conserva la comprobación del anclaje por grupo. |
| 13 | Traducción, línea 2347, conjunto de notas ES | Se espera 98.44% en el mensaje reordenado y se conserva la comprobación del conjunto. |
| 14 | Traducción, línea 2360, nota por celda ES | Se conserva la comparación exacta del texto y de la celda de origen con el porcentaje mostrado. |

El ejecutor registra la identidad SHA-256 del árbol de pruebas y sus archivos
en `pruebas.json`. Ambas exportaciones reciben una copia verificada de ese
árbol. Los recuentos y las firmas siguen sujetos a los perfiles históricos de
cada runtime, incluso si una incidencia nueva aparece en ambos árboles.

En las exportaciones aisladas se corrieron sólo los tres archivos afectados.
Cada exportación obtuvo 581 PASS, 0 FAIL, 0 WARN y 0 SKIP con R 4.6.2,
jmvcore 28.3 y testthat 3.3.2. Con el R integrado 4.5.0, jmvcore 2.7.12 y
testthat 3.2.3, cada una obtuvo 581 PASS, 0 FAIL, 2 WARN y 0 SKIP. Los dos
avisos tienen la firma archivada de `test-translation-output.R:1287:13`.
Los cuatro logs están en `9B-focal-r2`. El manifiesto de los 45 archivos
de `tests/testthat` tiene SHA-256
`825d7d11282634d4eade50234e44149a0193d53d8f793a7b705b8b4388eb5743`.

Se comprobó la entrada `./ejecutar_9.sh --help`. La suite integral y los
comparadores estadísticos quedan pendientes. Desde el checkout limpio del
ejecutor publicado, usar
`./ejecutar_9.sh --salida "$HOME/Dropbox/saRa_GUI_Validation/9-local-r4" --hasta 9B`.
Los expedientes anteriores se conservan.

## 9A–9C — Aceptación Linux (2026-12-08)

Candidato funcional: 8fd469fa75c75227f9406da2c5e6077bf6fdbcb8.
Automatizador: 91bc0837bbc312cc19f48c09b2e560662beda88f.
Expediente: saRa_GUI_Validation/9-local-r4.

Resultados:
- 9A: 6/6 PASS.
- 9B: 9/9 PASS.
- 9C: 51/51 PASS.
- Total automatizado: 66/66 PASS.
- Aceptación visual EN/ES/CA: 24/24 PASS.
- Filtros, pesos y persistencia: 7/7 PASS.
- F6-08: aceptación Linux en los tres idiomas.

Suite local: 3760 PASS, 0 FAIL, 0 WARN, 3 SKIP.
Suite integrada: 3758 PASS, 4 FAIL, 3 WARN, 0 SKIP.
Referencia y candidato coinciden en recuentos y firmas.
Se conservan las incidencias históricas.

Reproducibilidad binaria: FAIL documentado.
Equivalencia estructural y semántica: PASS.
Equivalencia estadística: PASS en el alcance evaluado.

F4E.4-06: decisión del mantenedor publicada en 44bc34e.
Se conserva el comportamiento actual hasta 1.1.0.

Nuevas observaciones:
- F9-01: actualización del idioma de análisis persistidos,
  reproducida también en jamovi nativo.
- F9-02: títulos diferentes entre .a.yaml y .r.yaml.
  Propuesta de revisión en 1.1.0.
Ambas pendientes de clasificación definitiva en 9E.

Preparación Windows:
- 18 OMV individuales.
- 3 OMV integrales con doce análisis.
- 1 OMV con filtros y ponderaciones.
- 22/22 archivos verificados mediante SHA-256.
- JMO Linux verificado:
  af08210d5dadd80e9f83f42555447bc7bf4be23dbe3ca8230abb7d50c1053cd8.

Protocolo y materiales archivados en 9-local-r4/Windows.
Pendientes: compatibilidad nativa Windows, validación 9D,
intercambio bidireccional OMV, cierre 9E y fase 10.

El candidato funcional permanece congelado.

## 9D — Piloto del intercambio OMV

Checkpoint `b7e4990b9af0b0c8cd29ec4c6f8417ce9df54d30` y candidato
`8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`. Ejecutor
[`intercambio_omv.py`](../../scripts/9/intercambio_omv.py).
Git 2.34.1, Python 3.13.9 y Flatpak jamovi 2.7.27 (metadatos),
2.7.30 (despliegue). SHA-256 del JMO Linux y 7/7 OMV verificados.
Evidencias en Dropbox, bajo `saRa_GUI_Validation/9D-intercambio-linux-dFksyC`.
El cliente instalado no tenía un proceso activo visible desde la
sesión. Las entradas se copiaron desde Dropbox a ese directorio nuevo.

- **PASS** `Nuevo_EN_Windows.omv`. Apertura, confirmación de los dos
  análisis tras F9, conservación de datos y opciones y equivalencia
  numérica exacta, incluidos los valores indefinidos. Superioridad
  X = 0.4788158822147388, Y = 0.48422591566635886, con referencia
  independiente. Copia de retorno y SHA-256 registrados.
- **FAIL** `Filtros_Pesos_ES_Windows.omv`. Datos binarios, niveles,
  metadatos de filtros y pesos, y opciones idénticos. Cuatro límites de
  intervalos de Wilcoxon son `NaN` en el original; sus notas registran
  `DLL 'lmom' not found`. En Linux son 39.254019 y 40.680169 para la
  primera mediana, 40.871958 y 43.956163 para la segunda. La nota local
  indica 95 % solicitado y 95.7 % informado. El OMV de diagnóstico
  queda conservado sin checkpoint PASS. La nota acredita un error
  guardado y deja por confirmar el entorno en que se guardó el OMV.
- **PENDING** Superioridad en el caso filtrado, cinco OMV restantes y
  retorno a Windows. Revisar el caso bloqueado en Windows con el JMO
  nativo y un recálculo explícito. Si cambian las evidencias, guardar un
  OMV y manifiesto nuevos para una corrida nueva.

Pruebas focales Python, 5 PASS (2 del ejecutor y 3 de escenarios GUI).
`git diff --check` PASS. Aceptación manual pendiente.

## 9D — Continuación del intercambio OMV

Partida en `b3275ed`, con el candidato funcional `8fd469f` y el JMO
Linux de 9D. Se verificaron los manifiestos de originales, del primer
FAIL y de los pilotos anteriores. La continuación usó nuevas carpetas
`9D-continuacion-linux-BDdHNJ` y `9D-prueba-aislada-linux-j3FxiE` bajo
`saRa_GUI_Validation` en Dropbox. Su `INVENTARIO_RETORNO.json` identifica
las siete copias evaluadas, su clasificación y sus huellas verificadas.

| OMV | Intercambio Linux | Superioridad X e Y |
| --- | --- | --- |
| Nuevo CA | PASS | PASS |
| Nuevo EN | PASS | PASS |
| Nuevo ES | PASS | PASS |
| Integral EN | PASS | PASS |
| Integral ES | PASS | PASS |
| Integral CA | FAIL | PASS |
| Filtros y pesos ES | FAIL | PASS |

Los siete conservaron datos, niveles, opciones, filtros y pesos.
Los cinco PASS tuvieron igualdad numérica exacta y conservaron los
mensajes. La superioridad fue X = 0.4788158822147388 e
Y = 0.48422591566635886 en los casos sin ponderar. Con filtros y pesos
activos fue X = 0.48260748788542857 e Y = 0.5133309313637182. La prueba
aislada confirmó el resultado de los integrales tras el agotamiento de
la espera del renderizado de su documento completo.

En `Integral_CA_Windows.omv` el original contiene cuatro límites
Wilcoxon `NaN` y dos notas `DLL 'lmom' not found`, como en el OMV
filtrado. En Linux se obtuvieron 39.032681–41.517215 y
40.871958–44.952538 en el integral CA. Los límites del filtrado
reprodujeron el diagnóstico anterior. Ambas copias se conservan como
diagnóstico. El mantenedor informa que el JMO nativo eliminó el error,
que la auditoría R2 registró 33/33 paquetes PASS y que hay evidencia
visual de superioridad X = 0.479. La clasificación provisional es
posible persistencia de resultados previos al recálculo nativo.
Falta comprobar los intervalos específicos en Windows.

El ejecutor [de intercambio](../../scripts/9/intercambio_omv.py)
registró cada documento y devolvió código 1 con los dos FAIL. Las
cinco pruebas focales del ejecutor y las tres de escenarios GUI
pasaron. Git 2.34.1, Python 3.13.9, jamovi Flatpak 2.7.27
(metadatos) y 2.7.30 (despliegue).

Pendiente en Windows: recalcular el integral CA y el filtrado con el
JMO nativo, revisar ambos pares de intervalos por OMV y sus notas y
archivar originales actualizados con huellas nuevas si se corrigen.
Reabrir y validar las cinco copias PASS de Linux y las copias de los dos
casos bloqueados cuando sean aptas para retorno. F9-03 y 9D siguen
abiertas.

## Automatizador permanente Windows

Entorno de desarrollo independiente de Dropbox desde
`82992c9b253cd43af1fb089cfca3779dfac17cba` en `task/9-final-audit`.
Candidato funcional `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`.
Entrada [PowerShell](../../ejecutar_windows.ps1) y
[procedimiento Windows](WINDOWS_AUTOMATIZADOR.md).

- **PASS Linux**. Git 2.34.1 y Python 3.13.9. 13 pruebas unitarias
  focales (5 Windows, 5 intercambio y 3 escenarios GUI) y `git diff --check`.
  Sintaxis de PowerShell comprobada en 7.4.13 portátil y ambos auxiliares R
  analizados en R 4.6.2.
- **PASS evidencias archivadas**. Los dos pares OMV de diagnóstico
  superaron la comprobación de reparación de Wilcoxon con los resultados
  recalculados previamente en Linux. El lector comprobó los SHA-256 de
  los siete originales y las cinco copias de retorno. Estas pruebas
  reutilizaron evidencias en modo de solo lectura.
- **PENDING Windows**. Detección efectiva, compilación ZIP nativa,
  inventario PE x64, carga de dependencias con R integrado y ejecución
  de CDP para 9D. La prueba Windows debe confirmar los límites y notas
  de `Integral_CA` y `Filtros_Pesos_ES`, la superioridad X/Y y las
  cinco copias de retorno. F9-03, 9D y 9E siguen abiertas.

## Preparación documental de 9D, 9E y fase 10

Base de auditoría `5f0cab7`, candidato `8fd469f` y versión aceptada
`c94720b`, coincidente con el tag local `v1.0.0`. Verificadas las
referencias GitHub de auditoría y mantenimiento, el alcance funcional
frente al candidato y las huellas de siete originales, cinco retornos y
dos diagnósticos. No se repitieron builds, suites ni recorridos GUI.

El [expediente de cierre](CIERRE_9D_9E_Y_RELEASE_1.0.1.md) consolida
los requisitos 1–9, el registro de incidencias, una sesión Windows,
el inventario de versión y los pasos de publicación. Incluye
[borrador de changelog](CHANGELOG_1.0.1_DRAFT.md) y
[flujo permanente de checkouts](CHECKOUTS.md). F9-03, 9D y 9E siguen
abiertas. Versionado y publicación quedan pendientes de aprobación.

## Cierre definitivo de fase 9

Fecha 2026-12-10. Candidato funcional `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`.
Checkout de revisión `338943b3211aec68a7fdaf0ed46ab21a0c585096`.
Fetch explícito: mantenimiento en `8fd469f`, auditoría en `338943b`,
ancestro común `8fd469f`, 0 commits exclusivos de mantenimiento y 12 de
auditoría antes del cierre. Se retiraron únicamente los diez archivos
`.pyc` sin seguimiento autorizados. R 4.6.2, jmvtools 28.4, jmvcore 28.3.

- **Cotejo SHA-256**. Verificados 2/2 OMV en `9D-windows-recalculados`
  (se leyeron los finales CRLF del manifiesto sin editarlo), 7/7 en
  `9D-entradas-corregidas-r1` y 2/2 en `9D-retorno-final-windows`.
  En `9D-intercambio-corregidos-r1` se verificaron las huellas de
  entradas y artefactos de ambos PASS frente a `RESUMEN.json`, la huella
  del ejecutor y la identidad de la revisión. Los dos retornos son
  idénticos a los entregados a Windows. Se cotejaron las cinco copias
  previas con el inventario de `9D-prueba-aislada-linux-j3FxiE`.
- **Automatizado Linux**. Intercambio 7/7 y superioridad X/Y 7/7 al
  acumular los cinco PASS previos con los dos PASS corregidos. Los
  cinco PENDING del resumen corregido corresponden a casos reutilizados.
  Los FAIL de Integral CA y Filtros/Pesos ES en la tanda original,
  el FAIL binario de 9A y las firmas históricas de 9B se conservan.
- **Manual Windows**. `ACEPTACION_RETORNOS_WINDOWS.txt` registra
  25/25 en cinco OMV y `ACEPTACION_FINAL_WINDOWS.txt` 10/10 en los
  dos restantes. Retorno 7/7, manual 35/35 e intercambio bidireccional
  acumulado 14/14. El mantenedor confirma la recuperación de los ocho
  límites Wilcoxon y la conservación de datos, filtros, pesos y opciones.
  Las actas identifican el candidato, pero carecen de SHA del JMO de
  sesión, valores individuales de los ocho límites y huellas por retorno
  en el acta de los primeros cinco.
- **9E**. `ACEPTACION_9E_WINDOWS.txt` consigna seis revisiones sin
  anomalías nuevas, F9-01, F9-02, F4-08, F4E.4-06, jmvcore y F6-08.
  Registro agregado sin fichas individuales ni capturas adjuntas en
  los cuatro lotes finales. El mantenedor acepta el alcance registrado
  y cierra F9-03, 9D, 9E y fase 9. La ejecución integral del
  automatizador Windows queda diferida y no bloquea 1.0.1.

Se reutilizó evidencia archivada. No se repitieron builds, suites ni
pruebas GUI.

## Fase 10 — Preparación 1.0.1

Cierre 9 publicado por avance rápido en ambas ramas en `6abac21`.
El commit de preparación sincroniza DESCRIPTION, manifiesto jamovi, doce
definiciones de análisis y sus cabeceras R, y añade el bloque a NEWS.
La comparación estática respecto a 8fd469f confirma que el delta de
producto se limita a versiones, fechas y NEWS. El primer intento de
jmvtools::prepare quedó bloqueado por el sandbox. La ejecución aislada
autorizada devolvió 0 y produjo árboles R y jamovi idénticos al candidato.
Se mantienen jms, minApp, dependencias, opciones, IDs y catálogos.
Builds nativos, metadatos de los binarios y reapertura de OMV pendientes.
[Comandos Linux y Windows](RELEASE_1.0.1_VALIDATION.md).

## 2026-12-10 - saRa 1.0.1 final closure

Phase 10 completed. Version 1.0.1 published on GitHub.
Linux and Windows qualification accepted (26/26 manual checks).
jamovi submission confirmed; external review pending.
Audit response sent to Claudia.

See [Phase 10 closure](PHASE_10_CLOSURE.md),
[Release validation](RELEASE_VALIDATION.md) and
[Audit response](../../audit/AUDIT_RESPONSE_1.0.1.md).

The release tag and validated artifacts remain unchanged.

## F1-C.5c — Resolución de comparaciones entre modelos

El 12 de diciembre de 2026 el mantenedor aceptó el PASS focalizado de
F1-C.5b y autorizó F1-C.5c en `feature/regression` sobre
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`. La referencia local,
seguimiento y GitHub coincidieron. Se verificaron el manifiesto de
F1-C.5b y las 349 huellas del checkout. El candidato queda local,
identificado por el manifiesto `SHA256SUMS` del expediente
`F1-C.5c-20261212-4f1983c` de Dropbox.

- **F1C3-01.** Se recuperaron exactamente las 139 mejoras de 0,5 de
  los barridos F1-C.3 y F1-C.4. Frente a F1-C.5b, 45 ajustes con
  diferencia negativa dejan de perder toda la ganancia.
- **F1C4-01.** F1-C.4 publicaba 5,42157287525381 donde la referencia
  era cero a escala `2^52`. F1-C.5b ya bloqueaba ese grupo por
  efectos QR sin certificado. F1-C.5c recupera los cuatro ceros
  analíticos del sondeo independiente con certificado de expansión.
- **F1C4-05.** Para la recta contaminada, se recuperaron
  `g≈2,025e-15`, `b≈−8,1e-15` y `ΔRSS≈−6,075e-15`.
  La corrección relevante de la segunda respuesta da
  `g=1` y `ΔRSS≈0,99999982`. La corrección pequeña del caso
  alineado se comunica dentro de la incertidumbre de g. Las tres
  comparaciones aproximadas quedan fuera de la elegibilidad jerárquica.

Las cinco suites focalizadas dieron 2527/2527 aserciones históricas
en 44 grupos en ambos candidatos. F1-C.5c añade 1457/1457 en 7 grupos,
sin fallos, errores, advertencias ni omisiones. Se actualizaron cinco
expectativas de F1-C.2 y cuatro de F1-C.5a que dependían del tratamiento
antiguo de pérdidas, redondeo o aproximación. El expediente conserva
las versiones y salidas originales y detalla cada cambio. F1-B
conserva código y pruebas.

En R 4.6.2 y BLAS/LAPACK 3.10.0, el sondeo acotado registró mayor
coste de comparación ordinaria con la verificación. Quedan en
seguimiento el rendimiento y la adecuación inferencial de los
márgenes. La cualificación D71, C01–C32, D59 y todos los complementos
pertenece a F1-C.5d. F1-C sigue abierta.
[Contrato](1.1.0/F1C_OLS_CONTRACT_1.1.0.md#9-comparación-efectiva-d65d70)

## F1-C.5d — Revalidación estadística exhaustiva

El mantenedor aceptó F1-C.5c y autorizó F1-C.5d en
`feature/regression` sobre `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
Se cotejaron 350 huellas del candidato y seis manifiestos de entrada.
El expediente `F1-C.5d-20261212-4f1983c` conserva la copia exacta, el
arnés y las matrices originales y nuevas. Solo se actualiza documentación.

**Veredicto FAIL.** Bajo el arnés histórico F1-C.3 se reproducen
2105/2142 PASS. D71 explica el antiguo desacuerdo en `corte-3`.
La bisectriz y las rectas QR verifican sus referencias independientes
con 186/186 controles. Las dos comparaciones E1 del ajuste consigo
mismo pasan por identidad con sus diagnósticos de pérdida conservados.
Tras estas tres adjudicaciones, quedan 2108/2142 PASS. F1-C.3 conserva
su veredicto y 2140/2142 PASS originales.

C01–C32 dan 29/32 escenarios aprobados y 1668/1702 aserciones.
En C17, C18 y C28 los residuos, RSS y sigma² de ajustes perfectos
ordinarios quedan ausentes pese a sus referencias exactas. En C28
también falta el cero incremental, incluso en el complemento con
varianza positiva. Seis consultas estimables de valor cero cerca del
corte quedan sin evaluación puntual. La traza de candidatos sitúa
estas pérdidas de disponibilidad a partir de F1-C.5a.

D59 pasa 96/96 y 66/66. Los complementos y adiciones pasan 260/260
tras adjudicación y la adenda 18/18. Las correcciones de la auditoría
conservan sus resultados en los controles de los hallazgos. Pasan
226/226 comparaciones de recintos y disponibilidad sobre referencias
independientes. Las seis suites focalizadas pasan 3984/3984 en 51
grupos, sin fallos, errores, advertencias ni omisiones. Las dos
corridas completas coinciden byte a byte en 50 archivos deterministas.

Los tiempos ordinarios quedan en el expediente como medición
descriptiva. Sigue pendiente la calificación inferencial de los
márgenes y la cualificación nativa en jamovi. Se recomienda adjudicar
las pérdidas ordinarias y repetir F1-C.5d antes de autorizar F1-C.5e.
F1-C sigue abierta.

## F1-C.5d-R — Certificación de ceros en diseños ordinarios

El 12 de diciembre de 2026 el mantenedor autorizó la recuperación
focalizada sobre `feature/regression` en
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`. La partida coincide con
las huellas de F1-C.5d y sus cinco actualizaciones documentales.

La ruta alternativa verifica una proyección sobre las columnas
originales retenidas por QR. Acepta coeficientes propuestos solo si
el residuo reconstruido exactamente en expansión es ortogonal a
todas las columnas retenidas. Las cantidades nulas reciben su
certificado individual. En rango completo el certificado permite
evaluar funciones en expansión. Con inclusión exacta, la comparación
certifica incremento cero cuando el ajuste completo usa únicamente
columnas compartidas con el reducido. Se conservan las tolerancias,
los estados de pérdidas y la inelegibilidad aproximada.

**PASS focalizado.** C17, C18 y C28 recuperan 34/34 aserciones con
los criterios anteriores. Las seis consultas nulas D71 vuelven a
estar disponibles. El complemento C28 acredita RSS 84, sigma² 16,8
e incremento nulo con residuo positivo. Pasaron 3984/3984 aserciones
históricas en 51 grupos, 331/331 nuevas en seis grupos, 420/420 del
subconjunto de aceptación y 226/226 controles de recintos, con sus
oráculos anteriores. Los 139 incrementos de 0,5, los cuatro ceros de
la auditoría y los controles de pérdidas y representabilidad se
mantuvieron. F1-B conserva código y pruebas.

El expediente `F1-C.5d-R-20261212-4f1983c` contiene las
predeclaraciones, el candidato, las huellas, la matriz antes/después,
los registros focalizados y el sondeo descriptivo de coste por ruta.
Quedan en seguimiento el coste de la ruta alternativa y la adecuación
para usos inferenciales. Se recomienda autorizar F1-C.5d-RV para la
revalidación exhaustiva separada. F1-C sigue abierta.

## F1-C.5d-RV — Aceptación exhaustiva del candidato corregido

**12 de diciembre de 2026 · PASS estadístico.** El mantenedor aceptó
F1-C.5d-R y autorizó exclusivamente la revalidación. En
`feature/regression`, HEAD, seguimiento y remoto coincidieron en
`4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`. El manifiesto de los 351
archivos de entrada tiene SHA-256
`fd7aac665822f8e743ca4eb1c8cd80102ac941c3bfbb9834d4dc47f705f90074`.
La copia incorpora el traspaso documental de F1-C.5d-R. Se verificaron
los cuatro expedientes y la identidad de las entradas antes y después
de las corridas. F1-C.3, F1-C.4 y F1-C.5d conservan su FAIL.

| Bloque | Criterio histórico repetido | Contrato ratificado |
|---|---:|---:|
| C01–C32, 32/32 escenarios | 1702/1702 | 1702/1702 |
| D59 escalado y estimabilidad | 96/96 y 66/66 | 96/96 y 66/66 |
| Complementos, revisiones y adenda | 275/278 | 278/278 |
| Total | 2139/2142 | 2142/2142 |

Las tres adjudicaciones siguen la predeclaración de F1-C.5d. D71
verifica la bisectriz y los proyectores propios con 1164/1164 controles
de rectas y 198/198 de C11. En E1 las dos comparaciones por identidad
certifican cero y conservan la pérdida en la posición 3. Se recuperan
12/12 resultados en C17, 8/8 en C18, 14/14 en C28 y 6/6 consultas D71.
Los 33 controles de ajustes perfectos y su variante positiva pasan.

Los 39 controles de hallazgos, los 226 controles independientes de
recintos, las 139 ganancias exactas de 0,5 y los cuatro ceros pasan.
Se recuperan A1, A2 y el contraste −2^996. Las tres aproximadas
admitidas siguen sin elegibilidad jerárquica y tres exceden D65.
La pendiente 2⁻⁴⁶ del test de resolución permanece sin valor puntual
por precisión insuficiente. La ganancia 10 × 2⁻⁹² sí se recupera.

En R 4.6.2, testthat 3.3.2 y pkgload 1.5.3, cada corrida pasó
157 + 373 + 132 + 1613 + 252 + 1457 + 331 = 4315 aserciones
en 57 grupos, sin fallos, errores, advertencias ni omisiones. Los
55 archivos deterministas coincidieron byte a byte. El expediente
`F1-C.5d-RV-20261212-4f1983c` de Dropbox conserva las matrices,
los registros y la reproducción. Se recomienda autorizar F1-C.5e
tras revisar RV para auditar los márgenes y la transferencia a F3–F5.
F1-C sigue abierta.

## F2-A1.5 · Cierre tecnológico ratificado (2026-12-14)

Base productiva: `feature/regression` en `cad18253b6a90b21b27cfc1c8418786bf93cf94f`.
Candidato aislado saraF2A1 0.0.2, JMO SHA-256 `0fc88700210fc1c04f13f5642fdf97e122db645faa3395948e08f19448efa068`.
Auditoría F2-A1.4-AUD: aceptación focal PASS y 17/18 escenarios; P15
completada mediante borrado físico acreditado. Cierre y ratificación:
18/18 PASS dentro del alcance estructural Linux, B-05 resuelta.
A-02 sigue abierta (alta); D-01/D-02/D-04/E-01/E-02 se transfieren.
F2-B.1 requiere autorización propia. No se modifica código del módulo.
[Cierre y trazabilidad](1.1.0/PHASE_F2A1_CLOSURE_1.1.0.md).

## F2-B.1-B · Núcleo estructural en R

**15 de diciembre de 2026 · PASS focal.** El mantenedor ratificó R1–R6
y autorizó exclusivamente el primer incremento estructural. Base limpia
`feature/regression` en `f9e8a710412991ca2307e3b1e048160ad9d78b42`,
idéntica a seguimiento y referencia viva al comenzar. Los manifiestos
de F2-B.1-A verificados en ambas copias tienen SHA-256
`e1a9f278f6abe3a78d7f7b7d61cd045c4e3e40250e30c31e1db76b958699a8d4`.

Candidato en el árbol local. [Esquema y validador](../../R/regression-spec.R),
[códec y observaciones sintéticas](../../R/regression-spec-wire.R) y
[pruebas](../../tests/testthat/test-regression-spec.R). El esquema conserva
IDs locales, enlaces declarados, historial, procedencias, bloques vacíos y
solicitudes independientes. La acreditación sintética se liga a la captura
y queda fuera del sobre. F1-B/F1-C conservan los archivos de sus cierres.

| Control | Aserciones por corrida | Grupos | Tiempo real |
|---|---:|---:|---|
| Núcleo y round-trip | 202 | 8 | 3,02 y 3,03 s |
| Diez suites permanentes F1-B/F1-C | 6427 | 71 | 14,44 y 14,87 s |

R 4.6.2, testthat 3.3.2, pkgload 1.5.3 y jmvcore 28.3. Cero fallos,
errores, advertencias y omisiones por corrida. Coincidieron los recuentos
por grupo, las versiones registradas y los bytes del sobre de referencia.
SHA-256 del sobre
`5cded65c779f9d3f777926235bebef71bc2cbfcb08e2c18c4fdac9e8bb38fd23`.
SHA-256 del manifiesto de entradas
`480fe76991facf88c78b9ef9229639ae15181bf147182b1537028b9b461ccee1`.
El expediente externo `F2-B.1-B-20261215` contiene diff completo,
inventario, resultados reproducibles, cobertura parcial y traspaso.

Quedan pendientes el transporte efectivo de opciones, la persistencia
OMV, la confirmación protegida, A-02, D-01, D-02 en runtime productivo,
la aceptación completa de F2-B y la integración F6/F8. F2-A1.5 conserva
sus 18/18 PASS experimentales. El siguiente incremento requiere
autorización específica.

## F2-B.1 — Consolidación R RC2 (2026-12-15)

Commit local:
`0ca6d6135c0bca79a846196edda4a1325e4b3b57`.

PASS técnico del componente R integrado.

- 8233 aserciones permanentes en 184 grupos.
- Tres campañas completas: 24699 PASS.
- Cero fallos, errores, advertencias y omisiones.
- 28 archivos incorporados.
- Sin dependencias adicionales.
- Sin modificación del motor estadístico anterior.

Ratificadas las seis decisiones arquitectónicas
revisadas de F2-B.1-D.

Autorizadas F2-B.2 y F2-B.3 en R puro.

La cualificación nativa permanece pendiente.

[Cierre R y contrato revisado](1.1.0/PHASE_F2B1_R_CLOSURE_1.1.0.md).


### F1-C-R03-B — Aceptación independiente

PASS-R/Linux, 17 de diciembre de 2026.
Suite candidato: 11.704/11.704; grupos históricos: 699/699;
R03: 487/487; R02: 169/169.
Certificados racionales: 81/81.
Recuperaciones naturales T50: 79/79.
Sin regresiones ni recuperaciones naturales inesperadas.
R03-C y cualificación nativa pendientes.


### F1-C-R03-C.1 — Aceptación independiente

PASS-R/Linux, 17 de diciembre de 2026.
Suite candidato: 11.789/11.789.
Grupos históricos: 704/704.
Nuevos controles C.1: 85/85.
T50: 57/57 residuos certificados.
Once candidatos de recuperación A0.
Núcleo aislado, sin cambios productivos en los ajustes.
C.2 y C.3 pendientes.


### F1-C-R03-C.2 — Aceptación independiente

PASS-R/Linux, 17 de diciembre de 2026.
Suite candidato: 11.925/11.925.
Grupos históricos: 709/709.
Nuevos controles C.2: 136/136.
Compatibilidad C.1: 39/39.
Artefactos numéricos: 9/9 idénticos.
Intervalos de energía y varianza: 26.
T50-A0: RSS y sigma² certificados como candidatos.
Núcleos aislados y resultados productivos intactos.
C.3 pendiente.
