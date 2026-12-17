# Validación de saRa 1.1.0

## Actualización vigente · 17 de diciembre de 2026

### Aceptación técnica F2

- T01–T56: 56/56 PASS-R.
- Controles contractuales: 4915/4915.
- Auditoría independiente: 24083/24083.
- Pruebas permanentes: 12452/12452.
- Archivos permanentes: 52/52.
- Ratificación final F2-F.7: 86/86.

La aceptación corresponde al núcleo R en Linux.
No equivale a aceptación nativa de jamovi.

### Obligaciones externas específicas

| Escenarios | Estado |
|---|---|
| T01–T05 | PENDING-JMV-D18 |
| T38 | DEFERRED-NATIVE-F6-F8 |
| T39/T54 | DEFERRED-NATIVE-OUTPUT |
| T45 | BLOCKED-JMV-D120 |

Se conservan A6, A-02, D-01/D-02/D-04,
D117, E-01/E-02 y las restantes obligaciones
de cualificación nativa y multiplataforma.

D125 cuenta con mediciones efectivas del pipeline
R, pero sus estimaciones y límites productivos
continúan siendo provisionales.

[Registro T01–T56](TRACEABILITY_T01_T56.tsv) ·
[Baterías F2-F](AUDIT_BATTERIES.tsv) ·
[Acta de auditoría](PHASE_F2F_AUDIT_RATIFICATION_1.1.0.md)

## Actualización histórica · 15 de diciembre de 2026

Aceptación R RC2: 8233/8233. Debe distinguirse de la aceptación nativa pendiente y de la matriz T01-T56.

Véase el [cierre R de F2-B.1 y contrato revisado](PHASE_F2B1_R_CLOSURE_1.1.0.md).

Las decisiones tecnológicas revisadas allí documentadas
prevalecen sobre las formulaciones anteriores incompatibles.
Se conservan los requisitos metodológicos y las obligaciones
de aceptación no modificados expresamente.

Las secciones siguientes conservan la trazabilidad del
diseño anterior y deben interpretarse conforme a esta
actualización.

Pruebas planificadas para F1–F9. F0-E se limita a verificar documentación. Usar versiones registradas de R, paquetes, jamovi, Flatpak y JMO, sin inferir equivalencias entre sus números. Aplicar el [protocolo temporal e híbrido](../VALIDATION.md) y guardar evidencia en Dropbox fuera del checkout. Mantener SHA, huellas, escenarios, versiones y logs por unidad, con reanudación tras verificar checkpoints. Codex ejecuta pruebas focalizadas autorizadas; el mantenedor ejecuta las tandas amplias y realiza la aceptación manual.

## Prueba nativa F1-A

El prototipo Linux superó los seis casos automatizados y los seis manuales.
El [cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md) registra el alcance e identifica
F1A-01 y F1A-02 para seguimiento obligatorio en F6 y F8. En el candidato, comprobar el
sello y las columnas al alternar W con confianza fija, y revisar el editor
reabierto antes de F9.

| Caso sintético | Acción y resultado esperado |
|---|---|
| A1 · Constructor | En dos o más bloques, añadir X, X² y una transformación adicional de X; incluir una interacción de un término transformado con factor y cambiar referencia. Reordenar y editar bloques. Verificar opciones, identidad de términos, fórmula y referencia tras reapertura. |
| A2 · Casos nuevos | Introducir dos perfiles con valores distintos y editar uno. Verificar que se mantienen tipos, valores e identidad al guardar y reabrir el OMV y que el recálculo refleja la edición. |
| A3 · Mapeo Output | Usar filas identificables con filtro activo, predictores perdidos, respuesta ausente y etiquetas duplicadas o ausentes. Guardar predicción y cuatro límites mediante Output. Cotejar cada fila con un oráculo explícito. Filas activas predecibles con respuesta ausente reciben predicción; filas filtradas o no predecibles permanecen vacías en la salida. |
| A4 · Invalidación | Cambiar filtro, referencia, bloque y nivel de confianza. Desactivar y reactivar las salidas. Comprobar regeneración, ausencia de valores obsoletos y duplicados y correspondencia con filas originales. |
| A5 · Persistencia e independencia | Reabrir en perfil aislado y distinguir restauración visual de recálculo. Comparar opciones, tablas y columnas. Ejecutar jmv::linReg en el mismo documento y cotejar controles y resultados con el precedente sin prototipo. |
| A6 · Pesos activos | Ejecutar el [contraste de filas y OLS con pesos activos](#pesos-activos-y-correspondencia-de-filas) con `weightsSupport: 'none'`. Caso obligatorio en F1-A, F6 y F8. |

Registrar PASS, FAIL o PENDING por caso con evidencia; la disponibilidad de un método público o la lectura de un manifiesto no acredita un caso GUI. Los fallos de editor, guardado o reapertura deben quedar resueltos mediante una representación pública o remitidos al mantenedor con una alternativa documentada.

### Pesos activos y correspondencia de filas

En jamovi, usar datos sintéticos con identificadores de fila inequívocos, filtro activo, predictores perdidos o no finitos y alguna respuesta ausente. Con el prototipo declarado como `weightsSupport: 'none'`, ejecutar primero con pesos desactivados y después con pesos enteros positivos no uniformes, incluidos valores mayores que uno. Elegir pesos y datos que permitan detectar un cambio del ajuste por replicación o ponderación.

1. Registrar el comportamiento observado de `weightsSupport: 'none'` al activar los pesos, incluidos avisos o restricciones de jamovi. Contar e identificar las filas en la entrada del análisis antes de las exclusiones propias. Cotejarlas con las filas activas del fixture y verificar una sola entrega por fila original y la ausencia de filas filtradas.
2. Cotejar las exclusiones del ajuste con una máscara independiente y los coeficientes y ajustados con un OLS sin pesos sobre esas mismas filas. Activar los pesos debe preservar las filas utilizadas y el estimando. Registrar cualquier cambio, aunque el entorno carezca de aviso.
3. Cotejar los resultados por fila y las columnas Output con el oráculo de A3. Las filas filtradas o no predecibles quedan vacías. Las filas activas predecibles con respuesta ausente reciben predicción. Verificar que la alineación con las filas originales se conserva al activar y desactivar los pesos.

Si el entorno nativo impide completar el caso o garantizar el contrato, registrar el bloqueo, la evidencia y las alternativas con APIs públicas. Elevar la decisión al mantenedor antes de implementar una solución. La regresión ponderada queda fuera del alcance.

## Aceptación productiva de F1-B

Conectar B01–B24 del expediente mediante un adaptador de prueba independiente.
Contrastar los IDs esperados en orden, máscaras, recuentos, motivos múltiples,
precedencia del resumen excluyente, niveles declarados y observados, mapeo
por ID con centinelas, orden auxiliar, empates, inmutabilidad y repetibilidad.
B23 exige mapa original explícito. Cubrir también entradas malformadas,
universo original desconocido, posiciones de runtime filtradas, IDs ausentes
o duplicados, longitudes erróneas y predictores requeridos ausentes. Distinguir
ausencia de observaciones de error de contrato. B14 comprueba la preparación
sin ponderar en R. La validación nativa del mapeo, Output y pesos se realiza en
F6/F8. [Contrato de muestra](ARCHITECTURE_1.1.0.md#contrato-f1-b).

### Resultado de F1-B.2

Base `ad4824ddd381c469352d5c66457298685433ed85`, con las huellas de
F1-B.1 verificadas. R 4.6.2, pkgload 1.5.3 y testthat 3.3.2, edición 3.
Cada escenario del expediente se ejecutó por separado. Un oráculo
construido a partir de anotaciones literales de IDs, motivos y orden
cotejó también los IDs esperados del fixture original. El adaptador solo
trasladó entradas a las funciones de preparación y expansión.

Todos los casos cotejan IDs exactos de ajuste y candidatos en orden
runtime, las siete máscaras, recuentos, mapa, niveles, motivos,
clasificación D61, datos tipados, centinelas, repetibilidad e inmutabilidad.
La evidencia individual del expediente es `Bnn.R.txt`, con las
comparaciones esperadas y observadas, y `matrix.tsv`, con el dictamen.

| Caso | Resultado | Aserciones | Rasgo del fixture |
|---|---|---:|---|
| B01 | PASS | 18 | Datos completos |
| B02 | PASS | 18 | Respuesta ausente |
| B03 | PASS | 18 | Covariable ausente |
| B04 | PASS | 18 | Factor ausente |
| B05 | PASS | 18 | Infinitos y NaN |
| B06 | PASS | 18 | Máscara activa |
| B07 | PASS | 18 | Etiquetas repetidas y ausentes |
| B08 | PASS | 18 | Unión requerida en varios bloques |
| B09 | PASS | 18 | Columna no requerida enteramente ausente |
| B10 | PASS | 18 | Nivel de candidato ausente del ajuste |
| B11 | PASS | 18 | Ajuste vacío con candidatos |
| B12 | PASS | 18 | Una fila analítica |
| B13 | PASS | 18 | Empate por posición original y orden auxiliar ausente |
| B14 | PASS | 19 | Columna de pesos presente o retirada en R puro |
| B15 | PASS | 19 | Centinelas literales y expansión por ID |
| B16 | PASS | 18 | Predicción potencial sin respuesta |
| B17 | PASS | 18 | Inmutabilidad |
| B18 | PASS | 18 | Repetibilidad |
| B19 | PASS | 18 | Nombres requeridos repetidos |
| B20 | PASS | 18 | Predictor requerido por dependencia automática |
| B21 | PASS | 18 | Fixture original sobre datos base |
| B22 | PASS | 18 | Tres motivos en un ID y precedencia D61 |
| B23 | PASS | 18 | Runtime permutado y universo explícito |
| B24 | PASS | 18 | Factor con un único nivel observado |

El B21 original usa datos base aunque la nota indica que comparte los
datos de B20. Se preservó y pasó con sus expectativas literales. La
variante `B21-corregido.R` reutiliza esos datos, con `z` ausente en
109 y fuera de los predictores requeridos. El oráculo independiente
espera recuperar 109 en ajuste y candidatos, junto a los otros cinco IDs.
Pasó 19 aserciones. C01 añadió 12 aserciones para filas omitidas o filtradas,
huecos, precedencia simultánea y universo desconocido. C02 añadió 5
aserciones para rechazos estructurados, selección incompleta y runtime
vacío. D61 reserva la categoría de transformaciones para F2.

Pasaron 434 aserciones de B01–B24, 36 complementarias y 138 focalizadas
de F1-B.1, con cero fallos, errores, advertencias u omisiones. B14
verifica invariancia a la columna de pesos en R puro. El mapeo nativo,
Output y el comportamiento con pesos activos en jamovi siguen en F6/F8.
[Evidencia y reproducción](../REPORT.md#f1-b2--aceptación-exhaustiva-en-r)

### Resultado de F1-B.4

El candidato auditado reprodujo A01–A03. Tras corregir MED-01 y MED-02,
A01–A09 pasó 9/9. Las pruebas focalizadas pasaron 157 aserciones
en 9 grupos, incluidas las 138 históricas. Se repitieron B01–B24
(24/24 y 434 aserciones), B21 corregido y los complementos
(3/3 y 36 aserciones). Testthat sumó 627 PASS, sin fallos, errores,
advertencias ni omisiones. Los 27 archivos de comparaciones de F1-B.2
coincidieron byte a byte. Los oráculos y la discrepancia de B21 se
conservaron en el expediente.

La cualificación del adaptador en F6/F8 mantiene INFO-01, la procedencia,
completitud y alineación del mapa original, y el seguimiento obligatorio
de F1A-01 y F1A-02. El mapeo nativo, Output y los pesos de jamovi siguen
pendientes. [Informe](../REPORT.md#f1-b4--corrección-y-aceptación-en-r)

### Aceptación y cierre F1-B.5

El mantenedor aceptó el PASS técnico en R puro de F1-B.4. Las huellas
del código y las pruebas coincidieron con el expediente aceptado, por
lo que se reutilizó su evidencia. F1-B.5 consolidó el cierre en
`feature/regression`. [Cierre, contrato y trazabilidad](PHASE_F1B_CLOSURE_1.1.0.md)

## Aceptación productiva de F1-C

La [matriz F1-C.0](F1C_ACCEPTANCE_1.1.0.md) especifica las aserciones
de C01–C32 y D59, la construcción del oráculo SVD independiente y
la adjudicación de discrepancias. Su sondeo focalizado es evidencia
de diseño. F1-C.1 verifica el ajuste, los degenerados y la geometría
básica. F1-C.2 aporta pruebas focalizadas de evaluación, espacios efectivos,
comparación geométrica y pérdidas representacionales. La aceptación
amplia se ejecutó en F1-C.3 por duplicado con arnés externo y oráculo
SVD normalizado independiente. Los resultados deterministas coinciden
byte a byte. F1-C.3 obtuvo FAIL y dejó la aceptación abierta en ese lote.
[Resultados y discrepancias](../REPORT.md#f1-c3--aceptación-estadística-del-motor-ols)

F1-C.5a valida de forma focalizada D72 y D74 sobre el ajuste. Los oráculos
analíticos se fijan en `PRESUPUESTOS.md` del expediente F1-C.5a. La
deficiencia de rango se comprueba manteniendo los pivotes D62. Distinguir
una recuperación analítica de la protección por `precision_insufficient`.
Las tres suites históricas se ejecutan sin modificaciones. La nueva
adjudicación QR–SVD, C01–C32 y D59 se reservan para F1-C.5d.
[Protocolo focalizado y resultados](../REPORT.md#f1-c5a--resolución-numérica-por-componente)

F1-C.5b contrasta productos compensados, propagación por componente y
esquema de ajustes mediante referencias predeclaradas. Repite las 2275
aserciones previas y añade 252 focalizadas. F1-C.5e auditará si los
márgenes de resolución local bastan para usos específicos de F3–F5.
[Resultados de F1-C.5b](../REPORT.md#f1-c5b--productos-y-estados-numéricos)

F1-C.5c reproduce 128 casos E2 de F1-C.3 y 11 de F1-C.4, los ceros
espurios y las rectas inclinadas sobre F1-C.4, F1-C.5b y F1-C.5c.
El expediente preserva los presupuestos previos y referencias
racionales, documenta las expectativas actualizadas y registra las
2527 aserciones históricas, las 1457 nuevas y el sondeo ordinario.
[Resultados de F1-C.5c](../REPORT.md#f1-c5c--resolución-de-comparaciones-entre-modelos)

F1-C.5d conserva el FAIL de F1-C.3 y repite sus 2142 aserciones,
incluida la adenda. La aceptación actual obtiene 2108/2142 tras
adjudicar D71 y los dos estados antiguos de E1. D59 pasa 96/96 y 66/66.
Las 3984 aserciones focalizadas y 226 controles independientes de
recintos pasan. Los fallos de disponibilidad de C17, C18, C28 y
consultas nulas del nuevo barrido impiden la aceptación estadística.
Las dos corridas y la copia exacta se conservan en el expediente de
Dropbox. [Informe](../REPORT.md#f1-c5d--revalidación-estadística-exhaustiva)

F1-C.5d-R repite C17, C18, C28, el complemento con residuo positivo,
las seis consultas D71 y los controles focalizados de hallazgos y
recintos. Pasan 420/420 del subconjunto y 226/226 recintos, junto con
3984/3984 aserciones históricas y 331/331 nuevas. La siguiente
cualificación exhaustiva se tramita como F1-C.5d-RV.
[Informe](../REPORT.md#f1-c5d-r--certificación-de-ceros-en-diseños-ordinarios)

En F1-C.5d-RV las dos ejecuciones completas dan 1702/1702 en C01–C32,
96/96 y 66/66 en D59, y 275/278 en los controles restantes bajo el
criterio histórico. Las tres adjudicaciones predeclaradas elevan este
último resultado a 278/278. D71 verifica 1164/1164 controles de rectas
y 198/198 de C11. Pasan 226/226 controles de recintos y 4315/4315
aserciones permanentes en 57 grupos, con cero fallos, errores, avisos
y omisiones. Los 55 archivos de cada corrida coinciden byte a byte.
[Informe](../REPORT.md#f1-c5d-rv--aceptación-exhaustiva-del-candidato-corregido)

En F1-C.5f-A se conserva el oráculo de F1-C.5e y se cotejan por clave
los 991 predicados originales. Las ocho cotas QR que el oráculo deja
de emitir tras recuperar el ajuste se verifican antes de la reconstrucción.
Las dos nuevas cotas de gamma se registran aparte. La confirmación
dirigida comprueba por separado la referencia racional para el diseño
original y para B. `test-regression-projection-certificates.R` añade
1143 aserciones. La selección de RV incluye C17, C18, C28, los 40
resultados recuperados, D71, hallazgos y recintos. El candidato B se revalidó posteriormente en F1-C.5f-RV.
[Informe](../REPORT.md#f1-c5f-a--certificación-de-proyecciones-y-ceros-ordinarios)

En F1-C.5f-B se repiten los controles de A. La suite
`test-regression-representation.R` añade 631 aserciones de energía,
normalización subnormal y estructura QR. El oráculo externo comprueba
149 casos adicionales con fracciones sobre entradas binarias. Los
empates se resuelven al par y se exigen clasificaciones independientes
de RSS y de su cociente por df. El radio de amplitud se comprueba antes
de materializar la energía. Los nueve fallos de A deben pasar sin perder
ninguna clave ni habilitar inferencia con cantidades ausentes.
[Informe](../REPORT.md#f1-c5f-b--representación-residual-respuestas-subnormales-y-qr)

### Pruebas permanentes de F1-C

El mantenedor ratificó los PASS de 5h, 5h-RV y 5i y aceptó INFO-01.
La tabla registra una corrida de 5h-RV. La segunda coincide por grupo
y archivo. Las diez suites de `tests/testthat/` se ejecutaron sin fallos,
errores, advertencias ni omisiones. La de diseño procede de F1-B.

| Archivo | Grupos | Aciertos |
|---|---:|---:|
| `test-regression-design.R` | 9 | 157 |
| `test-regression-ols.R` | 8 | 373 |
| `test-regression-estimability.R` | 10 | 132 |
| `test-regression-resolution.R` | 9 | 1613 |
| `test-regression-product-resolution.R` | 8 | 252 |
| `test-regression-comparison-resolution.R` | 7 | 1457 |
| `test-regression-zero-certification.R` | 6 | 331 |
| `test-regression-projection-certificates.R` | 5 | 1143 |
| `test-regression-representation.R` | 4 | 631 |
| `test-regression-comparison-cells.R` | 5 | 338 |
| **Total por corrida** | **71** | **6427** |

La [aceptación final](F1C_ACCEPTANCE_1.1.0.md#aceptación-final-de-f1-c6)
distingue las 2142 posiciones de las expectativas permanentes. El control
independiente 5i verificó 73 comparaciones, 219 recintos, 120 fracciones,
95 evaluaciones de 59 sondas, el bloqueo de 34 aproximadas y 23 rechazos
deliberados. F1-C.6 verificó identidad y consistencia documental. Los
expedientes externos conservan logs, referencias, capturas y manifiestos.

### Regresión y cualificación posteriores

Repetir C01–C32 con oráculo SVD normalizado independiente y los experimentos
D59 como regresiones. Contrastar rango, ajuste, residuos, RSS, grados de
libertad, estimabilidad de contrastes y perfiles, e identificabilidad.
Incluir n = 0, p = 0, n ≤ r, columnas nulas, respuesta constante, ajuste
perfecto, extremos, permutación, reescalado y parametrizaciones equivalentes.
Exigir invariancia lejos del umbral y documentar discrepancias próximas al
umbral, con casos explícitos de desacuerdo QR/SVD. Verificar covarianza clásica
y el contrato de transformación para HC0–HC4 de F3. Verificar anidamiento,
misma respuesta e IDs y estados degenerados al comparar bloques. Mantener
separados el intervalo robusto de la media y el individual clásico en F5.
[Política D51–D60](ARCHITECTURE_1.1.0.md#política-numérica-de-f1-c).

## Referencias de F2-A0

El [cierre de preparación](PHASE_F2A0_CLOSURE_1.1.0.md) documenta el
FAIL de v1 en T06 y las huellas vigentes. La
[matriz T01–T56](../../../audit/f2-a0/MATRIZ_T01_T56.tsv) separa
referencia predeclarada y cotejo productivo obligatorio. Los oráculos
originales v2 y de la adenda verifican 27/27 y 15/15 referencias
parciales, 42/42 en conjunto. Cobertura preliminar del 75 % (42/56).
Faltan referencias específicas para T14, T21–T29, T38–T40 y T45.

Desde la raíz del checkout, en Bash con R 4.6.2, reproducir solo las
referencias en una carpeta temporal nueva. Cada ejecución deja su registro
y RDS fuera del repositorio. Comprobar las huellas contra el cierre.

```bash
(
  set -eu
  base="$PWD/audit/f2-a0"
  TMPDIR="$(mktemp -d)"
  export TMPDIR
  cd "$TMPDIR"
  pwd
  for i in 1 2; do
    Rscript --vanilla "$base/oraculos_F2_v2.R" "v2_$i.rds" > "v2_$i.log" 2>&1
    Rscript --vanilla "$base/oraculos_adenda.R" "adenda_$i.rds" > "adenda_$i.log" 2>&1
    test "$(grep -c '^T[0-9][0-9]: PASS' "v2_$i.log")" -eq 27
    test "$(grep -c '^T[0-9][0-9]: PASS' "adenda_$i.log")" -eq 15
  done
  cmp v2_1.rds v2_2.rds
  cmp adenda_1.rds adenda_2.rds
  sha256sum *.rds
)
```

El generador de T47 suprime el aviso esperado de `bs` fuera de fronteras
para obtener valores. El cotejo productivo debe verificar las advertencias
por rango y frontera. T56 solo calcula tamaños en la referencia. Queda
por probar el bloqueo previo a la expansión con presupuesto inyectado
y el desbordamiento de conteos. La repetición de oráculos no cubre T40.

### Aceptación futura de F2

Completar las referencias pendientes antes de implementar cada comportamiento.
Congelar entorno, entradas y expectativas. Documentar la adjudicación de
cualquier cambio. Usar un adaptador independiente, contrastar las cuatro
columnas de la matriz por ID y registrar estados y motivos. Aplicar D18 a
funcionalidades equivalentes. T45 exige cualificar simple coding con
`jmv::linReg` antes de habilitarlo. Conservar dos ejecuciones deterministas,
huellas y controles de no regresión F1-B/F1-C.

F2-A1.5 quedó ratificada el 14 de diciembre de 2026 con P01–P18 (18/18
PASS) en el piloto estructural Linux. P15 acredita borrado físico y
rechazo nativo, no la resolución de A-02 ante homónimos. Las 54/56
referencias preparatorias no equivalen a aceptación T01–T56; T38/T45
requieren completar sus referencias. Véase [cierre F2-A1](PHASE_F2A1_CLOSURE_1.1.0.md).
Para la cualificación integrada posterior en F6/F8, el mantenedor
comprobará en jamovi, entre otros, estos recorridos.

- Editar y reordenar bloques y reabrir el OMV. Verificar la expansión
  previsualizada, los IDs, las referencias y las transformaciones (T25, T38).
- Cambiar datos, filtros, grado y referencia. Comprobar reconstrucción,
  avisos EN/ES/CA e invalidación de Output sin columnas obsoletas (T39).
- Seleccionar modelos con predictores distintos y repetir A6 con pesos.
  Verificar muestra común, candidatos específicos, orden y exclusión de
  filtradas, sin ponderación ni replicación (T53–T54).

## Evidencia experimental del 11 de diciembre de 2026

Fuente externa `saRa_expediente_20261211/EVIDENCIAS_Y_CRITERIOS.md`, con
contratos, fixtures, scripts y CSV. Se verificaron los 15 archivos declarados
en `SHA256SUMS`, cuyo SHA-256 es
`4ccf63151526d6db4f2815305a884b4ded3223cc697010f15cab923172e208ee`.
F1-B.0 revisó archivos y resultados existentes. Las pruebas sobre componentes
productivos quedan pendientes de sus respectivos lotes.

- **F1-B.** Dos ejecuciones locales comunicadas generaron los mismos 24
  juegos de datos. Los recuentos impresos son expectativas literales, sin
  contraste ejecutado con una implementación productiva.
- **F1-C.** El registro histórico conserva v1 16/32 PASS y v2 32/32 PASS.
  v2 excluyó la función ejecutable de la comparación de serialización. El
  patrón es compatible con cambios internos por JIT y la causa queda abierta.
  Hubo 27 comparaciones QR/SVD obligatorias. C13 y cuatro casos de política
  quedaron excluidos de esa comparación. C11, C12, C29 y C30 registraron
  SKIP de rango y ajuste QR. C29 obtuvo rangos SVD/QR 1/3 y diferencia
  máxima de ajustados 5,38245460032. Algunos checks de detalle carecen de
  una función específica. v2 conserva SVD sin normalizar y un piso absoluto
  en estimabilidad, que se deberán actualizar según D51–D60.
- **Escalado.** Exponentes 0, 3, 6, 9, 12 y 15. QR con y sin normalización
  y SVD normalizada conservaron rango 3, gl 5 y RSS 3,525. Máximos errores
  de QR y SVD normalizada de 2,66 × 10⁻¹⁵ y 6,44 × 10⁻¹⁵. Con exponentes
  6–15, SVD sin normalizar obtuvo rango 1, gl 7, RSS 16,25 y error 2,225.
  Este fixture es distinto de C29.
- **Estimabilidad.** En los mismos exponentes, 66/66 aserciones. Rango 2,
  gl 6, RSS 13,8214285714 y predicción compatible 5,82142857143. Máximos
  errores de ajustados y predicción de 1,78 × 10⁻¹⁵ y 3,55 × 10⁻¹⁵.
  El contraste combinado fue estimable. Los coeficientes individuales y
  el perfil incompatible quedaron fuera del espacio estimable.

## Matriz de pruebas focalizadas

| Fase | Casos y referencias |
|---|---|
| F1–F2 | OLS simple y múltiple frente a lm, máscara independiente para filas, QR y rango. Alias y reducción de rango, intercepto opcional y degeneración. Factores ordinales, referencias, jerarquía, interacciones superiores, polinomios, splines y acumulación. model.matrix, poly, ns y bs sobre una muestra ya fijada. |
| F3 | summary.lm, confint, anova, AIC/BIC y modelos reducidos explícitos. Contrastes, contribuciones, reglas de estandarización y convenio sin intercepto. HC0–HC4 frente a sandwich y cálculo directo. |
| F4 | stats, nortest, lmtest y car cuando coincida la definición. RESET, niveles de corte y orden, HMC histórico y evaluación separada de variante, GVIF y modelos degenerados. DW con estadísticos reproducibles y recuento explícito de colas, límite de retardos, Holm, huecos, filtros y restauración RNG con y sin estado previo y ante error. Diseñar simulaciones de tamaño y potencia con modelos nulos y alternativas, incertidumbre Monte Carlo y criterios aprobados antes de ejecutarlas. Revisar la [documentación metodológica](#documentación-metodológica-de-f4) de F4-A y F4-B. |
| F5 | rstandard, rstudent, hatvalues, cooks.distance, dffits y dfbetas, más borrado explícito. Umbrales, tabla extensa bajo demanda y capas. Aplicar los [casos de predicción F5-B](#predicción-f5-b). |
| F6 | Repetir los contratos nativos de F1-A sobre el candidato, incluido A6 obligatorio. Añadir residuos e influencia, EN/ES/CA con catálogos compilados, leyendas y notas, estados inválidos, cambio de tipo de medida, filtros y exportación HTML/PDF. Verificar en jamovi los métodos de predicción en tablas, gráficos y etiquetas de las variables Output según F5-B. |

### Documentación metodológica de F4

Para aceptar F4-A y F4-B, revisar la documentación de cada contraste frente al método aprobado y su oráculo. Debe especificar hipótesis nula y alternativa, definición del estadístico, distribución de referencia o procedimiento de simulación, supuestos de aplicación, parámetros configurables, restricciones muestrales, casos degenerados, interpretación de resultados, limitaciones metodológicas y referencias estadísticas utilizadas. En diagnósticos descriptivos, indicar qué elementos de contraste carecen de aplicación.

Breusch–Pagan y Koenker son los procedimientos generales. Goldfeld–Quandt y Harrison–McCabe son opciones adicionales. Identificar el HMC histórico y documentar por separado cualquier calibración alternativa evaluada.

### Predicción F5-B

1. Cotejar ambos intervalos clásicos con `predict.lm` (`interval = "confidence"` y `interval = "prediction"`) para filas existentes, casos nuevos y rejillas. Incluir respuesta ausente, factores, interacciones y bases entrenadas. Comprobar los estados de extrapolación, nivel nuevo, alias y ajuste degenerado.
2. Solicitar simultáneamente el IC HC de la media y el intervalo individual clásico sobre el mismo bloque, filas y nivel de confianza. Cotejar cada IC HC con una forma cuadrática independiente. Alternar entre HC0, HC1, HC2, HC3 y HC4 y verificar que las estimaciones puntuales y ambos límites individuales clásicos conservan los valores del caso clásico.
3. Comprobar que los resultados de F5-B identifican la estimación puntual OLS, el método del IC medio y el intervalo individual clásico. Cotejar esa identificación en los datos y rótulos destinados a tablas, gráficos y variables guardadas. En F6 verificar las tablas y gráficos renderizados y las etiquetas de las columnas Output, también al cambiar el método HC.

## Cualificación integral de release

Ejecutar pruebas R en entorno local e integrado y JMO nativo por plataforma. Comparar contra 1.0.1 en opciones, resultados, UI, filtros, pesos y reapertura de sus OMV. Verificar convivencia con jmv::linReg. Cubrir intercambio OMV Linux↔Windows, incluidos datos, opciones, referencias, bloques, nuevas filas de predicción introducidas en el análisis, columnas, resultados y recálculo. Contrastar bibliotecas nativas, catálogos y huellas de artefactos. Preservar criterios y skips históricos estrechos y distinguir fallos conocidos de regresiones. El mantenedor acepta manualmente GUI, exportación y OMV y aprueba publicación por separado.

F8 exige repetir A6 sobre el candidato en los JMO nativos de Linux y Windows, con evidencia de entrada, exclusiones, OLS y Output por plataforma.

## Riesgos y condiciones de aceptación

| Riesgo trasladado de F0-D | Fase que obtiene evidencia |
|---|---|
| Composición de editor, términos transformados, casos nuevos, referencias y OMV. | F1-A A1–A2 y A5, repetidos en F6 y F8. |
| Correspondencia por fila, invalidación, pesos activos y columnas obsoletas. | F1-A A3–A6. Repetir A6 obligatoriamente en F6 y F8. |
| Alias, dominios y cambios de espacio entre bloques. | F1–F3 y F5. Oráculos y estados explícitos antes de validar tablas. |
| Métodos de simulación y coste de tablas/DFBETAS. | F4/F5. Contrastar reproducibilidad, medir coste en fixtures de tamaños documentados y revisar estados indefinidos. |
| Caché de notas, formato numérico, desplazamiento y automatización Windows. | F6–F8. Probar transiciones y exportación con APIs públicas. El recorrido Windows integra las limitaciones registradas del automatizador y requiere evidencia nativa. |

[Incidencias de 1.0.1](../KNOWN_ISSUES.md) · [Automatizador Windows](../WINDOWS_AUTOMATIZADOR.md) · [Cualificación previa](../RELEASE_VALIDATION.md)

## Transferencia de aceptación F2-A1.5 a F2-B

A-02 exige pruebas de renombre con continuidad acreditada e incierta,
borrado físico, nueva columna homónima, sustitución y reaparición de un
nombre. Incluso si coinciden nombre, tipo, rol o valores, una identidad
física distinta o incierta impide el enlace automático. Verificar la
revinculación explícita, cancelación, rechazo y reapertura OMV.
D-01 exige acreditar garantías de la API elegida, persistencia versionada
y recuperación coherente. D-02 exige probar cambios relevantes entre
vista y confirmación, también tras reapertura. D-04 exige presupuestos
previos a expansión/asignación y recuperación estructurada. E-01/E-02
se implementan en F6 y verifican en F8. Conservar T38/T45, A6, D18 y
no regresión F1-B/F1-C. [Cierre](PHASE_F2A1_CLOSURE_1.1.0.md).
