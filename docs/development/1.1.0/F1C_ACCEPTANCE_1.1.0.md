# F1-C.0 · Matriz de aceptación para el motor OLS

**Resultado vigente** · [PASS técnico de F1-C.6](#aceptación-final-de-f1-c6).
Los apartados previos a ese cierre conservan la matriz de diseño y los
veredictos de cada candidato en su fecha.

Casos C01–C32 del expediente experimental `saRa_expediente_20261211`, fijado por SHA-256 de `SHA256SUMS` `4ccf63151526d6db4f2815305a884b4ded3223cc697010f15cab923172e208ee`. Se verificaron las 15 huellas. Los scripts, CSV y oráculos históricos se conservan como entrada de solo lectura. El PASS histórico de v2 (32/32) dejó C11, C12, C29 y C30 sin cotejo QR de rango y ajuste, y C13 fuera de ese cotejo por muestra vacía.

La matriz exhaustiva y los complementos se ejecutaron en F1-C.3. La
matriz C01–C32 obtuvo 32/32 PASS. El veredicto global conserva dos
incumplimientos en los ensayos adicionales al conjunto C01–C32.
[Resultados, presupuestos y hallazgos](../REPORT.md#f1-c3--aceptación-estadística-del-motor-ols)

## Oráculos y reglas comunes

1. **Datos y referencias analíticas.** Importar solo los datos congelados de los fixtures (y los IDs explícitos de C31), con un adaptador de prueba independiente. Añadir IDs secuenciales sintéticos en los demás casos. Escribir aserciones nuevas con identidades analíticas, diseños reducidos conocidos o cálculos de referencia. Los checks ejecutables de v2 y su transformación de filas no son expectativas productivas.
2. **Oráculo SVD independiente (D56).** Escribir en el arnés de prueba una normalización propia por máximo absoluto seguido de norma L2 segura, sin reutilizar las funciones del motor. Columnas nulas con factores unitarios y dimensiones cero tratadas antes de llamar a `svd(Z)`. Retener independientemente `d_i/d_1 > 1e-7` para d₁ positivo. Conservar U y V de esas mismas direcciones, calcular `ŷ = U_r U_r′ y`, `e = y − ŷ`, RSS, df y, cuando proceda, la solución SVD de referencia `V_r diag(1/d_r) U_r′y` en coordenadas normalizadas. Desescalar con los dos factores. Comprobar identificabilidad mediante coordenadas unitarias y contrastes/perfiles mediante su propia transformación de L y proyección relativa, con caso cero explícito. Para varianza clásica de una función estimable, contrastar con `sigma2 * ||diag(1/d_r) V_r′ c||₂²` en espacios comunes. Evitar inversión de X′X también en el oráculo. Diferencias de soluciones particulares son esperables si hay espacio nulo.
3. **Comparador R.** Usar `lm.fit(X, y, tol = 1e-7)` en casos regulares y `lm.fit(Z_oráculo, y, tol = 1e-7)` como referencia complementaria. Comparar rangos, proyecciones observables, residuos, RSS, df y coeficientes identificables donde mida el mismo objeto. Registrar rango observado, escalado y pivotes que afecten a la comparación. C13 se valida por contrato vacío. C11 y los casos de corte se cotejan con sus reglas específicas. Para `jmv::linReg`, D18 exige un cotejo al integrar funcionalidades equivalentes, con las mismas filas, parametrización y definición, y evidencia en un entorno jamovi autorizado.
4. **Identidades del motor.** Comprobar `0 ≤ r ≤ min(n,p)`, `df = n − r`, consistencia de `ŷ + e = y`, proyección sobre Q₁ y ortogonalidad de e a Q₁. Verificar T y pivote, dimensión r de V, recuperación de B, ortonormalidad y coherencia de las formas triangulares. En particular, `B Π′ (I − V V′) ≈ 0` si Π reordena las columnas por pivote. Aplicar la prueba de pertenencia a filas de `Z_eff`, y verificar su concordancia con observaciones en diseños exactos y los márgenes en diseños truncados. Cotejar función por función la estimabilidad y las estimaciones comparables. Los estados, máscaras, conteos, tamaños e IDs se comparan exactamente. Confirmar que no hay inversión directa de X′X, por inspección de la ruta normal y la de inferencia de prueba.
5. **Presupuestos numéricos propuestos para la aceptación.** Antes de ejecutar F1-C.3, fijar por escrito los presupuestos y sus escalas. Para los fixtures regulares, usar como punto de partida error relativo `1e-10` contra la magnitud de y para ajustados y residuos y contra `||y||₂²` para RSS. Si y es exactamente cero, verificar el caso cero en la representación segura. Para coeficientes y covarianzas regulares comprobar unidades y usar magnitudes de la referencia y un presupuesto predeclarado que tenga en cuenta el condicionamiento de la base (por ejemplo `1e-8` relativo a la norma de las coordenadas comparadas en C30). Usar bases o referencias analíticas para salidas esperadas cero y verificar errores en escala segura. Los límites de comparación de resultados son distintos del criterio de estimabilidad, que siempre es relativo a L. Si una ejecución excede un límite, conservar evidencia y revisar, sin ajustar el presupuesto retrospectivamente para lograr PASS.
6. **Adjudicación de rango.** En casos estables exigir el rango analítico/esperado y la concordancia de espacios con el oráculo. Para el diagnóstico de sensibilidad incluir barridos con pivotes y singulares por debajo, a ambos lados y por encima de τ, incluyendo igualdad en la prueba aislada de la regla de corte. Guardar cocientes, proyección de ambas respuestas, diferencias de proyectores fila y columna (con margen numérico), RSS y efecto sobre las consultas. Las pruebas diseñadas para desacuerdo deben afirmar ambos resultados y la coherencia interna QR. Toda divergencia inesperada queda para revisión, incluso si conserva el rango. Una explicación de sensibilidad exige evidencia de los márgenes o del cambio de espacios.

## Matriz revisada

En todos los ajustes válidos se aplican las identidades anteriores y se conserva la muestra. Los rangos indicados para C11, C12, C29 y C30 son expectativas de la política ratificada y tienen sondeo inicial en la sección siguiente. `I`, `x`, `z`, `f`, `A=[I,x]`, `B=[I,x,z]`, `D=[I,x,2x]` conservan la definición del v2.

| Caso | r / df | Criterios específicos |
|---|---:|---|
| C01 · Simple | 2 / 6 | A. Pendiente e intercepto identificables. Comparar ambos, proyecciones y RSS con `lm.fit` y SVD. Cotejo clásico en espacio reducido. |
| C02 · Múltiple | 3 / 5 | B. Coeficientes identificables, sin alias. Verificar recuperación en unidades originales y forma cuadrática clásica de un contraste combinado. |
| C03 · Factor | 3 / 5 | `[I,x,f]` ya codificada. Coeficiente de f y diferencia entre perfiles con mismo x y distinto f coinciden con la referencia. |
| C04 · Interacción | 4 / 4 | `[I,x,f,x*f]`. Contrastar pendientes por nivel y diferencia de pendientes. Perfiles construidos con la interacción consistente. |
| C05 · Sin intercepto | 2 / 6 | `[x,z]`. Proyección sin intercepto, sin centrar columnas ni y. Confirmar con diseño original y referencia de ajuste por el origen. |
| C06 · Solo intercepto | 1 / 7 | Ajustados iguales a la media de y, residuos con suma cero, varianza clásica de la media reproducida. |
| C07 · Columna duplicada | 2 / 6 | Exacta. Alias uno, intercepto identificable, pendientes individuales no identificables. Suma de pendientes estimable. Ajuste de A. |
| C08 · Combinación exacta | 3 / 5 | Columna añadida `x+2z`. Ajuste de B. El intercepto y las combinaciones `β_x+β_extra`, `β_z+2β_extra` son estimables. Las tres pendientes individuales carecen de identificación. |
| C09 · Covariable constante | 2 / 6 | `5I` duplicación proporcional del intercepto. Solo la pendiente x es individualmente identificable. `β_I+5β_const` reproduce la constante del ajuste A. |
| C10 · Columna nula | 2 / 6 | Escalas unitarias de columna nula, alias y falta de identificación. Perfil idéntico a A al completar con cero. Consultar también la coordenada unitaria nula y un perfil con valor no nulo para esa columna. |
| C11 · Casi colinealidad | 2 / 6 | `[I,x,x+1e-9*z]` tiene rango algebraico 3. QR y SVD normalizados deben dar 2 con D62. Cotejar ambos con A usando propuesta `1e-8 * ||y||∞` para ajustados, por truncación además de redondeo. Verificar distancias al espacio QR y el rechazo de la dirección débil `(0,1,-1)` en coordenadas normalizadas. Contrastar perfiles `[1,3,3]` y `[1,3,4]`. Repetir con permutaciones de columnas y registrar qué subespacio retiene cada pivote. |
| C12 · Escalado moderado | 3 / 5 | `[I,1e6*x,z]`. Identificabilidad y proyecciones de B. Transportar contrastes y perfiles, recuperar pendiente original multiplicando por `1e6` y verificar varianza clásica transportada. |
| C13 · Muestra vacía | 0 / 0 | `empty_sample`, vectores vacíos, RSS/varianza ausentes y `no_fit` en consultas. Sin llamadas a QR/SVD, ni `lm.fit` para el vacío. |
| C14 · Una observación | 1 / 0 | `[1,2]`. Ajustado 3, residuo cero, sin varianza residual, ningún coeficiente individual identificable. Perfil proporcional estimable y perfil discordante rechazado. |
| C15 · Saturado | 3 / 0 | `diag(3)`. Ajustados iguales a y, RSS cero, coeficientes identificables y varianza residual ausente. |
| C16 · Ancho | 3 / 0 | `[diag(3),(1,2,3)′]`. Tres ajustados reproducen y. Alias uno, ningún coeficiente individual identificado, filas del diseño estimables. Complementar con matriz ancha de rango menor que n. |
| C17 · Respuesta constante | 2 / 6 | A y respuesta 5. Ajustados 5, residuos de redondeo o cero, constancia y perfección separadas. Añadir respuesta constante sin intercepto fuera del espacio y comprobar RSS positivo. |
| C18 · Ajuste perfecto | 2 / 6 | `y = 2+3x`. Identificación, ajuste y residuo coherente con cero teórico. Verificar estado D64 sin alterar RSS. Perturbar con un residuo resoluble y verificar que se conserva. |
| C19 · Contraste estimable | 2 / 6 | D, L = `[0,1,2]` e intercepto. Valores y varianzas de las funciones iguales a pendiente e intercepto de A. |
| C20 · Contraste no estimable | 2 / 6 | D, L = `[0,1,0]`. Rechazar para toda escala no nula representable de L. Comprobar también L exactamente cero. |
| C21 · Perfil compatible | 2 / 6 | D, `[1,3,6]`. Pronóstico puntual de A en x = 3. Evaluar otro múltiplo y comparar varianza clásica de la media. |
| C22 · Perfil incompatible | 2 / 6 | D, `[1,3,7]`. Estimabilidad falsa y valor ausente aunque haya solución particular. Repetir con signo y escala extremos. |
| C23 · Permutación | 2 / 6 | D con orden `[3,1,2]` y demás permutaciones. Remapear las máscaras de identificabilidad y las consultas. Comparar proyecciones, RSS y funciones estimables. El alias de referencia puede cambiar. |
| C24 · Base equivalente | 3 / 5 | `[I,x+z,x-z]`. Misma proyección que B, transportar filas mediante la transformación invertible y recuperar los coeficientes de B al mapear. Las pendientes de la nueva base tienen otra interpretación. |
| C25 · Bloques anidados | 3 / 5 | B frente a A. Mismos IDs/y y orden, comprobar anidamiento efectivo, Δr = 1 y mejora de RSS positiva. Usar ajuste reducido explícito. |
| C26 · Término redundante | 2 / 6 | D frente a A. Proyectores equivalentes, Δr = 0, mejora de RSS nula dentro del presupuesto y F no disponible. |
| C27 · Dos direcciones añadidas | 4 / 4 | `[B,f]` frente a A. Anidamiento efectivo, Δr = 2, mejora no negativa, df residual del completo correcto. |
| C28 · Mejora nula | 3 / 5 | B frente a A sobre `y = 2+3x`. Δr = 1, ΔRSS compatible con cero; ambos ajustes perfectos a precisión numérica, denominador residual degenerado según D64. Complementar con e ortogonal al diseño completo, e no nulo, para probar mejora nula con denominador positivo. |
| C29 · Escalas extremas | 3 / 5 | `[I,1e12*x,1e-12*z]`. Exigir rango normalizado 3, invariantes de B y recuperación de coeficientes, varianzas y consultas en sus unidades. La SVD cruda histórica dio rango 1 y una diferencia QR/SVD de ajustados de 5,38245460032. Registrar el contraste histórico separado del criterio actual. |
| C30 · Polinomio de grado alto | 8 / 0 | Vandermonde `x^0,…,x^7`, ocho abscisas distintas. Rango algebraico y efectivo 8. Saturado, RSS cero e inferencia residual ausente. Evaluar coeficientes recuperados con solución triangular y cotejo SVD condicionado. Verificar una fila en una de las ocho abscisas, y un perfil nuevo de magnitud moderada frente al interpolante de Lagrange independiente. |
| C31 · Correspondencia de filas | 3 / 5 | IDs no consecutivos permutados con X e y. Verificar orden exacto y reversión de ajustados y residuos al reindexar por ID. Comparaciones entre bloques con orden distinto se rechazan hasta alinear explícitamente fuera del motor. |
| C32 · Repetibilidad | 3 / 5 | Snapshot de datos, dimensiones e IDs antes y después. Repetir en el mismo entorno y comparar estados, rango, mapas y resultados. No serializar cierres de oráculos y evitar exigir identidad binaria entre backends numéricos. |

## Complementos obligatorios

- **D59 · Escalado de rango completo.** Reproducir los seis pares de escalas `10^e, 10^-e`, e = 0, 3, 6, 9, 12, 15, del script histórico, con QR productivo y SVD normalizada independiente. Exigir rango 3, df 5, RSS 3,525, ajustados invariantes y transporte de coeficientes, contrastes y perfiles. Mantener el fixture separado de C29. Añadir signo negativo, normalización segura donde la norma ingenua desborde o subdesborde y casos de salida original irrepresentable con estimación normalizada válida.
- **D59 · Los 66 controles de estimabilidad.** Preservar las 11 aserciones para cada uno de los seis exponentes del script histórico: rango QR 2, rango SVD independiente 2, error de ajustados < `1e-10`, error de RSS < `1e-10`, contraste combinado estimable, coeficientes X y Z individualmente no identificables, perfil compatible estimable, perfil incompatible no estimable, error de predicción compatible < `1e-10` y predicción incompatible ausente. Referencias: RSS ≈ 13,8214285714, media compatible ≈ 5,82142857143 y df 6 (control adicional). Usar la geometría QR para los estados productivos. Adjuntar recuento 11/11 por exponente y resultado individual. Afirmar también el cotejo SVD donde los espacios coinciden.
- **Coherencia cerca de τ.** Para columnas `(1,0,0)′` y `(1,δ,0)′` antes de normalizar, con δ = `1.1e-7` el segundo pivote relativo es ≈ `1.1e-7`, mientras el singular débil relativo es ≈ `5.5e-8`. Con D62, QR retiene rango 2 y SVD rango 1. Para `y=(0,1,0)′` y la fila original `[0,δ]`, el ajuste QR retiene la segunda dirección y la fila es estimable. La SVD truncada pierde esa dirección y rechaza el perfil. Con δ = `0.9e-7` ambos dan 1 y con `3e-7` ambos dan 2. Añadir igualdad en el corte, perturbación de una dependencia exacta, permutaciones y un cambio de base mal condicionado que altere la dimensión o el espacio efectivo. Esto obliga a registrar sensibilidad en lugar de suplir el rango QR con SVD.
- **Estados y representación.** Añadir `0 × 0`, `n × 0`, todas las columnas nulas, respuesta nula, tamaños incompatibles, clases no admitidas, ausencias/no finitos, IDs duplicados, codificaciones equivalentes y `bytes`, filas de consulta inválidas aisladas dentro de un lote, contrastes extremadamente pequeños/grandes y transformaciones de unidades con resultados bajo o sobre el rango de double. Acreditar que un contraste pequeño no nulo no cae en la rama cero. Verificar RSS y sigma2 por separado cuando uno pueda representarse y el otro no.
- **Comparaciones.** Rechazar IDs, orden o y distintos, espacios no anidados con rangos iguales o desiguales y anidamiento nominal perdido por truncación. Validar la proyección efectiva y Δr de C25–C28. Cubrir df residual cero y variación residual degenerada sin F/p inventados. Aplicar D65.
- **Transferencia a inferencia.** Verificar leverage, residuos, T y mapa de escalas frente a cálculo independiente. Un leverage unitario se transmite como tal para las protecciones HC posteriores. Cotejar al menos un diseño regular y una función estimable sobre un diseño deficiente para covarianza clásica en unidades originales. Verificar numéricamente la congruencia del desescalado sobre una matriz de prueba, sin ejecutar ni definir reglas HC0–HC4 de F3. Contrastar estos métodos cuando se implementen.

## Sondeo focalizado de diseño

Se leyeron los datos de cuatro fixtures v2, sin llamar a su ejecutor, y se normalizaron para comparar DGEQP3 con corte D62 y SVD con umbral relativo. R 4.6.2, BLAS y LAPACK del sistema 3.10.0. El sondeo calculó los rangos y proyecciones; los resultados productivos quedan pendientes de F1-C.3.

| Caso | r QR / SVD | Menor pivote relativo | Menor singular relativo | Máx. diferencia en ajustados |
|---|---:|---:|---:|---:|
| C11 | 2 / 2 | 6,69569e-10 | 3,27978e-10 | 4,29811e-9 |
| C12 | 3 / 3 | 0,749209 | 0,439886 | 1,42109e-14 |
| C29 | 3 / 3 | 0,749209 | 0,439886 | 1,42109e-14 |
| C30 | 8 / 8 | 0,00525407 | 0,00112531 | 1,42109e-14 |

C12 y C29 dieron RSS QR ≈ 18,571514785757. La proyección directa de C30 dejó RSS de redondeo ≈ 1,47e-28. La rama saturada del contrato obtiene e = 0 por la identidad del proyector. El sondeo del barrido de corte usó δ = 1e-10, 0,9e-7, 1,1e-7 y 3e-7 y confirmó los cocientes de pivote y singular esperados. [Política ratificada](F1C_RATIFICATION_1.1.0.md)

Un segundo sondeo reconstruyó la base fila de C11 a partir de las dos primeras filas de R. Las distancias relativas de los perfiles `[1,3,3]` y `[1,3,4]` fueron 2,22e-10 y 0,128. La dirección débil normalizada dio una distancia de 1. Para C25, C27 y C28, `lm.fit` dio incrementos de rango 1, 2 y 1 con mejoras de RSS de 27,01182, 43,69857 y 6,12e-30, respectivamente.

## Regresión focalizada de F1-C.5a

`tests/testthat/test-regression-resolution.R` ancla la resolución local
en referencias analíticas. Cubre permutaciones, cambios binarios de
unidades, cancelación, rango deficiente, residuo inferior a un ULP del
ajustado, ceros, límites de representación y protección selectiva. El
límite relativo de las referencias recuperadas es 1e-12 por componente.
Los 662 controles previos se conservan con sus expectativas y se ejecutan
por separado. La evidencia de C01–C32 y D59 de F1-C.3 sigue siendo histórica.
Cualquier nueva adjudicación por espacios efectivos D71 se predeclara en
F1-C.5d. [Resultados focalizados](../REPORT.md#f1-c5a--resolución-numérica-por-componente)


## Revalidación F1-C.5d

D71 acredita F1C3-02 con referencias analíticas propias de las rectas
QR y SVD. El cotejo histórico de la bisectriz conserva su FAIL.
F1-C.5d obtiene 29/32 escenarios y 1668/1702 aserciones en C01–C32.
C17, C18 y C28 pierden magnitudes ordinarias que tienen referencias
exactas. D59 aprueba sus 162 controles originales. La revisión de
recintos no detecta exclusión de las referencias en los 226 controles
realizados. Estos resultados describen disponibilidad técnica y
no conceden garantías inferenciales. En 5d quedaron pendientes la
cualificación nativa y la resolución de las pérdidas de disponibilidad.
[Informe](../REPORT.md#f1-c5d--revalidación-estadística-exhaustiva)

## Revalidación F1-C.5d-RV

El candidato corregido pasa 32/32 escenarios y 1702/1702 aserciones.
Se recuperan 12 resultados de C17, 8 de C18 y 14 de C28, además de
las seis consultas estimables de valor cero del barrido D71. Con
residuo ortogonal, C28 conserva RSS 84, varianza 16,8 e incremento
cero certificado. Se distinguen el ajuste perfecto y el prácticamente
perfecto con RSS positivo de 84 × 2⁻⁹².

La repetición histórica obtiene 2139/2142. El contrato ratificado
obtiene 2142/2142 al aplicar las tres adjudicaciones de F1-C.5d.
D71 verifica las proyecciones propias de QR y SVD en la bisectriz.
En E1 se certifica el cero por identidad con diagnóstico de pérdida
en ambos casos. Los FAIL históricos de F1-C.3, F1-C.4 y F1-C.5d se
conservan. La transferencia inferencial y la cualificación nativa
siguen pendientes.
[Informe](../REPORT.md#f1-c5d-rv--aceptación-exhaustiva-del-candidato-corregido)

## Aceptación final de F1-C.6

**PASS técnico ratificado sobre 5h.** Cada columna recoge una corrida
de 5h-RV bajo dos lecturas de las mismas posiciones. La segunda corrida
reprodujo las cifras y las 162 salidas deterministas. Los 43 checkpoints
incluyen el cotejo final. La [evolución por lote](PHASE_F1C_CLOSURE_1.1.0.md#historial-de-aceptación-y-auditorías)
preserva los FAIL históricos.

| Familia | Literal | Ratificada |
|---|---:|---:|
| C01–C32, 32/32 escenarios | 1702/1702 | 1702/1702 |
| D59, escalado | 96/96 | 96/96 |
| D59, estimabilidad | 66/66 | 66/66 |
| Complementos | 234/235 | 235/235 |
| Adicionales | 23/25 | 25/25 |
| Adenda | 18/18 | 18/18 |
| Total por lectura | 2139/2142 | 2142/2142 |

### Adjudicaciones y expectativas

Las tres adjudicaciones aprobadas conservan los resultados literales.
En la posición 1972, corte-3, el QR selecciona una recta y la SVD la
bisectriz. D71 verifica cada proyección por separado, incluidos 186
controles específicos de la bisectriz. En 2105 y 2109, E1 compara cada
ajuste consigo mismo. La identidad da `zero_rank_increment`, con g y b
cero, pérdida de escalado o de transformación conservada como diagnóstico,
puntos afectados ausentes y permisos falsos. Pasaron los ocho controles
auxiliares de adjudicación. No se alteraron los umbrales.

Las **nueve expectativas permanentes** de 5c proceden de siete cambios
textuales en las suites de estimabilidad y resolución. Son distintas de
esas tres posiciones y están incluidas en la ejecución de las suites.

| Expectativas | Cambio previamente ratificado |
|---|---|
| 1–2 | Las pérdidas de escalado y de reflector pasan del código global a la posición 3 de los diagnósticos del completo. |
| 3–4 | Con inclinación de 4 eps, `rss_negative_roundoff` es falso y `delta_rss` está ausente. |
| 5 | A 5e-8 corresponde `approximate_nesting`, con delta ausente. |
| 6–9 | A 2^60 y 2^400 se acredita `certified_zero` y delta cero por ortogonalidad, conservando las demás protecciones. |

### Familias y solapamientos

- Las diez suites permanentes de 5h-RV dieron **6427/6427 en 71 grupos**
  por corrida, sin fallos, errores, avisos ni omisiones. Incluyen la
  suite de diseño de F1-B. La [tabla por suite](VALIDATION_1.1.0.md#pruebas-permanentes-de-f1-c)
  identifica los archivos.
- Se conservaron 40/40 recuperaciones RV, 1362/1362 verificaciones D71
  (1164 de rectas y 198 de C11), 226/226 recintos históricos y 149/149
  referencias adicionales de B. D71 forma parte de 1490 controles junto
  con 48 estados D59, 33 ajustes perfectos o variantes, 39 controles de
  hallazgos y ocho de adjudicación.
- La matriz de 5e revalidada dio 991/991, con 983 claves directas y
  ocho cotas QR condicionales comprobadas antes de la reconstrucción.
  Las dos cotas adicionales de gamma quedan aparte. La auditoría local
  complementaria conservó 787/787 para sus predicados literales sobre B.
  Se reutilizó sin repetirla. La precisión del texto y la validación
  parcial de campos limitan esos predicados según G-L1.
- 5i confirmó F1C5G-01 en 7/7 testigos, seis recuperaciones y una
  protección, más dos protecciones QR justificadas. Sus 73/73 comparaciones
  incluyen 15 reproducciones dirigidas y 58 controles complementarios.
  De ellas proceden 219 recintos, 120 fracciones con divisor positivo y
  34 anidamientos aproximados bloqueados. Se contrastaron además 95
  evaluaciones de 59 sondas. El arnés rechazó 23/23 controles negativos,
  17 alteraciones de captura y seis errores de forma.
- Las ejecuciones repetidas comprueban reproducibilidad. Los controles
  dirigidos, las suites, los casos de auditoría y los recintos pueden
  compartir datos y mecanismos. No se calcula un total conjunto.
