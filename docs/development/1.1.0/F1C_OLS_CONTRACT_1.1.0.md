# F1-C · Contrato productivo del motor OLS

La base verificada es `feature/regression` en `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`. D36–D60 y D62–D75 son normativas. El [cierre técnico F1-C.6](PHASE_F1C_CLOSURE_1.1.0.md) conserva las tolerancias ensayadas conforme a D60 y la muestra de F1-B conforme a D61. [Decisiones vigentes](DECISIONS_1.1.0.md) · [Ratificación D62–D65](F1C_RATIFICATION_1.1.0.md) · [Matriz de aceptación](F1C_ACCEPTANCE_1.1.0.md)

## 1. Entrada, identidad y estados

- `X` es una matriz base real explícita de dimensión `n × p`, de tipo double o integer, con todos sus elementos finitos. `y` es un vector base real finito de longitud `n`. Aceptar dimensiones cero. Convertir integer a double para el cálculo. Rechazar data frames, matrices dispersas, complejos, lógicos, subclases con semántica extra, ausencias e infinitos.
- `original_id` es obligatorio, de longitud `n`, único y alineado posicionalmente con ambas entradas. Aplicar la semántica de `.saraRegressionIds()` para admitir números finitos o texto no vacío, con equivalencia UTF-8/Latin-1 y rechazo de texto `bytes`. Nombres y etiquetas son descriptivos. El motor puede verificar tipo, unicidad y longitud. El llamador garantiza que cada fila de X, y e ID representa la misma observación. En F2, el mapa término–columnas e IDs de columnas se conserva por posición al construir X.
- El motor conserva orden, dimensiones, unidades y valores de entrada. El intercepto debe llegar como columna explícita. No añade columnas, centra, filtra, reordena observaciones, pondera, replica, interpreta fórmulas ni reconstruye niveles o bases. La tolerancia interna del candidato aceptado es `1e-7`, sin opción de usuario.
- La lista del ajuste siempre declara `status`, `code` y, si aplica, `field`, posición y parámetros de diagnóstico. `invalid_input` identifica datos malformados (p. ej. `invalid_design`, `invalid_response`, `invalid_ids` o `dimension_mismatch`). Se valida todo antes de distinguir el caso vacío. `empty_sample` indica una entrada válida sin observaciones. `numerical_failure` indica que no se pudo construir o aplicar la factorización o base efectiva. `ok` indica que se obtuvo el ajuste efectivo, incluso con rango deficiente o inferencia parcial.
- Los componentes parciales tienen códigos propios. Un coeficiente, RSS, varianza o valor evaluado irrepresentable se marca `out_of_range` con valor ausente y motivo (`overflow`, `underflow` u otro fallo aritmético). Conservar los componentes válidos. Un fallo que impida obtener el ajuste efectivo o certificar su espacio estimable afecta al estado general. Si el espacio se obtiene pero la representación de un resultado por fila falla, señalarlo en ese resultado, manteniendo el mapa original y el resto de las filas. Los códigos se consumen fuera del núcleo y se traducen en integración.

## 2. Normalización y cálculo seguro (D51–D54, D58)

Para cada columna no nula, `a[j] = max(abs(X[, j]))`, `W[, j] = X[, j] / a[j]`, `b[j] = ||W[, j]||₂` y `Z[, j] = W[, j] / b[j]`. El máximo garantiza un componente de magnitud 1 y todos los restantes de magnitud ≤ 1. Para una columna nula se usan `a[j] = b[j] = 1` y se registra su máscara. Con `n = 0` se toma la rama vacía antes de calcular máximos. Conceptualmente `Z = X D⁻¹`, donde `D[j,j] = a[j] b[j]`. Guardar los dos factores, sin materializar el producto ni su recíproco. El escalado preserva la geometría del diseño salvo redondeo o pérdida representacional y es independiente de los coeficientes estandarizados de C3.

Aplicar productos y cocientes con factores separados, reordenando o usando mantisa y exponente común cuando una operación intermedia pueda desbordar o perder un resultado final representable. Esto también vale para beta, contrastes, perfiles, productos escalares y covarianzas. Registrar pérdida representacional relevante, incluidos componentes que desaparezcan durante la normalización de una columna de rango dinámico extremo. No interpretar una cantidad positiva redondeada a cero como evidencia de ajuste perfecto. Usar normas reescaladas y suma de cuadrados escalada. Cuando la magnitud de y lo requiera, es admisible aplicar los reflectores a `y / max(abs(y))` (factor 1 para y nula) y restituir unidades sin centrar. Mantener el valor interno escalado hasta materializar salidas representables, por ejemplo calcular `RSS/df` en esa representación aunque RSS exceda el rango de double.

## 3. QR, rango y representación compartida (D37–D41, D45–D48, D57, D60)

**D62.** Usar `qr(Z, LAPACK = TRUE)` (DGEQP3, reflectores de Householder con pivoteo de columnas). Actualiza la elección de columnas según su magnitud residual y admite matrices rectangulares. Expone reflectores, permutación y R mediante APIs públicas y permite aplicar un corte explícito al bloque triangular. El rango reportado por LAPACK y el argumento `tol` de `qr()` en este modo no detectan deficiencia. El QR de `lm.fit` es una referencia independiente de compatibilidad con estrategia de pivoteo y criterio propios. Usar `qr.R`, `qr.qty` y `qr.qy` (o Q delgada cuando proceda) y resoluciones triangulares explícitas. [Manual de R para QR](https://stat.ethz.ch/R-manual/R-devel/library/base/html/qr.html) · [Manual de R para lm.fit](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/lmfit.html)

Sea `π` el vector completo de posiciones originales en orden pivote, con `Z[, π] = Q R` (relleno conceptual de ceros si procede). Para `k = min(n,p)` con primer pivote de módulo positivo, retener el prefijo consecutivo con `abs(R[j,j])/abs(R[1,1]) > τ`, `τ = 1e-7`. La igualdad queda fuera. Si no hay pivote o el diseño es nulo, `r = 0`. La primera columna no nula normalizada tiene norma unitaria salvo redondeo. Conservar pivote, diagonales relativas, márgenes respecto a τ, tamaño del bloque descartado y diagnóstico de condicionamiento de la parte retenida. Los pivotes aproximan la separación de direcciones y pueden diferir de los singulares, por lo que la validación debe incluir diseños adversariales. Un prefijo anómalo o un fallo de la resolución se registra con evidencia. No editar `qr$rank` ni confiar en auxiliares que lean ese campo para elegir el rango.

Definir `J = π[1:r]`, `K = π[(r+1):p]` como listas de posiciones que pueden estar vacías, `Q₁ = Q[,1:r]`, `T = R[1:r,1:r]` y `B = R[1:r,1:p]` en orden pivote. El diseño efectivo en ese orden es `Z_eff[,π] = Q₁ B`. El espacio columna es `span(Q₁)` y el espacio fila en orden original es el de `B[,order(π)]`. Obtener una base ortonormal `V` de tamaño `p × r` a partir de la transpuesta de esas mismas r filas (p. ej. QR delgada, tomando exactamente las r direcciones). Certificar sus dimensiones, ortonormalidad y recuperación de B dentro del error numérico. No aplicar un segundo corte de rango ni mezclar el espacio fila SVD con el ajuste QR. Para rango cero la base es vacía. Con rango completo de columnas el proyector fila es la identidad y no requiere materializar V.

Para `r > 0`, resolver `T γ_J = Q₁′ y` y fijar `γ_K = 0`. Devolver la solución particular `γ` en orden original y `β_ref = D⁻¹ γ` con su disponibilidad por columna. Los ajustes se obtienen de la proyección `ŷ = Q₁(Q₁′ y)`; las diferencias `e = y − ŷ` y `RSS = ||e||₂²` se calculan con aritmética segura. El cálculo por reflectores puede extraer los residuos de las coordenadas ortogonales complementarias para evitar cancelación, comprobando la reconstrucción de y. Conservar `df_residual = n − r` y `sigma2 = RSS/(n − r)` cuando `n > r`. No formar ni invertir X′X.

- **Alias de referencia** señala las posiciones K omitidas en la representación triangular. Su cero es una convención de la solución particular.
- **Identificabilidad individual** resulta del criterio de estimabilidad aplicado a cada vector unitario `e_j` en unidades originales. Un coeficiente elegido por QR puede carecer de identificación (duplicados, por ejemplo). Solo el coeficiente identificable recibe interpretación individual y pasa a evaluación inferencial, sujeta a representabilidad y a F3. Para coordenadas unitarias la dirección normalizada es `e_j`, de modo que no hace falta materializar `1/D[j,j]`. Si la pertenencia es aproximada, la estimación individual sigue la misma regla de evaluación que el contraste unitario (D63). Una columna nula implica un coeficiente no identificable.
- **Dependencia exacta** se acredita por construcción o relación conocida de los datos. **Deficiencia numérica** describe las direcciones descartadas bajo τ en el diseño normalizado. El hecho de que un pivote sea cero o pequeño en coma flotante no certifica por sí solo dependencia algebraica. **Sensibilidad al corte** se documenta con pivotes relativos, diferencias QR/SVD y perturbaciones controladas que cambien r o sus espacios. Un desacuerdo de rango compara dos modelos efectivos distintos y no habilita a tomar el rango de un método y las direcciones del otro.

## 4. Contrastes, perfiles e invariancia (D42, D43, D48, D55–D57)

Cada fila L se entrega en orden y unidades de las columnas originales. Transformar a `c = L D⁻¹`. Si L es exactamente cero, la fila es estimable, con valor cero incluso cuando `r = 0` y haya ajuste. Para L no nula, extraer la dirección unitaria `u = c / ||c||₂` y la magnitud con representación escalada. Evaluar `δ = ||u − V(V′u)||₂` con norma segura. Aceptar si `δ ≤ τ` (D63). El cociente equivale a `||c − P_fila c||₂ / ||c||₂`. No usar `max(1, ||c||₂)` ni un piso absoluto. Si la transformación no permite recuperar una dirección fiable, devolver estado numérico, sin convertir una fila no nula en el caso cero. Para rango cero, toda dirección no nula tiene distancia relativa 1.

Separar `estimable` del estado de evaluación puntual. Una fila fuera del espacio efectivo devuelve `not_estimable` y valor ausente. Una fila admisible pero irrepresentable devuelve `estimable = TRUE`, `out_of_range` y valor ausente. Una fila malformada recibe `invalid_input`; en un lote con anchura correcta se preservan las otras filas. Un ajuste vacío impide evaluar puntos y devuelve `no_fit`, incluida la fila cero. Si la fila pasa el criterio, D63 establece evaluar `c* = P_fila c` sobre la solución particular `γ`, y conservar `c*_J` como coordenadas para la varianza. En pertenencia exacta, esto coincide con `L β_ref` y es el mismo valor para todas las soluciones del modelo efectivo. Para filas aceptadas por tolerancia, documentar la proyección y devolver la distancia, sin dar a la parte descartada una interpretación estimada. El identificador de estimabilidad puede ser verdadero aunque el valor disponible en unidades originales falle.

- Si `X* = X S` con S diagonal no singular, las columnas de Z cambian solo de signo en aritmética exacta. Para el mismo estimando usar `L* = L S` y comparar `β* = S⁻¹ β` donde sea identificable. En una permutación, permutar también las filas L y remapear identificadores, coeficientes y espacios. La base, el signo de sus vectores y la elección de alias pueden variar. El rango estable, el proyector columna, los ajustados, residuos, RSS, estimabilidad y estimaciones comparables son los invariantes que se verifican.
- Una transformación general invertible `X* = X A` requiere `L* = L A` y, donde proceda, `β* = A⁻¹ β`. Los coeficientes individuales representan otras preguntas en la nueva base. Incluso normalizando, una A mal condicionada puede mover direcciones respecto al umbral o desviar el espacio efectivo. La distancia relativa en coordenadas normalizadas tampoco es invariante para filas limítrofes bajo una transformación general. Verificar equivalencia en espacios bien separados y al transportar las mismas funciones lineales.
- La igualdad de rango por sí sola no prueba equivalencia. Con deficiencia numérica, pivotes empatados pueden seleccionar diferentes columnas casi dependientes y cambiar ligeramente los proyectores aun con igual rango. Medir la diferencia de espacios y su efecto sobre la respuesta y los estimandos. Aplicar los criterios de aceptación predefinidos y declarar el caso sensible si corresponde. Una divergencia fuera de los límites acordados exige revisión.

## 5. Casos degenerados y disponibilidad (D39, D41, D44, D47)

| Condición | Ajuste y salida | Base para inferencia posterior |
|---|---|---|
| `n = 0` | `empty_sample`, rango y df estructurales 0, ajustados y residuos vacíos, RSS y sigma2 ausentes. Sin solución ni evaluación. | `no_fit`. |
| `n > 0, p = 0` | Modelo vacío válido, `r = 0`, ajustados cero, residuos y, coeficientes e indicadores vacíos. Un perfil de longitud cero es estimable con media cero. | Varianza residual si es representable. Sin parámetros individuales ni contraste de incremento de rango por sí solo. |
| Todas las columnas nulas, `n > 0, p > 0` | `r = 0`, ajustados cero, residuos y, todos alias y no identificables. Solo L nula es estimable. | Varianza residual si es representable. Sin parámetros individuales estimables. |
| Una o más columnas nulas con `r > 0` | Mantener el ajuste, enmascarar columnas nulas. Aplicar el criterio fila a contrastes mixtos. | Inferencia solo para funciones estimables y según su método. |
| Una observación o modelo ancho | Aplicar `r ≤ min(n,p)`. Una observación con al menos una columna no nula es saturada. Modelos anchos pueden tener `r < n`. | Según df, no según p. |
| `r = n > 0` | Saturado. El proyector columna es la identidad. Devolver `ŷ = y`, `e = 0` y RSS cero. Resolver estimabilidad en el espacio fila efectivo si `p > r`. | `no_residual_df`, sigma2 ausente. |
| Ajuste perfecto con `n > r` | Mantener ajuste y residuos, con RSS y sigma2 cero cuando se certifica el cero residual. Una norma calculada nula puede requerir verificación adicional (D64 y D68). | Distinguir varianza cero o degeneración numérica del caso sin df. F3 decide disponibilidad de cada procedimiento. |
| Respuesta constante | Ajustar mediante el diseño recibido. Con intercepto la respuesta constante pertenece al espacio exacto. Sin intercepto puede haber residuos. Registrar constancia de y independientemente de perfección. | F3 trata denominadores de R² y demás estadísticos según el modelo y el método. |
| Magnitudes extremas | Preservar el ajuste efectivo y los valores representables. Distinguir pérdida de precisión, desbordamiento y subdesbordamiento de estados estructurales. | Cada componente indica su disponibilidad. Una varianza ausente por rango de representación se distingue de varianza cero. |

D64 usa el error hacia atrás `‖e‖₂/(‖y‖₂+‖ŷ‖₂)`, con cero cuando ambas
normas del denominador son nulas. El umbral diagnóstico inclusivo es
`32 eps max(1,n,r)`. La proximidad práctica no trunca un residuo positivo.
El cero exige identidad estructural o certificado algebraico. Si se perdió
información relevante, la condición de cero puede ser indeterminada.
Un positivo que redondea a cero nunca acredita perfección.

`inference_basis` informa df, estado y valor de sigma2, constancia de y y condición de residuo cero o degeneración (D64). Un ajuste `ok` no concede automáticamente errores estándar, estadísticos, intervalos o valores p.

## 6. Interfaces internas y consumidores

| Función interna | Contrato |
|---|---|
| `.saraRegressionFit(X, y, original_id)` (F1-C.1) | Lista de estado, n, p, IDs y respuesta alineada. Incluye escalas, pivote, rango, diagnósticos, representación QR efectiva, coeficientes de referencia, máscaras de alias y nulas, identificabilidad efectiva y disponibilidad por coeficiente, ajustados, residuos, RSS, df e `inference_basis`. Si la entrada se rechazó, expone el error antes de consumir sus resultados. |
| `.saraRegressionEstimability(fit, L)` (F1-C.2) | Vector real de longitud p para una consulta o matriz real con p columnas para un lote. Por fila devuelve estado, indicador, distancia relativa y coordenadas escaladas necesarias para evaluación e inferencia. Mantener orden y admitir cero consultas. |
| `.saraRegressionEvaluate(fit, L)` (F1-C.2) | Aplica el mismo criterio y devuelve un valor puntual por fila estimable con estado de representabilidad. Contrastes y perfiles comparten operación. La evaluación usa la geometría del ajuste. |
| `.saraRegressionCompare(reduced, full)` (F1-C.2) | Verifica muestras, respuesta e inclusión de espacios columna efectivos. Devuelve incremento de rango, mejora de RSS y diagnostica su disponibilidad. |

Usar un objeto interno con representación compacta. El contrato permite aplicar `Q₁`, `Q₁′`, el proyector columna y obtener `h_i = ||Q₁[i,]||₂²` a demanda, en lotes si hace falta. Evitar proyectores densos `n × n` o `p × p` en ejecución y no materializar Q cuadrada por defecto. Conservar T, el mapa J, la base fila, escalas y factores necesarios para resolver por triangular. El código de inferencia puede formar las covarianzas en el espacio reducido cuando se soliciten.

- **F2 (diseño).** Suministra muestra común de F1-B, y, IDs, X de cada bloque y orden de columnas estable. Mantiene intercepto, referencias, parámetros de bases y mapas externos. Produce las filas nuevas en la misma parametrización. Un nivel nuevo, dato de dominio inválido, predictor ausente o extrapolación se clasifica fuera de F1-C.
- **F3 (covarianzas).** Para `Z_J = Q₁ T`, la covarianza clásica reducida es `σ² T⁻¹ T⁻ᵀ`. La familia HC tiene forma `T⁻¹ [Q₁′ diag(ω) Q₁] T⁻ᵀ`; e, h, n, r y df permiten definir los pesos y sus estados conforme a cada método posterior. Aplicar resoluciones triangulares. Para una fila estimable con coordenadas `c*_J`, usar la forma cuadrática reducida. Al exportar a unidades originales, multiplicar cada eje por `D_J⁻¹` y mapear a posiciones originales. Las covarianzas de la solución particular se identifican como tales, sin ofrecer inferencia individual para coeficientes no identificables. En diseños regulares la validación coteja la forma clásica contra una referencia; las reglas HC0–HC4 pertenecen a F3.
- **F3 (bloques).** Recibe y e IDs iguales y en el mismo orden, representación de columna de ambos ajustes, rangos, grados de libertad y estados de RSS y varianza residual. Consume la comparación de la sección 9, que distingue inclusión D65, incremento geométrico, corrección por desviación, diferencia efectiva y disponibilidad del denominador. Un cero certificado con rango creciente puede habilitar el numerador. F3 fija las reglas de inferencia y sus márgenes.
- **F4 (diagnósticos).** Recibe ajustados, residuos, df, geometría e IDs analíticos. Usa el orden diagnóstico y huecos recibidos de F1-B. Un reajuste sobre el mismo diseño puede usar la misma representación QR; las réplicas, ordenación y validación de supuestos quedan fuera de F1-C.
- **F5 (influencia y predicción).** Recibe leverage obtenible del QR, residuos, rango, df e IDs; los reajustes por borrado pueden cambiar rango. Separa la disponibilidad de predictores de la estimabilidad de perfiles y emplea la evaluación puntual e inferencia de F3. Conserva la distinción C9 entre IC HC de la media e intervalo individual clásico.

## 7. Salida del ajuste

`.saraRegressionFit(X, y, original_id)` se define en `R/regression-ols.R`. Las listas base son internas.

| Estado general | Campos disponibles |
|---|---|
| `invalid_input` | `code`, `field` y `column` según el esquema de validación reutilizado. Se distingue formato inválido de dimensiones no coincidentes. |
| `empty_sample` | `n`, `p`, `original_id`, `y`, nombres de columnas y tolerancia. Rango y df cero, ajustados y residuos vacíos, RSS y sigma2 ausentes, `inference_basis$status = "no_fit"`. |
| `numerical_failure` | Identidad, dimensiones y respuesta ya validadas, `code` y detalle de factorización o proyección. |
| `ok` | Identidad, respuesta y dimensiones, más la geometría y los resultados de la tabla siguiente. |

| Componente | Campos y orden |
|---|---|
| Geometría efectiva | `rank`, `pivot`, `retained`, `discarded`, `qr` compacto (NULL con rango cero), `triangular` y `retained_rows` en orden pivote. Las r primeras coordenadas de Q definen el espacio columna. `row_space` es `zero`, `full` o `basis`. `row_basis` tiene p filas en orden original y r columnas, salvo `full` que usa identidad implícita. |
| Escalas y coeficientes | `scales$max_abs`, `scales$l2`, `gamma` normalizada, `beta_reference` en unidades originales, `reference_alias`, `null_columns` e `identifiable` de longitud p, todo en orden original. En un ajuste válido, `identifiable` es lógico según D63 e `identification_status` vale `evaluated`. Consultar la fila unitaria original con `.saraRegressionEvaluate` para obtener su estimación certificada y su disponibilidad. La solución de referencia conserva la convención de alias y se distingue de esa estimación. |
| Resultados observables | `fitted` y `residuals` en orden de `original_id`, `rss`, `df_residual` y `sigma2`. El valor ausente se acompaña de `availability` con `status` y `reason` para cada resultado o elemento. `out_of_range` distingue desbordamiento, subdesbordamiento a cero o fallo aritmético. `precision_insufficient` señala que no se certificó una magnitud. Las pérdidas históricas de escalado y la ausencia de df conservan sus códigos. |
| Base inferencial | `inference_basis` incluye estado, df, sigma2, constancia de y, residuo calculado cero, perfección práctica, error hacia atrás y tolerancia D64. `available` indica disponibilidad de la base residual, sujeta al procedimiento de F3. |
| Representación escalada | En `scaled`, multiplicar conceptualmente `effects` y `residuals` por `2^response_exponent`, y `gamma` por `2^gamma_exponent`. RSS se representa como `rss_sumsq * (rss_scale * 2^response_exponent)^2`. Con rango cero, `effects` está vacío. Los estados de disponibilidad y pérdidas se conservan también al consumir esta representación. Los residuos recuperados fuera de la escala de trabajo se leen de `residuals` en los índices de `diagnostics$response_residual_recovered`. La representación escalada de la solución es diagnóstica cuando su disponibilidad señala pérdida de precisión. |
| Diagnósticos | Pivotes relativos, márgenes respecto a τ, pivotes posteriores al primer descarte que superen τ, norma de R descartada, condición recíproca triangular, errores de ortogonalidad y de reconstrucción, pérdidas por columna e índices afectados por el escalado de respuesta o de la resolución. |

El ajuste usa `qr.qty` y `qr.qy` con coordenadas retenidas y complementarias, `backsolve` para la solución particular y `rcond` triangular para el diagnóstico. Verifica la base fila mediante error de ortogonalidad y recuperación de las mismas filas de R, con presupuesto de aritmética finita proporcional a `eps * max(p,r)`. La norma de las coordenadas complementarias da RSS, equivalente a la de los residuos reconstruidos por la ortogonalidad de Q. Los casos rango cero y saturación resuelven la proyección por dimensión. La escala de respuesta se ajusta por potencias de dos cuando su mayor exponente queda fuera de [−900, 900], con intento sin escalado si el cambio pierde información y la aritmética lo permite. La materialización de coeficientes, RSS y varianza usa mantisas y exponentes antes del último producto. Una pérdida persistente de respuesta se registra. Las filas nulas en el diseño retenido recuperan el residuo original por identidad. Si persiste una pérdida que impide distinguir un residuo nulo de uno perdido, el motor declara indeterminación y marca los resultados afectados como no disponibles. En diseños con dinámica extrema, el redondeo de la proyección cerca del mayor double puede afectar a su representabilidad.

## 8. Consultas de estimabilidad y evaluación (D63)

Ambas funciones reciben el resultado interno de `.saraRegressionFit` y `L` de tipo integer o double base. Una consulta vectorial cuenta como una fila, incluso si `p = 0`. La matriz de consultas puede tener cero filas y debe tener p columnas. Una forma inválida devuelve `invalid_input` para el lote. Para una forma válida, el lote tiene `status = "ok"` y `rows` es una lista en orden de entrada. Una fila con un valor no finito se marca `invalid_input` individualmente. Un ajuste vacío o un fallo numérico de ajuste da `no_fit` para las filas válidas.

Cada fila tiene `status`, `estimable`, `distance`, `margin` (tolerancia menos distancia) y `coordinates` para las filas admitidas. La fila exactamente nula tiene distancia cero en todo ajuste válido. En rango cero toda fila no nula tiene distancia uno. En rango completo el proyector fila es la identidad. Para el resto, se usa la base fila efectiva obtenida de las direcciones aceptadas por el QR.

`coordinates$direction` es el vector unitario normalizado de trabajo para calcular la distancia, o cero para la consulta nula. `magnitude` describe su magnitud original en coordenadas normalizadas. `projected` contiene todas las coordenadas normalizadas de la proyección en orden original y `retained` contiene las de J en orden pivote. Cada una de estas tres representaciones escaladas usa `mantissa * 2^exponent` por componente. Para inferencia, F3 recibirá `retained`, el bloque triangular y el estado de disponibilidad del ajuste.

La evaluación añade `value`, `value_status` y `value_reason` a cada fila. La aritmética de pares binarios conserva exponentes fuera del rango de double hasta materializar el valor puntual. La suma compensada conserva sumandos pequeños frente a cancelaciones de términos grandes. Se mantiene la proyección geométrica para admitir la fila, aunque el valor no sea representable (`out_of_range`) o falte precisión (`precision_insufficient` o el estado específico de pérdida de escala). Una consulta geométricamente estimable conserva ese indicador.

Se registra `response_transform_loss` si una entrada no nula desaparece de ambas componentes reconstruidas mediante reflectores, además de las pérdidas de escalado ya registradas. En saturación, se comprueba la reconstrucción de las coordenadas QR y se conservan los ajustados por identidad. Las pérdidas de respuesta no recuperadas bloquean el uso puntual de la solución particular. La resolución triangular puede perder una coordenada de su lado derecho aunque se conserven los efectos QR. Se marcan los coeficientes de referencia afectados por las dependencias de T. Las consultas que los requieren pueden usar la forma dual `(T⁻ᵀ c*_J)′(Q₁′y)` para las coordenadas certificadas de la sección 12. Los valores ausentes no se sustituyen por cero. La comprobación local de la sección 11 también verifica efectos de cancelación cuando la reconstrucción global parece estable.

## 9. Comparación efectiva (D65–D70)

Los argumentos son dos resultados internos de ajuste. Requiere la misma secuencia de IDs y la respuesta numéricamente idéntica en ese orden. Las entradas incompatibles tienen `sample_mismatch` o `response_mismatch`. Los ajustes vacíos o fallidos dan `no_fit`.

### Espacios y cantidades

Sean `R` y `C` los espacios de las columnas originales retenidas por los QR reducido y completo. Con el proyector `P_C`, se forma el reducido proyectado `V=P_C R`. Cuando conserva dimensión, `G=C∩V⊥` tiene dimensión `r_C−r_R`. La distancia de inclusión D65 sigue siendo la mayor singular de las coordenadas de la base reducida fuera del completo, con tolerancia inclusiva `1e-7`. La SVD mide únicamente la norma de operador. El rango ya está fijado por cada QR. `nested` comunica el corte y `nesting_status` distingue inclusión exacta certificada, desviación aproximada identificada e inclusión sin certificado exacto. Los espacios vacío y saturado conservan sus identidades.

- `g=||P_G y||²` es la mejora frente al reducido proyectado. Se devuelve como `geometry_rss` con resolución, estado, pares binarios y recinto propios.
- `b=y′(P_V−P_R)y` corrige el desplazamiento del reducido. Se devuelve como `rss_correction` cuando se resuelve, con sus partes y su recinto incluso si falta una estimación puntual.
- `ΔRSS=g+b` es la diferencia con signo de las RSS efectivas. Se obtiene al escribir `RSS_R−RSS_C=y′(P_C−P_R)y` y `P_C=P_G+P_V`. Se devuelve mediante `rss_difference_effective`, sus estados y su recinto. `delta_rss` es el incremento para inclusión exacta certificada, sujeto además al cotejo aritmético aplicable. La salida expone los tres valores por separado.

### Verificación de magnitudes

La ruta general construye una base candidata `W` del complemento con QR del solapamiento. Comprueba en norma de Frobenius su ortogonalidad interna y sus fugas fuera de `C` y hacia `R` o `V` contra las cotas independientes del ajuste. Si `d` acota la desviación, la menor singular de la proyección de una base ortonormal de `R` sobre `C` es al menos `sqrt(1−d²)`. Esto acota la fuga hacia `V`. Si `d` puede llegar a uno, la dimensión proyectada requiere otra evidencia. La normalización polar de `W` y la alineación con una base ortonormal de `G` acotan el error de base antes de aplicar la respuesta. El cálculo usa la respuesta original en escala binaria con un presupuesto para productos y acumulación, además del error de base multiplicado por la norma de y. Las cotas del ajuste incorporan el error de normalización y la verificación triangular de la sección 11.

La pertenencia exacta se acredita por dimensión y soporte coordenado, o por correspondencia de las columnas retenidas con proporcionalidad comprobada mediante productos exactos. Para incrementos ortogonales se usa el numerador expandido `x′y` antes de medir su amplitud y la energía `(x′y)²/(x′x)`. La ortogonalidad se verifica con productos exactos. Si `C` es coordenado y las columnas reducidas proyectadas tienen soportes disjuntos, se seleccionan filas y se obtienen los residuos incrementales por `(yD−xS)/D`, con `D=x′x` y `S=x′y`. Las filas libres contribuyen por copia. El numerador se cancela en expansión antes de formar la energía. Se preserva un cero algebraico, incluso cuando había ruido de reflectores en el ajuste.

Para esos soportes, si también son disjuntos fuera de `C`, la contribución a `b` es `[D_o S_i²−D_i(2 S_i S_o+S_o²)]/[D_i(D_i+D_o)]`, con subíndices interior y exterior. Esta identidad es la diferencia entre las dos energías de proyección de la columna, expandida antes de dividir. Con dos rectas del mismo rango se usa la diferencia de sus cocientes con un denominador común. En la vía general se comunica el recinto `|b| ≤ d ||y||²`, pues la norma de operador de `P_V−P_R` es el seno del mayor ángulo principal. Una cota amplia puede dejar `b` o la diferencia efectiva sin valor materializado.

### Presupuestos, estados y consumo

Para amplitud calculada `a` y cota `B`, se devuelve un recinto ensanchado que cubre `[max(0,a−B)²,(a+B)²]`. Un positivo exige `B<a/32`, el margen técnico de energía residual de la sección 11. El cero requiere identidad o numeradores nulos en expansión. Si cero sigue dentro de un recinto sin prueba de identidad, se devuelve `precision_insufficient`. Para diferencias con signo se aplica el margen puntual existente `radio<|centro|/16`. La ruta de expansiones usa `16 eps` en la amplitud y `32 eps` sobre la suma de magnitudes en `b`. Los extremos se ensanchan en `16 eps` sobre las magnitudes implicadas. El QR de verificación usa `γ_(8 max(n,r)+32)` para productos, normas y combinaciones, con piso de subnormales en la escala de trabajo. Estos presupuestos son técnicos.

Las partes binarias permanecen escaladas hasta restaurarlas. Se distinguen `certified_zero`, `resolved`, `precision_insufficient`, `underflow`, `overflow`, `representation_uncertain` y la incompatibilidad de la comparación. Los positivos subnormales se conservan. Una expansión diádica exacta resuelve empates de representación. Si el recinto cruza el límite y carece de certificado exacto, la representación queda indeterminada.

`rss`, `rss_difference_raw`, `rss_difference_scaled` y sus signos se conservan como diagnóstico. El cotejo aritmético mantiene `64 eps max(1,n,r_C) ||y||²` y mide la distancia del valor crudo escalado al recinto de la diferencia efectiva. `rss_relative_discrepancy` registra además la discrepancia con el centro. `rss_negative_roundoff` requiere partes de RSS utilizables, compatibilidad aritmética dentro del presupuesto e inclusión exacta. La resta negativa no anula una mejora validada. RSS sin resolución y efectos de trabajo con pérdida quedan como diagnósticos. La vía independiente que usa y y los espacios originales puede acreditar el incremento con RSS desbordados o no resueltos, aun con pérdidas de respuesta o de resolución triangular en el ajuste. Se conservan las disponibilidades, el motivo de pérdida geométrica por normalización y los diagnósticos del ajuste.

`correction_relevance` distingue cero certificado, cambio de signo, dominancia, corrección contenida en la incertidumbre de la ganancia, corrección no nula e indeterminación. `within_gain_uncertainty` es un diagnóstico aritmético. Para F3, `hierarchical_numerator_eligible` exige inclusión exacta, incremento positivo de rango y magnitud disponible. `residual_denominator_available` exige grados de libertad y varianza positiva representable. `hierarchical_eligible` reúne estos requisitos mínimos y conserva el diagnóstico D64 por separado. Una regla que habilite anidamiento aproximado requiere aprobación metodológica. Se propone para revisión exigir `sup|b|+radio(g) ≤ η_F3 inf(g)`, con `inf(g)>0`, signo efectivo acreditado y `η_F3` ratificado para cada uso. La adecuación de márgenes y el coste de la verificación quedan en seguimiento.

### Materialización de la comparación

Una geometría internamente resuelta puede carecer de valor disponible.
Conservar los recintos y las partes binarias. Para cada incremento
ortogonal y cada corrección con signo, `.saraOlsEnergyTerm` conserva
numerador y divisor expandidos. Los divisores proceden de normas
cuadradas positivas, sus productos o la unidad. Si todos los términos
admiten expansión diádica exacta, la ganancia puede restaurarse directamente.

En la vía de intervalo, comparar estado y motivo de los extremos y el
centro. Su desacuerdo de rango implica `representation_uncertain`. Si son
representables y alguno está por debajo del mínimo normal en módulo,
exigir la misma celda o fracciones completas que la acrediten. También
rige al pasar del mayor subnormal al mínimo normal. Para resolver una
ambigüedad, sumar `N/D + n/d = (Nd+nD)/(Dd)` en expansión o sumar
numeradores manteniendo el divisor común. Con `m = 2^-1074`, comparar
el módulo con `(k+1/2)m` por productos cruzados, desempatar al par y
restaurar el signo. Un no nulo redondeado a cero da `underflow`. Sin
evidencia suficiente, dejar el valor ausente y bloquear su uso.
No se promete redondeo exacto universal de resultados normales.

La suma efectiva tiene recinto y materialización propios. Se suman
magnitudes internas antes de redondear. Una corrección idénticamente
nula transmite g. Una ganancia cero certificada admite lista vacía, pero
la ausencia de certificado en cualquier sumando impide construir la
fracción conjunta. Véase INFO-01 de 5i en el [seguimiento](PHASE_F1C_CLOSURE_1.1.0.md#límites-y-seguimiento).

| Cantidad | Lectura exigida al consumidor |
|---|---|
| Ganancia | `geometry_resolution`, `geometry_rss`, `geometry_status` y `geometry_reason`. |
| Corrección y diferencia | `rss_correction` y `rss_difference_effective`, cada una con sus campos `_status` y `_reason` y su recinto. |
| Incremento jerárquico | `delta_rss`, `delta_status`, `delta_reason`, `hierarchical_numerator_eligible`, `residual_denominator_available` y `hierarchical_eligible`. |

Los anidamientos aproximados permanecen bloqueados incluso si g, b y
su suma están disponibles. No sustituir ausencias por cero. En tiny46
la pendiente 2^-46 y la consulta unitaria quedan protegidas por
`precision_insufficient`, mientras g y delta valen exactamente 10·2^-92.
Esa ganancia no determina el signo de la pendiente.

## 10. Plan por lotes

**F1-C.1.** Motor puro, geometría efectiva y pruebas focalizadas en `R/regression-ols.R` y `tests/testthat/test-regression-ols.R`. [Evidencia](../REPORT.md#f1-c1--motor-ols-con-qr)

**F1-C.2.** Identificabilidad, estimabilidad y evaluación puntual D63 en `R/regression-estimability.R`. Comparación efectiva D65 en `R/regression-compare.R`. [Evidencia focalizada](../REPORT.md#f1-c2--estimabilidad-y-comparación-efectiva)

**F1-C.3–F1-C.6.** La [matriz de aceptación](F1C_ACCEPTANCE_1.1.0.md)
conserva los criterios iniciales, la adjudicación de espacios efectivos
D71 y la revalidación exhaustiva final. El [acta](PHASE_F1C_CLOSURE_1.1.0.md)
registra los fallos históricos, la resolución de cada hallazgo y la
aceptación definitiva en R puro. La cualificación nativa queda en F8.

## 11. Resolución por componente (D72 y D74)

La factorización conserva DGEQP3, los pivotes D62 y los espacios efectivos.
La exactitud local se examina para el diseño original restringido a las
columnas retenidas J. La estabilidad global del ajuste y D64 se conservan
como diagnósticos. La norma de y sola tiene poca información acerca de un
residuo pequeño.

La ruta QR calcula primero los resultados de trabajo habituales. Con
`A = X_J D_J⁻¹` y la base delgada U obtenida del QR, verifica en norma
de Frobenius la discrepancia `A − U T` y `U′U − I`. Los presupuestos
incluyen el redondeo de productos y diferencias y el de las dos
divisiones de normalización. La resolución triangular con diagonal
`abs(diag(T))` y entradas superiores `−abs(T_ij)` permite acotar
`||T⁻¹||₂` verificando el residuo del solve positivo. Si no se acredita
una cota inferior positiva de `σ_min(A)`, solo se certifican las
identidades algebraicas o las magnitudes recuperadas por otra ruta.

La discrepancia y la cota singular delimitan el cambio de proyector.
Se verifica la acción de la base sobre y en escala binaria y se compara por
fila con los ajustados y residuos QR. La norma del desacuerdo entre
`A γ` y la proyección, con su error aritmético, acota incertidumbre de la
solución triangular. Las filas fuera del soporte conservan e=y. Si el
espacio contiene un eje coordenado, su ajustado es y y su residuo es
cero por identidad. Esta regla usa el soporte del diseño original.
Se requiere un margen de resolución `error < |valor| / 16`. La energía
residual se certifica en amplitud con `error < ||e||₂ / 32`. El presupuesto
en amplitud no depende de la resta de RSS ni cambia D64. La restauración
de RSS y de sigma² usa exponentes separados, con códigos de representación
independientes.

Desde F1-C.5f-B el radio de amplitud QR incorpora la acumulación de
cuadrados escalados y la formación de ambas normas, aunque coincidan.
Con filas estructurales se usa la escala del residuo conocido. Cerca
de los límites de representación se conservan expansiones de la energía
estructural, disjunta o acreditada por proyección. Los puntos medios se
comparan por productos cruzados antes de redondear al par, separadamente
para RSS y sigma². Sin términos exactos se protege la magnitud cuando
los extremos del recinto discrepan sobre el rango o el valor subnormal.
En comparación se escalan solo mantisas activas. Con una columna común
a y una adicional x, la identidad `(a′a)(x′y) = (a′x)(a′y)` verificada
por expansión permite certificar mejora cero con respuesta subnormal.

Si los soportes de las columnas retenidas son disjuntos, se verifica o
recupera selectivamente cada componente con una fórmula analítica del
mismo espacio. Para una columna x, se calculan `D=x′x` y `S=x′y`,
el ajustado es `x S/D` y el residuo se obtiene de `(yD−xS)/D`.
Las expansiones conservan hasta el final los residuos de productos y sumas,
y llevan los exponentes por separado. La ruta recupera incluso un residuo
inferior a un ULP del ajustado que se materializa. En diseños solapados
sin certificado se mantienen disponibles las magnitudes que sí lo tienen.

`resolution` registra `resolved`, `certified_zero`,
`precision_insufficient` o `not_applicable` por componente. Una
cantidad resuelta internamente puede dar `out_of_range` en la
representación original. Un valor no resuelto es ausente en la salida.
`inference_basis$status = "precision_loss"` bloquea el uso de la varianza
residual afectada. `residual_zero` puede ser indeterminado o ser falso por
una fila de residuo positivo conocida aun cuando la energía total sea
incierta. D64 puede seguir disponible como diagnóstico global.

Cuando existen, `scaled$gamma_parts`, `scaled$residual_parts` y
`scaled$rss_parts` son las partes binarias corregidas. Las cantidades QR
de trabajo anteriores conservan valor diagnóstico. Consultas que requieren
un coeficiente no resuelto o cuyo perfil recuperado en rango deficiente
puede estar dominado por error de proyección se marcan
`precision_insufficient`. La pertenencia geométrica D63 se conserva.
La comparación verifica el incremento de forma independiente según la
sección 9 y conserva las pérdidas de los ajustes como diagnósticos. F3 necesita comprobar los estados de RSS,
sigma² y de las funciones. F4 necesita los estados de cada residuo y
ajustado. F5 necesita estimabilidad junto con la disponibilidad puntual
y de la base requerida. Ninguno debe consumir aproximaciones de trabajo
como si estuvieran certificadas.

### Certificación por reconstrucción exacta

Cuando la cota QR deja alguna magnitud sin resolver, el motor puede
proponer coeficientes diádicos en unidades originales y verificar la
proyección. La ruta conserva la independencia acreditada de las
columnas retenidas y exige ausencia de pérdidas registradas. El
intervalo usado para escoger una retícula de búsqueda limita su
cobertura. La certificación depende de la igualdad exacta del residuo
con `y−X_J β_J` y de `X_J′e=0`, calculadas con expansiones de
productos. Estos dos hechos identifican la proyección única del espacio
efectivo, con el mismo pivote y rango. Si y se apoya fuera del soporte
de `X_J`, la ortogonalidad se acredita por identidad estructural.

F1-C.5f-A añade un segundo intento si falla la propuesta diádica.
El campo interno `scaled$beta_certificate` representa el numerador
binario b y un denominador común d positivo, con d=1 para la primera
vía. Se buscan impares hasta 1023 sobre las mantisas con 16 bits
fraccionarios y se conservan las hipótesis nulas de la retícula.
Solo se acepta si cada producto escalar de las columnas originales
retenidas con `d y − X_J b_J` da una expansión vacía. El filtro
de candidatos limita el coste y la cobertura. Nunca decide igualdad.

Las expansiones acreditan separadamente coeficientes, ajustados,
residuos y RSS, con materialización final en unidades originales.
Se acumulan los cuadrados de los numeradores residuales antes de
dividir por d² o por d² multiplicado por los grados de libertad.
En rango completo el contraste se acumula sobre b antes de dividir
por d. La comparación usa el soporte del numerador certificado.
La división corregida puede conservar el estado previo de sigma²
como valor provisional hasta verificar la frontera de representación. Los residuos exactos permiten distinguir ajuste
perfecto, casi perfecto y componente nulo con RSS positiva. Cuando
la propuesta se rechaza, siguen vigentes los estados y las cotas QR
anteriores. La ruta disjunta conserva prioridad.

El certificado interno de coeficientes permite evaluar una función
de rango completo sobre `L′β` en expansión tras comprobar
estimabilidad. La proyección de fila sigue rigiendo el rango
deficiente. En una comparación de inclusión exacta certificada,
si el soporte de los coeficientes activos del completo queda en las
columnas compartidas con el reducido, ambas proyecciones coinciden.
Se certifica g=0 con b=0 aun con varianza residual positiva. Los
anidamientos aproximados conservan su tratamiento e inelegibilidad.

## 12. Productos y propagación (D72–D75)

El producto de dos partes binarias se separa en producto redondeado y
residuo exacto de multiplicación mediante Split y TwoProduct sobre
mantisas acotadas. Ambos términos conservan el exponente del producto.
En la proyección fila se conservan expansiones entre V′ y V y hasta el
producto escalar puntual. Los términos con el mismo divisor de escala
se acumulan antes de dividir. Para otros divisores se corrige el cociente
con el residuo calculado en expansión. Si el resto no es cero, su cota
se propaga a la disponibilidad. Una reducción a escala común se usa
solo si los exponentes comparten un intervalo con retícula normal
segura. Con extremos más separados se conserva una expansión con
exponentes independientes. La materialización puntual comprueba
empates subnormales y el umbral de desbordamiento al final.

Las dos divisiones de normalización verifican por separado las entradas
subnormales mediante productos con residuo. Ante una pérdida constatada,
el soporte del diseño original determina qué columnas y filas pueden
verse afectadas. Se recuperan columnas aisladas por la proyección directa
de la sección 11. En un bloque acoplado, las magnitudes expuestas al dato
perdido se protegen y un bloque independiente mantiene sus estados. El
espacio fila para la decisión D63 sigue siendo el fijado por el QR.
Cuando la pertenencia se puede decidir y el valor sigue incierto, se
conserva `estimable = TRUE`. Las aproximaciones bajo una proyección no
certificada quedan fuera del cálculo puntual de salida.

Las pérdidas registradas al escalar y aplicar reflectores conservan
los motivos específicos. Una pérdida de RHS admite la forma dual si
la coordenada es aislada en T con pivote ±1 y su efecto se verificó como
copia con signo de la respuesta en el eje del diseño original. Las
coordenadas acopladas con efectos inciertos quedan con
`precision_insufficient`. El valor puntual comprueba la cota de error
de coeficientes del ajuste y la de la proyección fila, además del
residuo del cociente. Un cero estructural o de coeficientes certificados
se distingue de una cancelación numérica en `value_resolution`.
Las partes recuperadas tienen precedencia sobre los valores QR
diagnósticos. Con pérdida en un subespacio columna necesario para
comparar, la comparación queda sin resultado certificado. El criterio
de ganancia y el anidamiento aproximado se describen en la sección 9.

En rango deficiente, la incertidumbre de la proyección se aplica a
todos los coeficientes pertinentes y sus radios, incluidas las
coordenadas que la proyección almacenada deja en cero. Un bloque
separado tanto en X como en las filas retenidas puede acreditar el
cero por respuesta nula o solución nula certificada. Para una sola
columna descartada y rango hasta cuatro, un refinamiento acotado
puede verificar la dirección nula por menores y comprobarla en
todas las filas originales. La solución particular procede del
certificado anterior o, en saturación sobre el soporte, de la identidad
exacta en esas filas. Se exige resolución del punto frente al diseño
original y frente a las filas retenidas del QR, con numeradores
exactamente nulos en ambos para certificar cero. Sin prueba suficiente
se conserva la estimabilidad y se protege el punto. Este refinamiento
mantiene el rango, la base y la decisión geométrica D63.

D75 comprueba estructura una vez por llamada de estimabilidad o
comparación. Se verifican tamaños, rango, pivote, factores, bases,
campos requeridos y coherencia de los estados con valores ausentes
y representados. Se verifica también la concordancia entre el gamma
disponible y sus partes internas. `invalid_fit` identifica un ajuste
malformado. Una consulta inválida dentro de un lote recibe su propio
estado. La validación no recalcula la factorización ni autentica
un objeto coherentemente manipulado en varios campos. En F1-C.5f-B se
comprueba el formato LAPACK, con rango estructural entero min(n,p),
pivote, matriz empaquetada y reflectores finitos, dimensiones y
concordancia con las filas retenidas y el triangular. El prefijo D62
sigue fijando el rango efectivo. Para rango cero el ajuste carece de QR.

Los márgenes locales de la sección 11 y de esta evaluación, incluidos
1/16 para magnitudes puntuales y 1/32 para amplitudes, no son tolerancias de precisión
inferencial. F1-C.5e revisó su alcance y detectó limitaciones
documentadas en el [informe](../REPORT.md#f1-c5f-a--certificación-de-proyecciones-y-ceros-ordinarios). F3 necesita comprobar
disponibilidad de coeficientes, estimaciones y varianza antes de usarlos.
F4 consume ajustados y residuos disponibles por fila. F5 conserva por
separado estado de estimabilidad, valor puntual y disponibilidad de la
base inferencial.
