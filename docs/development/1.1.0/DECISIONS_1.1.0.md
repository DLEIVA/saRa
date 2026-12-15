# Decisiones de saRa 1.1.0

## Actualización vigente · 15 de diciembre de 2026

Ratificación del mantenedor del 15 de diciembre de 2026: R1-R6 revisadas y autorización de F2-B.2 y F2-B.3 en R puro.

Véase el [cierre R de F2-B.1 y contrato revisado](PHASE_F2B1_R_CLOSURE_1.1.0.md).

Las decisiones tecnológicas revisadas allí documentadas
prevalecen sobre las formulaciones anteriores incompatibles.
Se conservan los requisitos metodológicos y las obligaciones
de aceptación no modificados expresamente.

Las secciones siguientes conservan la trazabilidad del
diseño anterior y deben interpretarse conforme a esta
actualización.

## Ratificación del 11 de diciembre de 2026

| ID | Decisión aprobada | Aplicación |
|---|---|---|
| E1 | Arquitectura modular con núcleo estadístico independiente de jamovi. | [Arquitectura](ARCHITECTURE_1.1.0.md) |
| E2 | Varias transformaciones por covariable y su incorporación progresiva por bloques. | [C2](SPECIFICATION_1.1.0.md#c2-constructor-de-modelos), F1-A y F2 |
| E3 | Estandarización inicial restringida a coeficientes de interpretación inequívoca. | [C3](SPECIFICATION_1.1.0.md#c3-ajuste-e-inferencia), F3 |
| E4 | Harrison–McCabe histórico inicialmente. Evaluar otra calibración en F4. | [C4](SPECIFICATION_1.1.0.md#c4-diagnósticos), F4 |
| E5 | Bootstrap DW propuesto, sujeto a validación estadística. | [C5](SPECIFICATION_1.1.0.md#c5-durbinwatson-y-simulaciones), F4 |
| E6 | C9 completo, con predicción media e individual. | [C9](SPECIFICATION_1.1.0.md#c9-predicciones), F5 y F6 |
| E7 | car, lmtest y sandwich inicialmente como referencias de validación. | [C7](SPECIFICATION_1.1.0.md#c7-dependencias), F3 y F4 |
| E8 | F1-A como prueba temprana de viabilidad nativa. | [F1-A](TASKS_1.1.0.md#f1-a-viabilidad-nativa-temprana) |
| E9 | 56 horas personales programadas y revisión de la fecha de publicación al cerrar F2. | [Plan y calendario](ROADMAP_1.1.0.md) |
| E10 | Documentación y planificación de 1.1.0 autorizadas. | [Estado y autorizaciones](STATUS_1.1.0.md) |

## Decisiones del cierre F1-A

Conservar IDs explícitos y estables de términos y bloques. Usar provisionalmente
Array/Group para perfiles de casos nuevos y generalizar el esquema a múltiples
predictores. Conservar Output como mecanismo público de guardado y
`weightsSupport: 'none'`. Se mantiene C1–C9. La reordenación en una acción
queda como mejora por evaluar en F2/F6. [Cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md)

## Decisiones D11–D60 del 11 de diciembre de 2026

Fuente: `DECISIONES_D11_D60.md` del expediente externo `saRa_expediente_20261211`
sobre `f29038a`. Se conservan los 50 IDs ratificados. Los identificadores
E1–E10 y F1A-01–03 conservan su propio ámbito. D51–D60 sustituyen la
política pendiente del contrato experimental F1-C. Se preserva C1–C9.

### Diseño funcional · C2/C3/C8/C9

Aplicación en [Especificación](SPECIFICATION_1.1.0.md#c2-constructor-de-modelos) y F2-A0.

| ID | Decisión ratificada |
|---|---|
| D11 | GUI fiel a la regresión lineal de jamovi. |
| D12 | Tablas, gráficos, notas y formatos estadísticos nativos. |
| D13 | Constructor dinámico con múltiples covariables, factores y transformaciones. |
| D14 | Marginalidad automática por defecto. |
| D15 | Interacciones completas entre componentes de bases polinómicas y spline. |
| D16 | Identificar términos añadidos automáticamente. |
| D17 | Reordenar bloques en una única acción. |
| D18 | Comparación numérica obligatoria con jmv::linReg para funcionalidades equivalentes. |
| D19 | Interfaz sencilla por defecto y opciones avanzadas desplegables. |
| D20 | Añadir dependencias jerárquicas al bloque actual sin alterar silenciosamente bloques anteriores. |
| D21 | Permitir modelos restringidos deliberados en modalidad avanzada con advertencias. |
| D22 | Controlar eliminación de términos con dependencias. |
| D23 | Diferenciar contrastes de coeficientes, términos, predictores y bloques. |
| D24 | Conservar parametrización de polinomios y splines para predicción. |
| D25 | F2-A0: diseño y aceptación previa del constructor. |

### Preparación de datos · C1/C9

Aplicación en [Contrato F1-B](ARCHITECTURE_1.1.0.md#contrato-f1-b) y [aceptación](VALIDATION_1.1.0.md#aceptación-productiva-de-f1-b).

| ID | Decisión ratificada |
|---|---|
| D26 | Diferenciar muestra original, activa, válida, analítica y potencialmente predecible. |
| D27 | Muestra común por todos los términos efectivos, incluidos automáticos. |
| D28 | Separar identidad original, posición runtime, posición analítica y etiqueta de caso. |
| D29 | Motivos múltiples y resumen no solapado. |
| D30 | Tabla opcional de información de muestra en Model Fit. |
| D31 | Ausencias de etiquetas u ordenación exclusivamente auxiliar no excluyen del OLS. |
| D32 | Preservar información para diagnósticos que respeten huecos originales. |
| D33 | Disponibilidad de predictores no equivale a estimabilidad efectiva. |
| D34 | 24 escenarios F1-B con oráculos independientes. |
| D35 | Separar duplicidad conceptual y deficiencia de rango numérica. |

### Motor OLS · C3/C9

Aplicación en [Política F1-C](ARCHITECTURE_1.1.0.md#política-numérica-de-f1-c) y [aceptación](VALIDATION_1.1.0.md#aceptación-productiva-de-f1-c).

| ID | Decisión ratificada |
|---|---|
| D36 | Motor independiente de GUI y constructor. |
| D37 | QR con pivoteo; evitar inversión directa de X'X. |
| D38 | Validar rango y tolerancia con escalado y colinealidad. |
| D39 | Mantener ajuste deficiente de rango cuando sea posible. |
| D40 | Distinguir alias, coeficientes identificables y parametrización de referencia. |
| D41 | Grados de libertad residuales N menos rango efectivo. |
| D42 | Comprobar estimabilidad de contrastes lineales. |
| D43 | Comprobar estimabilidad de predicciones nuevas. |
| D44 | Conservar ajustados y residuos válidos aunque no todos los coeficientes sean identificables. |
| D45 | 1e-7 como tolerancia inicial, sujeta a validación. |
| D46 | No exponer inicialmente controles manuales de tolerancia. |
| D47 | Diferenciar ajuste posible de inferencia disponible. |
| D48 | Validar invariancia ante parametrizaciones equivalentes y permutaciones de columnas. |
| D49 | Usar rango efectivo para grados de libertad de comparaciones de bloques. |
| D50 | 32 escenarios con oráculos analíticos y numéricos independientes. |

### Política numérica · C3/C9

Aplicación en [Política F1-C](ARCHITECTURE_1.1.0.md#política-numérica-de-f1-c), F3 y F5.

| ID | Decisión ratificada |
|---|---|
| D51 | Normalizar internamente columnas antes de QR. |
| D52 | Factores de escala seguros, sin desbordamientos ni divisiones por cero. |
| D53 | No centrar automáticamente columnas. |
| D54 | Recuperar coeficientes y covarianzas clásicas y robustas en unidades originales. |
| D55 | Evaluar estimabilidad en coordenadas normalizadas. |
| D56 | SVD normalizada como oráculo independiente. |
| D57 | Coherencia entre rango del ajuste y espacio estimable. |
| D58 | Escalado transparente, distinto de coeficientes estandarizados. |
| D59 | Incorporar experimentos de escalado y estimabilidad como pruebas de regresión numérica. |
| D60 | Mantener 1e-7 provisional hasta validación productiva de F1-C. |

## Decisiones adicionales del 12 de diciembre de 2026

| ID | Decisión ratificada |
|---|---|
| D61 | Conservar todos los motivos de exclusión y utilizar una clasificación principal mutuamente excluyente. Precedencia: fila filtrada; predictor requerido no válido; transformación requerida no válida (F2); respuesta no válida; observación válida. Las etiquetas y las variables exclusivamente destinadas a ordenación no determinan la inclusión en OLS. |

D61 complementa D29 y se aplica al contrato F1-B.
La evaluación de transformaciones derivadas corresponde a F2.
Una respuesta no válida no impide la predicción potencial
si los predictores requeridos son válidos.

El mantenedor ratificó íntegramente P1–P4 de F1-C.0, sin observaciones.
Las tolerancias se mantienen provisionales conforme a D60.
[Correspondencia con las propuestas de F1-C.0](F1C_RATIFICATION_1.1.0.md)

| ID | Decisión ratificada |
|---|---|
| D62 | QR DGEQP3 con pivoteo sobre el diseño normalizado. Retener el prefijo consecutivo con `abs(Rjj)/abs(R11) > 1e-7` y descartar la igualdad. Auditar márgenes, condicionamiento y espacios. Usar SVD normalizada con umbral relativo al primer singular como oráculo independiente. |
| D63 | Evaluar estimabilidad mediante la distancia relativa al espacio fila efectivo en coordenadas normalizadas, con caso cero explícito y límite inclusivo `1e-7`. Evaluar las filas admitidas sobre su proyección ortogonal. Conservar la distancia y las coordenadas proyectadas para inferencia. Aplicar el mismo criterio a la identificación individual. |
| D64 | Separar residuo calculado cero de proximidad a ajuste perfecto. Usar `||e||₂/(||y||₂ + ||ŷ||₂)` con caso cero explícito y umbral diagnóstico provisional `32 * eps * max(1,n,r)`. Conservar residuos, RSS y sigma2 calculados. Distinguir saturación y ausencia de df. |
| D65 | Comprobar anidamiento efectivo con `||(I − Q_c Q_c′) Q_r||₂ ≤ 1e-7` y rango reducido ≤ rango completo bajo mismas filas e y. El espacio reducido vacío está contenido. Calcular mejora de RSS por geometría estable cuando proceda y contrastarla con las RSS. Tratar diferencias negativas compatibles con redondeo como mejora cero, conservando el valor crudo y el diagnóstico. Predeclarar el presupuesto relativo y registrar márgenes próximos al corte. |

[Contrato del motor](F1C_OLS_CONTRACT_1.1.0.md) · [Validación](F1C_ACCEPTANCE_1.1.0.md)

## Ratificación de la auditoría F1-C.4

El 12 de diciembre de 2026 el mantenedor ratificó íntegramente D66–D75,
sin observaciones. Sus antecedentes son P1–P4 de `PROPUESTAS_F1C5.md`
en el expediente `F1-C.4-20261212-4f1983c` de Dropbox. La [ratificación
de F1-C.0](F1C_RATIFICATION_1.1.0.md) conserva su propia numeración P1–P4.
Se mantienen D60 y las tolerancias y reglas de D62–D65.

| ID | Decisión ratificada | Propuesta de F1-C.4 | Aplicación |
|---|---|---|---|
| D66 | Conservar mejoras geométricas positivas verificadas. | P1 | F1-C.5c |
| D67 | Verificar la resolución de la mejora en amplitud. | P1 | F1-C.5c |
| D68 | Diferenciar cero certificado, precisión insuficiente y límites de representación. | P1 y P4 | F1-C.5a para ajuste y F1-C.5c para mejora. |
| D69 | Separar mejora geométrica y diferencia de RSS de los modelos ajustados. | P2 | F1-C.5c |
| D70 | Bloquear inferencia jerárquica cuando la desviación geométrica sea relevante. | P2 | F1-C.5c |
| D71 | Aplicar un criterio geométrico independiente de aceptación QR–SVD. | P3 | F1-C.5d |
| D72 | Certificar la resolución numérica por componente. | P4 | F1-C.5a para el ajuste OLS. |
| D73 | Compensar errores de producto además de errores de suma. | P4 | F1-C.5a en la recuperación de OLS y F1-C.5b en estimabilidad. |
| D74 | Garantizar la validez respecto al diseño original bajo la política de rango ratificada. | P4 | F1-C.5a para el ajuste y F1-C.5b para propagación completa. |
| D75 | Validar la estructura mínima de los objetos internos de ajuste. | P4 | F1-C.5b |

D66–D70 precisan la política histórica de resta negativa de D65. Un
cero requiere certificado propio. El signo crudo se conserva como
diagnóstico y el umbral geométrico de D65 se mantiene. F1-C.5c
comunica la corrección por desviación y deja la elegibilidad de
anidamientos aproximados sujeta a un criterio inferencial ratificado
en F3. Véase la [comparación efectiva](F1C_OLS_CONTRACT_1.1.0.md#9-comparación-efectiva-d65d70).

[Contrato de resolución](F1C_OLS_CONTRACT_1.1.0.md#11-resolución-por-componente-d72-y-d74)
· [Plan de ejecución](TASKS_1.1.0.md#plan-de-f1-c5-y-f1-c6)

## Aplicación al cierre F1-C.6

El mantenedor aceptó el motor con el umbral interno `1e-7` ensayado en
D59 y D71. D60 conserva su formulación histórica. La aceptación no
modifica tolerancias ni introduce una política metodológica adicional.
La regla de D65 sobre restas negativas se lee con D66–D70. El cero se
certifica por separado y la inferencia aproximada sigue bloqueada.
Los márgenes técnicos 1/16 y 1/32 no determinan precisión inferencial.
D54 transfiere covarianzas a F3 y D61 transfiere transformaciones a F2.
[Matriz final de aplicación](PHASE_F1C_CLOSURE_1.1.0.md#matriz-de-cumplimiento-d36d75)

## Ratificación de F2-A0

El 12 de diciembre de 2026 el mantenedor ratificó las 50 decisiones
D76–D125. D11–D125 suman **115 decisiones adicionales acumuladas**.
E1–E10 y C1–C9 conservan su ámbito. Se transcriben los textos de
`DECISIONES_D76_D117.md` y `F2_A0_adenda/DECISIONES_D118_D125.md`
del expediente `F2-A0-preparation-20261212`.

[Contrato consolidado](F2_BUILDER_CONTRACT_1.1.0.md) ·
[Cierre de preparación](PHASE_F2A0_CLOSURE_1.1.0.md)

### Diseño general · D76–D93

| ID | Decisión ratificada |
|---|---|
| D76 | Mantener la organización visual y el orden relativo de los paneles nativos de jamovi. |
| D77 | No incorporar un selector de pesos; conservar la advertencia de OLS sin ponderar cuando existan pesos activos. |
| D78 | Integrar las transformaciones y opciones avanzadas dentro de Model Builder. |
| D79 | Mostrar los componentes de las bases y distinguir los términos añadidos automáticamente. |
| D80 | Mostrar una previsualización de los términos que se incorporarán al modelo. |
| D81 | Permitir eliminar términos dependientes o conservar un término requerido como automático. |
| D82 | Mantener Reference Levels con codificación dummy predeterminada y evaluar la equivalencia de simple coding. |
| D83 | Agrupar Assumption Checks según el supuesto estadístico examinado. |
| D84 | Incorporar un selector de orden de observaciones para los diagnósticos de dependencia. |
| D85 | Mantener R y R² como medidas de ajuste predeterminadas. |
| D86 | Incorporar las comparaciones de modelos y la información muestral opcional dentro de Model Fit. |
| D87 | Seleccionar la covarianza clásica o robusta HC0–HC4 en Model Coefficients. |
| D88 | Crear un panel independiente de observaciones influyentes. |
| D89 | Ampliar Estimated Marginal Means para representar efectos lineales y no lineales; valorar las pendientes locales. |
| D90 | Crear un panel independiente de predicciones para observaciones existentes y perfiles nuevos. |
| D91 | Permitir seleccionar el modelo acumulado al que corresponden las predicciones y las columnas guardadas. |
| D92 | Conservar los formatos de tablas, gráficos, notas y referencias nativos, sin señalización automática por colores. |
| D93 | Mantener las opciones avanzadas plegadas por defecto y activar los resultados adicionales bajo demanda. |

### Constructor · D94–D117

| ID | Decisión ratificada |
|---|---|
| D94 | Separar variables originales, transformaciones, términos conceptuales, términos efectivos y columnas de diseño. |
| D95 | Incorporar inicialmente los predictores como efectos principales del primer bloque; no modificar silenciosamente una estructura de bloques personalizada. |
| D96 | Crear una biblioteca interna de transformaciones reutilizables sin generar columnas físicas en los datos. |
| D97 | Ofrecer polinomios ordinarios y ortogonales, con ordinarios como opción predeterminada. |
| D98 | Permitir centrado explícito opcional en la construcción de polinomios ordinarios, sin centrar automáticamente el motor OLS. |
| D99 | Ofrecer B-splines y splines cúbicos naturales, excluyendo splines penalizados de esta versión. |
| D100 | Permitir especificar grados de libertad y, en opciones avanzadas, nudos y fronteras de las bases spline. |
| D101 | Aplicar marginalidad fuerte por defecto a interacciones convencionales de cualquier orden admitido. |
| D102 | Aplicar jerarquía entre potencias de polinomios ordinarios e incluir todos los productos requeridos entre bases. |
| D103 | Tratar las bases ortogonales y spline como unidades funcionales, sin atribuir una jerarquía artificial a los componentes spline. |
| D104 | Expandir automáticamente las interacciones con factores mediante todos los componentes necesarios de su codificación. |
| D105 | Distinguir duplicidades exactas, redundancias funcionales y deficiencias de rango numéricas. |
| D106 | Permitir múltiples transformaciones de una misma variable, informando sobre redundancias sin eliminar términos silenciosamente. |
| D107 | Conservar identificadores estables y un registro explícito de dependencias y procedencia. |
| D108 | Previsualizar las consecuencias jerárquicas de la reordenación de bloques antes de aplicar cambios que afecten a términos. |
| D109 | No eliminar silenciosamente bloques vacíos ni generar contrastes incrementales ficticios. |
| D110 | Diferenciar la eliminación de una solicitud explícita de la eliminación efectiva de un término requerido. |
| D111 | Construir las bases dependientes de la muestra sobre la muestra analítica común a todos los bloques. |
| D112 | Resolver de forma determinista y acotada las exclusiones adicionales derivadas de transformaciones. |
| D113 | Compartir las parametrizaciones de las transformaciones entre modelos acumulados cuando su especificación sea idéntica. |
| D114 | Separar la especificación persistente del modelo y el estado calculado derivado del ajuste. |
| D115 | Conservar los metadatos de términos y columnas necesarios para los contrastes posteriores de F3. |
| D116 | Preparar una matriz inicial de 40 escenarios de aceptación con oráculos independientes. |
| D117 | Verificar la viabilidad nativa del constructor y su persistencia mediante API públicas de jamovi antes de consolidar la implementación. |

### Adenda metodológica · D118–D125

| ID | Decisión ratificada |
|---|---|
| D118 | Permitir transformaciones matemáticamente construibles, aunque produzcan deficiencia de rango. Rechazar de forma estructurada las bases que no puedan construirse y delegar la evaluación del rango en F1-C. |
| D119 | Conservar los niveles de referencia seleccionados aunque no estén observados en la muestra analítica. Advertir de su ausencia y evaluar la identificabilidad y estimabilidad sin cambiar silenciosamente la referencia. |
| D120 | Mantener dummy coding como opción predeterminada e incorporar simple coding únicamente después de verificar su equivalencia con jmv::linReg. |
| D121 | Separar la especificación automática y manual de nudos spline. Conservar la parametrización y permitir extrapolaciones válidas y estimables con advertencias explícitas. |
| D122 | Permitir interacciones entre transformaciones de una misma variable. Canonicalizar identidades algebraicas exactas entre potencias compatibles, preservando su procedencia. Advertir de redundancias en otras bases. |
| D123 | Estabilizar la muestra común mediante exclusión monotónica y determinista. Diferenciar errores individuales de transformación y errores globales de construcción. |
| D124 | Mantener una muestra común para el ajuste de todos los modelos, pero determinar los candidatos a predicción específicamente para cada bloque acumulado. Excluir las filas filtradas. |
| D125 | Estimar anticipadamente el tamaño y coste del modelo, incorporar protecciones de recursos y advertencias, y evitar restricciones estadísticas arbitrarias o modificaciones silenciosas de la especificación. |

D116 identifica la matriz inicial. La adenda amplía la aceptación a
[56 escenarios](../../../audit/f2-a0/MATRIZ_T01_T56.tsv). D114 exige
separar especificación y cálculo. La representación experimental y P01–P18
se ratificaron específicamente; F2-A1.5 cerró el piloto el 14 de diciembre
con 18/18 PASS. Las condiciones de transferencia se registran aparte de
D11–D125, sin renumerar decisiones metodológicas.

## Convenciones pendientes de aprobación metodológica

| Fase | Propuesta que debe revisarse antes de implementarse |
|---|---|
| F2 | Precisar y probar las entradas spline inválidas (D121), cualificar simple coding (D120) y medir los límites técnicos (D125). Véanse las [cuestiones pendientes](F2_BUILDER_CONTRACT_1.1.0.md#cuestiones-pendientes). |
| F3 | R = √R² cuando proceda. Contraste global frente al modelo con solo intercepto o frente a predicción cero según el diseño. Propuesta de RMSE residual √(RSS/(n−r)), R² ajustado con n−1 o n en la TSS, AIC/BIC gaussianos con r+1 parámetros. Fijar tratamiento de denominadores nulos. |
| F3 | Comparar reducido y completo sobre las mismas filas. Propuesta de R² parcial ΔRSS/RSS reducido y semiparcial ΔRSS/TSS. Definir qué familia jerárquica se contrasta cuando un efecto inferior interviene en interacciones. Un incremento nulo de rango no permite el F parcial habitual. |
| F3 | Contrastar HC0–HC4 con sandwich y cálculos directos. Propuesta de t con n−r df y Wald conjunto dividido por su dimensión, con referencia F aproximada y denominador n−r. Fijar pesos HC, singularidad de covarianza y tratamiento de leverage cercano a uno antes de implementar. |
| F4 | RESET sobre potencias 2 y 3 de ajustados con F incremental. Normalidad sobre residuos ordinarios, con límites propios de cada prueba y p-valores diagnósticos. BP/Koenker con modelo auxiliar que incluye intercepto y columnas estimables. Fijar df y el caso del modelo original sin intercepto. |
| F4 | Proponer Goldfeld–Quandt bilateral en dos tramos, orden estable, punto inicial 0,5 y omisión central configurable. El lmtest histórico puede saltar la fila central con n impar incluso con fracción cero. Una partición contigua exige especificación y oráculo de dos ajustes. |
| F4 | Harrison–McCabe histórico usa la fracción de RSS de la primera parte y normales centradas y escaladas según lmtest. Verificar la llamada histórica e identificar su calibración. La variante que proyecta errores gaussianos fuera del diseño es candidata separada, con evaluación de tamaño y potencia. |
| F4 | Cerrar admisibilidad de retardos, mínimos de pares y manejo de réplicas inválidas. La convención aprobada de DW usa colas inclusivas con +1 y se contrasta con un oráculo explícito. Resolver versión y tipo de RNG, valores inválidos en la variable de orden y bandas de ACF. Un retardo describe posiciones en filas analizadas, no unidades de calendario. |
| F4–F5 | Proponer VIF y tolerancia para términos de 1 df y GVIF ajustado como GVIF^(1/(2·df)). Resolver colinealidad sin intercepto o con alias. Fijar empates, umbrales y qué métricas quedan indefinidas cuando quitar una fila reduce el rango. |
| F5 | Fijar reglas de soporte conjunto y avisos de extrapolación. Aplicar D63 a la estimabilidad por fila. La varianza HC de la media no estima la varianza de una nueva respuesta. Un intervalo individual heterocedástico requeriría, por ejemplo, modelar la escala condicional y validar cobertura. Se difiere cualquier método individual adicional al clásico de C9. |

## Convención DW ratificada y pendiente de validación

Sobre las filas ajustadas y ordenadas, DW para retardo k es la suma de las diferencias cuadráticas entre residuos separados k posiciones, dividida por RSS. En cada réplica, remuestrear con reposición residuos centrados, sumarlos a los ajustados y reajustar con el mismo diseño. Calcular todos los retardos sobre esos mismos residuos simulados. Contar para cada retardo las dos colas inclusivas y usar p = min(1, 2·min((b inferior+1)/(B válido+1), (b superior+1)/(B válido+1))). Holm, si se activa, se aplica a los retardos válidos del bloque. El método histórico de car sirve de contraste para el estadístico y el remuestreo; el oráculo del p-valor debe reproducir explícitamente esta convención.

Para cambios de dependencias, comparar precisión, resultados de referencia, transitivas, mantenimiento y JMO nativo por plataforma. car trae transitivas como lme4 y quantreg y declara GPL ≥2. lmtest requiere compilación propia y depende de zoo. sandwich evita compilación propia y usa zoo, que sí contiene código nativo. lmtest y sandwich declaran GPL-2 o GPL-3. Una aprobación futura identificará versiones y alcance de uso.

[Validación por fase](VALIDATION_1.1.0.md) · [Decisiones históricas](../DECISIONS.md)

## Condiciones tecnológicas ratificadas · 14 de diciembre de 2026

- Separar ID conceptual persistente de identidad física de columna. El
  nombre es una etiqueta, el rol una restricción. Solo mantener el enlace
  automático si se acredita continuidad física; ante identidad distinta o
  incierta conservar la referencia pendiente, bloquear el cálculo afectado
  y exigir revinculación explícita. A-02 permanece alta y obligatoria en F2-B.
- Priorizar API nativas y documentadas de jamovi. Documentar mecanismo,
  versiones, persistencia, confirmación y recuperación antes de implementar
  edición. El override protobuf experimental no se autoriza para producción.
  Cualquier alternativa no pública requiere justificación y aprobación propia.
- Mantener opciones tipadas, esquema versionado, migración, rechazo de
  versiones desconocidas, validación R, confirmación única, recuperación,
  IDs no reutilizables, dependencias, procedencias y bloques vacíos.
- Vincular cada vista previa al estado de partida. Invalidarla ante cambios
  de operandos, destino, parámetros, datos, filtros, muestra u otras opciones
  que alteren sus consecuencias. Exigir nueva vista y revalidación R antes
  de confirmar una propuesta obsoleta. Rechazo o cancelación conserva el
  estado confirmado.
- Mantener D-04/D125 para F2-C/D/E; E-01/E-02 se implementarán en F6 y
  verificarán en F8 (EN/ES/CA, entidad, causa, consecuencias y recuperación).
  Conservar A6, D18, T01–T56 y no regresión F1-B/F1-C.

Estas condiciones no autorizan iniciar F2-B.1 ni sustituyen D11–D125.
[Cierre y expediente](PHASE_F2A1_CLOSURE_1.1.0.md).
