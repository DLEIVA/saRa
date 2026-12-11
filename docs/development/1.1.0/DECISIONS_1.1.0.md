# Decisiones de saRa 1.1.0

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

## Convenciones pendientes de aprobación metodológica

| Fase | Propuesta que debe revisarse antes de implementarse |
|---|---|
| F1–F2 | Fijar tolerancias QR y del espacio fila, detección de alias y anidamiento. Definir qué salidas puntuales se preservan con ajuste perfecto o n−r ≤ 0. Resolver referencias eliminadas por filtros, factores de un nivel, jerarquía cuando faltan términos inferiores y dominio de transformaciones. |
| F3 | R = √R² cuando proceda. Contraste global frente al modelo con solo intercepto o frente a predicción cero según el diseño. Propuesta de RMSE residual √(RSS/(n−r)), R² ajustado con n−1 o n en la TSS, AIC/BIC gaussianos con r+1 parámetros. Fijar tratamiento de denominadores nulos. |
| F3 | Comparar reducido y completo sobre las mismas filas. Propuesta de R² parcial ΔRSS/RSS reducido y semiparcial ΔRSS/TSS. Definir qué familia jerárquica se contrasta cuando un efecto inferior interviene en interacciones. Un incremento nulo de rango no permite el F parcial habitual. |
| F3 | Contrastar HC0–HC4 con sandwich y cálculos directos. Propuesta de t con n−r df y Wald conjunto dividido por su dimensión, con referencia F aproximada y denominador n−r. Fijar pesos HC, singularidad de covarianza y tratamiento de leverage cercano a uno antes de implementar. |
| F4 | RESET sobre potencias 2 y 3 de ajustados con F incremental. Normalidad sobre residuos ordinarios, con límites propios de cada prueba y p-valores diagnósticos. BP/Koenker con modelo auxiliar que incluye intercepto y columnas estimables. Fijar df y el caso del modelo original sin intercepto. |
| F4 | Proponer Goldfeld–Quandt bilateral en dos tramos, orden estable, punto inicial 0,5 y omisión central configurable. El lmtest histórico puede saltar la fila central con n impar incluso con fracción cero. Una partición contigua exige especificación y oráculo de dos ajustes. |
| F4 | Harrison–McCabe histórico usa la fracción de RSS de la primera parte y normales centradas y escaladas según lmtest. Verificar la llamada histórica e identificar su calibración. La variante que proyecta errores gaussianos fuera del diseño es candidata separada, con evaluación de tamaño y potencia. |
| F4 | Cerrar admisibilidad de retardos, mínimos de pares y manejo de réplicas inválidas. La convención aprobada de DW usa colas inclusivas con +1 y se contrasta con un oráculo explícito. Resolver versión y tipo de RNG, valores inválidos en la variable de orden y bandas de ACF. Un retardo describe posiciones en filas analizadas, no unidades de calendario. |
| F4–F5 | Proponer VIF y tolerancia para términos de 1 df y GVIF ajustado como GVIF^(1/(2·df)). Resolver colinealidad sin intercepto o con alias. Fijar empates, umbrales y qué métricas quedan indefinidas cuando quitar una fila reduce el rango. |
| F5 | Fijar tolerancia de estimabilidad por fila, reglas de soporte conjunto y avisos de extrapolación. La varianza HC de la media no estima la varianza de una nueva respuesta. Un intervalo individual heterocedástico requeriría, por ejemplo, modelar la escala condicional y validar cobertura. Se difiere cualquier método individual adicional al clásico de C9. |

## Convención DW ratificada y pendiente de validación

Sobre las filas ajustadas y ordenadas, DW para retardo k es la suma de las diferencias cuadráticas entre residuos separados k posiciones, dividida por RSS. En cada réplica, remuestrear con reposición residuos centrados, sumarlos a los ajustados y reajustar con el mismo diseño. Calcular todos los retardos sobre esos mismos residuos simulados. Contar para cada retardo las dos colas inclusivas y usar p = min(1, 2·min((b inferior+1)/(B válido+1), (b superior+1)/(B válido+1))). Holm, si se activa, se aplica a los retardos válidos del bloque. El método histórico de car sirve de contraste para el estadístico y el remuestreo; el oráculo del p-valor debe reproducir explícitamente esta convención.

Para cambios de dependencias, comparar precisión, resultados de referencia, transitivas, mantenimiento y JMO nativo por plataforma. car trae transitivas como lme4 y quantreg y declara GPL ≥2. lmtest requiere compilación propia y depende de zoo. sandwich evita compilación propia y usa zoo, que sí contiene código nativo. lmtest y sandwich declaran GPL-2 o GPL-3. Una aprobación futura identificará versiones y alcance de uso.

[Validación por fase](VALIDATION_1.1.0.md) · [Decisiones históricas](../DECISIONS.md)
