# Cierre de F1-C · Motor OLS, estimabilidad y comparación

**PASS técnico definitivo en R puro, 12 de diciembre de 2026.** El mantenedor
ratificó F1-C.5h, la revalidación exhaustiva F1-C.5h-RV y la confirmación
independiente F1-C.5i. Aceptó INFO-01 como observación no bloqueante y
autorizó F1-C.6. La auditoría final registra 0 CRITICAL, 0 HIGH, 0 MEDIUM,
0 LOW y 1 INFO. No queda una decisión pendiente para cerrar F1-C.

**Consolidación Git pendiente de autorización expresa.** En
`feature/regression`, la base es `4f1983c2f2de03b21ddff4625f1d8cf82cfb943b`.
El código aceptado y las pruebas nuevas están en el árbol local. La base
por sí sola no los contiene. Este cierre documental no autoriza publicación,
integración, instalación ni el inicio de F2. La aceptación nativa y manual
del módulo completo corresponde a las fases posteriores.

## Identidad y alcance

El listado `FINAL.sha256` de 5h, 5h-RV y 5i tiene SHA-256
`79cab5640998863d9e54d056f25e000c38c4789ac0ae54c32bfb8202eca42f78`.
Antes de documentar el cierre coincidieron sus 354 entradas, el estado
Git del final de 5i, HEAD, el seguimiento local y la referencia remota.
Se verificaron los 20 manifiestos externos de F1-C.0 a F1-C.5i, incluido
el lote local de 5g. El expediente `F1-C.6-20261212-4f1983c` conserva la
identidad anterior y el inventario posterior por separado. Solo cambia
documentación respecto de la copia aceptada. Las fuentes y pruebas conservan
las huellas de esa copia.

El motor comprende [ajuste](../../../R/regression-ols.R),
[estimabilidad y evaluación](../../../R/regression-estimability.R) y
[comparación](../../../R/regression-compare.R). Usa la muestra común
de [F1-B](PHASE_F1B_CLOSURE_1.1.0.md). El [contrato](F1C_OLS_CONTRACT_1.1.0.md)
define entradas, resultados, cotas y límites. La [matriz de aceptación](F1C_ACCEPTANCE_1.1.0.md)
distingue expectativas, adjudicaciones y revalidaciones. Se reutilizó
la evidencia aceptada sin repetir campañas estadísticas en F1-C.6.

## Historial de aceptación y auditorías

| Lote | Dictamen en su momento y tratamiento posterior |
|---|---|
| F1-C.0–2 | Diseño, ratificación de D62–D65 y pruebas focalizadas del ajuste (373), evaluación y comparación (132), con el control de muestra de F1-B (157). |
| F1-C.3 | **FAIL** global, 2140/2142 aunque pasaron C01–C32. Se perdió una ganancia resoluble y se excedió el presupuesto histórico QR/SVD. |
| F1-C.4 | **FAIL** independiente. Confirmó las discrepancias, documentó F1C4-02 CRITICAL y motivó D66–D75. |
| F1-C.5a–5c | PASS focalizados. Resolución por componente, productos compensados, propagación y comparación geométrica. Nueve expectativas permanentes ratificadas en 5c. |
| F1-C.5d | **FAIL** por pérdidas de disponibilidad. C01–C32 quedó en 29/32 y 1668/1702. Se adjudicó la diferencia limítrofe de espacios por D71. |
| F1-C.5d-R y 5d-RV | PASS focalizado y PASS estadístico en dos corridas. Se recuperaron 12 resultados de C17, 8 de C18, 14 de C28 y 6 consultas de valor cero. |
| F1-C.5e | **FAIL** independiente sobre 5d-RV. 957/991 predicados, 25 fallos asociados a dos HIGH y 9 a tres MEDIUM. En la confirmación dirigida pasaron 8/8 ajustes y 4/8 puntos. |
| F1-C.5f-A y 5f-B | A corrigió los dos HIGH, con 982/991. B corrigió los tres MEDIUM, con 991/991 y 8/8 ajustes y 8/8 puntos en la confirmación dirigida. |
| F1-C.5f-RV | PASS exhaustivo de B, 6089/6089 en nueve suites y 114 archivos deterministas por corrida. |
| F1-C.5g | **FAIL** independiente por F1C5G-01 HIGH. El PASS de B mantiene su alcance anterior. Los dos avisos de rango del arnés de 5g se adjudicaron mediante eliminación racional. |
| F1-C.5h | PASS focalizado. Seis representaciones recuperadas y una protección en los siete testigos. Se justificaron además dos protecciones QR. |
| F1-C.5h-RV | PASS exhaustivo ratificado. Dos corridas, 162 archivos por corrida idénticos entre sí y 114 archivos comparables idénticos a 5f-RV. 43 checkpoints completos, 21 por corrida y uno de comparación. |
| F1-C.5i | PASS independiente focalizado. El mantenedor aceptó INFO-01. La confirmación cubre F1C5G-01 y sus dependencias directas. |
| F1-C.6 | PASS documental y técnico. Identidad, integridad, sintaxis, trazabilidad y coherencia. Git pendiente. |

### Resolución de los hallazgos

| Identificación y nivel original | Tratamiento verificado |
|---|---|
| F1C4-02 · CRITICAL | 5a recuperó el residuo unitario con RSS 1 y varianza 1/3 de A1, y la media 1/3 de A2 tras cancelar extremos. Se protege cada componente sin resolución. |
| F1C4-03 · HIGH y F1C4-04 · MEDIUM | 5b compensó el producto cancelado de valor −2^996 y propagó pérdidas de normalización. El perfil recuperable subsiste aunque beta subdesborde y la comparación afectada quede bloqueada. |
| F1C3-01 y F1C4-01 · HIGH | 5c separó la amplitud y la resta de RSS. RV conservó 139 ganancias de 0,5, incluidas 45 restas crudas negativas, y cuatro ceros acreditados. |
| F1C4-05 · MEDIUM | 5c separó ganancia y corrección en las rectas inclinadas. La diferencia efectiva puede cambiar de signo. La jerarquía permanece bloqueada. |
| F1C3-02 · MEDIUM y F1C3-03 · INFO | D71 verifica proyecciones de cada método cerca del corte. Se conserva el FAIL literal de la bisectriz y la divergencia legítima de rango. |
| F1C3-04 · LOW | D75 rechaza objetos incompletos antes del consumo. RV contrastó las mutaciones originales y cinco objetos E3. |
| F1C5E-01 y 02 · HIGH | 5f-A cubrió la solución pertinente completa en la cota de proyección y añadió certificación racional acotada para diseños ordinarios, grupos y cambios de unidades. |
| F1C5E-03 a 05 · MEDIUM | 5f-B incorporó el error de norma al radio residual, restauró RSS y varianza por separado, evitó escalar ceros con factores infinitos y reforzó la validación del QR. |
| F1C5G-01 · HIGH | 5h exigió acuerdo de celda o fracción suficiente en subnormales. 5i confirmó dos ganancias y cuatro correcciones con módulo 2^-1074 y un QR protegido. El empate y su vecino superior QR también se protegen. |

## Matriz de cumplimiento D36–D75

La matriz aplica las [decisiones ratificadas](DECISIONS_1.1.0.md) al
alcance de F1-C. Las filas con transferencia identifican responsabilidades
posteriores. Los identificadores de incidencias remiten a la tabla anterior.

| ID | Estado en F1-C | Evidencia y límite |
|---|---|---|
| D36 | Conforme | Cuatro interfaces de R puro, independientes de GUI y constructor. |
| D37 | Conforme | QR LAPACK con pivoteo, reflectores y resolución triangular sin inversión de X′X. |
| D38 | Conforme | D59 y D71 contrastan escalas, colinealidad, rectas y C11. |
| D39 | Conforme | La base retenida permite ajustar con duplicidades y deficiencia. |
| D40 | Conforme | Se separan alias, identificación unitaria y solución de referencia. |
| D41 | Conforme | Los grados residuales son n−r, incluidos rango cero y saturación. |
| D42 | Conforme | Contrastes proyectados y corrección F1C5E-01 en la consulta admitida. |
| D43 | Conforme en núcleo | Perfiles por la misma operación D63. Parametrización y dominio corresponden a F2/F5. |
| D44 | Conforme | 5d-R y 5f-A preservan ajustados y residuos válidos, con disponibilidad local. |
| D45 | Conforme | Umbral interno de 1e-7 en el candidato. |
| D46 | Conforme | Ninguna opción de tolerancia de usuario. |
| D47 | Conforme en núcleo | Ajuste, varianza y disponibilidad individual separados. F3 decide cada uso. |
| D48 | Conforme en alcance | Transporte de filas y cambios de unidades verificados. Los espacios efectivos pueden cambiar cerca del corte. |
| D49 | Conforme | Diferencia de rangos efectivos. E1 y Gsame impiden numerador sin incremento. |
| D50 | Conforme | 32/32 escenarios y 1702/1702 aserciones en 5h-RV. |
| D51 | Conforme | Máximo absoluto y norma de la columna escalada, columna nula explícita. |
| D52 | Conforme | Factores separados y pérdidas registradas. F1C5E-03 y 04 corregidos. |
| D53 | Conforme | Sin centrado implícito. Intercepto suministrado en X. |
| D54 | Conforme en núcleo | Beta en unidades originales y mapa para ambos ejes. F3 implementará y contrastará las covarianzas clásicas y HC. |
| D55 | Conforme | Estimabilidad sobre L D⁻¹ con representación escalada y caso cero. |
| D56 | Conforme | SVD normalizada independiente y referencias específicas de C11 y bisectriz. |
| D57 | Conforme | J y B nacen del mismo QR. El punto proyectado incorpora F1C5E-01. |
| D58 | Conforme | Escalado interno separado de la estandarización. F1C5E-02 corregido. |
| D59 | Conforme | 96 controles de escalado, 66 históricos de estimabilidad y 48 estados adicionales. |
| D60 | Verificada en este candidato | Se ensayó 1e-7 sin cambiarlo. La validación no fija una tolerancia inferencial ni universal. |
| D61 | Preservada | F1-B conserva motivos y precedencia. F2 deberá incorporar la invalidez de transformaciones. |
| D62 | Conforme | Prefijo estricto del QR normalizado. La igualdad queda fuera. |
| D63 | Conforme | Distancia relativa inclusiva y evaluación sobre la proyección. Verificación dirigida de 5f-A. |
| D64 | Conforme | Cero certificado, proximidad práctica y saturación diferenciados en C28 y controles de ajuste perfecto. |
| D65 | Conforme | Misma muestra y respuesta, distancia inclusiva y cotejo de RSS con el recinto efectivo. |
| D66 | Conforme | Se preserva la mejora positiva verificada, incluido tiny46. |
| D67 | Conforme | Amplitud con error relativo inferior a 1/32 en positivos resueltos. |
| D68 | Conforme | Cero, precisión, rango y celda ambigua diferenciados. 149 referencias de B y 5i. |
| D69 | Conforme | g, b, suma efectiva y resta cruda separadas. Cround prueba el redondeo propio. |
| D70 | Conforme | 34/34 aproximadas de 5i con ambos permisos falsos. |
| D71 | Conforme | 1164 verificaciones de rectas y 198 de C11. |
| D72 | Conforme | Radios y estados por componente. 5f-A/B resuelven F1C5E-01 a 03. |
| D73 | Conforme | Residuos de producto y sumas en expansión, con exponentes separados. |
| D74 | Conforme en alcance | Diseño original y columnas retenidas, sin recuperar direcciones descartadas. Se protege la parte incierta. |
| D75 | Conforme en alcance | Esquema y estructura QR por llamada. 5g comprobó nueve objetos frescos y 17 mutaciones. Sin autenticación de manipulaciones coordinadas. |

## Límites y seguimiento

Los niveles históricos conservan su procedencia. No se suman al único INFO
de la auditoría final. Los identificadores F1C-S agrupan condiciones de
transferencia y no añaden decisiones metodológicas.

| ID | Descripción y alcance | Riesgo | Consumidores | Fase responsable | Criterio de aceptación posterior |
|---|---|---|---|---|---|
| F1-C.5i INFO-01 | Aceptada. Los términos privados presuponen numeradores completos y divisores positivos. No se identificó una vía desde ajustes válidos. | Un término mutilado sin numerador puede parecer una expansión nula. | Construcción y suma de fracciones | F7 y cualquier nuevo productor | Al incorporar productores o entradas externas, distinguir certificado ausente de expansión vacía, comprobar forma y validar divisores antes de operar. Rechazar términos incompletos y divisores inválidos en controles negativos. |
| G-L1 · 5g | Precisión de los CSV locales y predicados parciales. 5i aplica las mejoras. | Un campo ausente o un vecino redondeado en texto puede pasar inadvertido. | Arneses y comparación entre plataformas | F7/F8 | Conservar hexadecimales, claves, presencia, tipo, longitud, estado, motivo, valor y salida no nula. Incluir vecinos de A11 y negativos de 5i. |
| G-I1 · 5g | Los márgenes 1/16 y 1/32 son técnicos. | Un estadístico o límite podría cambiar al propagar el error. | Inferencia, diagnósticos y predicción | F3–F5 | Aprobar presupuestos por procedimiento y contrastar puntos, radios, colas, decisiones cercanas al corte y ausencias con referencias independientes. |
| G-I2 · 5g | Coste de reconstrucción, expansiones y consultas repetidas. | Latencia y memoria elevada en casos perfectos, lotes o simulación. | Ajuste, comparación, predicción y GUI | F3–F6, revisión F7/F8 | Ejecutar el plan de rendimiento de esta acta en cargas representativas y contrastar con objetivos previamente acordados. |
| F1C-S01 · F1C3-03 | Sensibilidad de pivotes y espacios cerca de τ. | Comparar estimandos distintos por rango o proyector. | Constructor, contrastes y perfiles | F2/F3/F5/F8 | Transportar filas, documentar márgenes y confrontar cada espacio con su oráculo D71 bajo cambios de orden y escala. |
| F1C-S02 · 5e | Certificación exacta limitada por propuesta, divisor, soporte, número de alias y rango. | Confundir una protección con cero o recuperar una pendiente desde su energía. | Puntos, bloques y efectos | F3/F5 | Preservar grupos ordinarios, vecinos perturbados, tiny46 y estado por componente. Probar por separado geometría, valor y signo. |
| F1C-S03 · 5e | Cobertura condicional de radios QR y dependencias aritméticas compartidas. | Generalizar una cota a otra ruta o reutilizar productos sin compensación. | Primitivas numéricas y arneses | F7/F8 | Separar controles de primitivas y disponibilidad. Repetir ocho cotas condicionales, dos gamma, soportes disjuntos y colas de empate. Revisar compensación antes de reutilizar auxiliares de producto. |
| F1C-S04 · D75 | Validación estructural de objetos internos. | Una caché coherente pero obsoleta puede pasar controles de forma. | Adaptador y reutilización por lote | F6/F7 | Verificar procedencia e invalidar por muestra, orden, diseño o parametrización. Repetir mutaciones en consultas y en ambos ajustes. |
| F1C-S05 · D65–D70 | Inclusión exacta no siempre acreditable y celda QR potencialmente ambigua. | Habilitar un contraste por un diagnóstico global favorable. | Bloques, tablas y exportación | F3/F6/F8 | Mantener el bloqueo aproximado y los tres Tq, exigir celda única en Gsingle y comprobar ambos permisos y causas de ausencia. |
| F1-B INFO-01 | Procedencia del mapa de filas, distinta de INFO-01 de 5i. | Desalinear datos y Output con filtros o pesos. | Muestra y variables guardadas | F6/F8 | Acreditar universo, identidad y exclusiones en A6 y al reabrir el OMV. |
| F1A-01 y F1A-02 | Persistencia de opciones y editor del prototipo. | Intervalos o editor incoherentes al reabrir. | GUI y perfiles | F6/F8 | Repetir el cambio de W con confianza fija, verificar sello, columnas y editor reabierto según el cierre F1-A. |
| F1A-03 | Orden e identidad de términos del constructor. | Alterar jerarquía o estimando al reordenar. | Diseño y editor | F2/F6 | Comprobar la acción de reordenamiento, jerarquía, identidad y orden final conforme a D17. |

### Pruebas de rendimiento que se conservan

Los sondeos históricos tienen tamaños y bases diferentes. En 5a→5b,
32 perfiles de un diseño ordinario 120×6 pasaron de 8 a 53 ms de mediana.
En 5d-R, un ajuste perfecto de 500×8 pasó de 1 a 94,875 ms. En 5h, dos
divisores distintos sobre ajustes preparados pasaron de 1,8 a 2,6 ms.
Son referencias de coste, sin extrapolación lineal ni umbral de aceptación.

Separar preparación, ajuste regular, perfecto y casi perfecto, diseños
anchos, perfiles masivos de rango completo y deficiente, diagnósticos
por simulación con reajustes y comparaciones con muchos divisores
iguales y distintos. Registrar tamaño, rango, bloques, repeticiones,
memoria máxima, tiempos, longitudes de expansión y frecuencia de intentos
y rechazos. Fijar objetivos por uso antes de medir. Conservar evidencia
por entorno y comprobar equivalencia y correcta invalidación ante cualquier
optimización posterior. No se optimizó ni midió de nuevo en el cierre.

## Transferencia a F2–F8

| Fase | Obligación de los consumidores y verificación |
|---|---|
| F2 | Entregar X finita, intercepto explícito, y e IDs en orden común. Conservar mapa término–columna, parámetros de bases y referencias por bloque y perfil. Comprobar transformaciones, dominio, niveles, exclusiones D61 y transporte de L. |
| F3 | Leer valor, estado, motivo, resolución, df, identificación y elegibilidad aplicables. Verificar T, pivote, escala de ambos ejes, covarianzas clásicas y HC0–HC4, singularidad, leverage y denominadores. Propagar incertidumbre a t, F, Wald, p e intervalos. Ratificar reglas de precisión por uso, ajustes perfectos y casi perfectos, y contrastar con referencias independientes y jmv::linReg cuando proceda. No habilitar anidamiento aproximado. Conservar Tq, Cround, Dpos0.75, Gzero y tiny46. |
| F4 | Conservar orden, IDs, huecos y empates. Exigir residuos y ajustados disponibles por fila. En auxiliares y simulaciones verificar rango, cancelación, semillas, réplicas válidas e inválidas y estabilidad de las colas según el método aprobado. |
| F5 | Distinguir dominio, extrapolación, D63, valor puntual e intervalo. Separar IC robusto de la media e intervalo individual clásico C9. Contrastar con predict.lm y referencias independientes. Validar influencia mediante borrado explícito, incluido cambio de rango, df y leverage unitario. |
| F6 | Propagar causas de ausencia y método a GUI, tablas, gráficos, Output y EN/ES/CA. Invalidar al cambiar muestra, orden, parametrización o covarianza. Comprobar A6, reapertura OMV, exportación y no interferencia. |
| F7 | Congelar versiones y huellas, verificar compatibilidad con 1.0.1, conservar pruebas permanentes y revisar INFO-01 de 5i y crecimiento del denominador si aparecen nuevos productores. |
| F8 | Identificar JMO y runtimes Linux/Windows. Cualificar fronteras, pivotes, valores hexadecimales, estados y permisos en cada plataforma. Repetir A6, comparación D18, intercambio OMV, exportación y aceptación manual del mantenedor, distinguiendo ausencia, cero y subnormal. |

[Arquitectura](ARCHITECTURE_1.1.0.md#política-numérica-de-f1-c) ·
[Validación](VALIDATION_1.1.0.md#aceptación-productiva-de-f1-c) ·
[Estado](STATUS_1.1.0.md) · [Tareas](TASKS_1.1.0.md)
