# F2-B.3 — Cierre de la edición estructural R

Fecha: 15 de diciembre de 2026.
Rama: feature/regression.
Base: 12421cd.
Veredicto: PASS en el alcance estructural R.

## Implementación

### B.3-A — Transiciones estructurales

- Creación, actualización y retirada de entidades.
- Asignación monotónica de identificadores.
- Generación automática de operaciones y eventos.
- Conservación de entidades retiradas y sus registros.
- Rechazo de reutilización de identificadores.
- Validación integral de cada candidato.
- Cambios de intercepto y jerarquía.
- Ausencia de escrituras implícitas.

### B.3-B — Dependencias y movimientos

- Clausura transitiva de dependencias.
- Bloqueo de eliminaciones por defecto.
- Retirada en cascada mediante política explícita.
- Conservación de términos todavía requeridos.
- Separación entre biblioteca y solicitudes efectivas.
- Conservación de bloques vacíos.
- Reordenación de bloques y solicitudes.
- Reconstrucción de prefijos mediante F2-B.2.
- Cambios explícitos entre jerarquía fuerte y restringida.

Cuando la fecha de creación del bloque de destino
es posterior a la solicitud trasladada, se retira
la solicitud original y se crea otra con un ID nuevo.

Los identificadores conceptuales de términos y bloques
se conservan. La correspondencia del movimiento queda
registrada en operation.reason mediante move:v1.

Esta solución mantiene las restricciones de ciclo de vida
del esquema v1 sin modificar el transporte v2.

### B.3-C — Previsualización, confirmación y recuperación

- Reconstrucción íntegra de candidatos desde la base.
- Comparación de prefijos, componentes y dependencias.
- Sesiones independientes de edición estructural.
- Integración con la captura exacta R5.
- Invalidación por cambios en datos, filas, filtros,
  pesos, evaluador o declaración.
- Identificadores efímeros de propuestas.
- Confirmación explícita de un candidato concreto.
- Consumo único de propuestas confirmadas.
- Cancelación e invalidación de propuestas anteriores.
- Separación entre validación y autorización de envío.

La recuperación estructural genera una revisión nueva.
No restaura contadores antiguos ni reactiva IDs retirados.
Las dependencias afectadas se reconstruyen con IDs nuevos.

La correspondencia de identificadores recuperados queda
registrada mediante restore:v1.

### B.3-D — Auditoría adversarial

- Recuperación de bloques completos.
- Recuperaciones sucesivas.
- Protección de registros retirados.
- Rechazo de modificaciones del historial.
- Protección frente a vías alternativas de edición.
- Ausencia de autoridad restaurada al reabrir declaraciones.
- Rechazo de observaciones malformadas.

## Validación focal B.3

| Suite | Aserciones PASS |
|---|---:|
| transition-core | 69 |
| transition-graph | 117 |
| transition-preview | 41 |
| transition-session | 92 |
| transition-recovery | 47 |
| transition-final | 38 |
| Total | 404 |

Seis archivos y 66 grupos.

## Campaña consolidada

| Suite | Archivos | Grupos | Aserciones PASS |
|---|---:|---:|---:|
| F1-B/C históricas | 10 | 71 | 6427 |
| Núcleo estructural | 1 | 8 | 202 |
| Arquitectura F2-B.1 | 11 | 105 | 1604 |
| Expansión F2-B.2 | 3 | 45 | 250 |
| Transiciones F2-B.3 | 6 | 66 | 404 |
| Total | 31 | 295 | 8887 |

Cero fallos, errores, warnings y skips de testthat.
Integridad SHA256 de fuentes comprobada.

El lanzador inicial contenía un recuento incorrecto
de grupos esperados. La consolidación se completó
sobre las evidencias originales, sin repetir pruebas
ni modificar las fuentes validadas.

Evidencia local:
F2-B.1/F2-B.3-acceptance-20261215-223402.

## Límites de aceptación

La sesión R no constituye una transacción atómica
del host ni una frontera de seguridad.

La igualdad de entradas observadas no acredita
la vigencia del estado nativo de jamovi.

La autorización de envío no acredita escritura,
commit, recepción ni validación estadística.

Los pesos activos permanecen como bloqueo de ejecución.
Los estados desconocidos de filtros o pesos impiden
preparar propuestas estructurales confirmables.

La recuperación de enlaces físicos históricos
queda excluida del motor genérico.

El historial v1 conserva eventos y registros finales,
pero no instantáneas completas de todas las revisiones.
Una declaración anterior compatible no queda autenticada
exclusivamente por compartir el historial.

Pendiente de ratificación final: semántica de reemplazo
de IDs de solicitudes al trasladarlas a bloques nuevos
y tratamiento de enlaces históricos.

No se acredita todavía ajuste, inferencia, Output,
exportación ni aceptación GUI/OMV nativa.

## Transferencia a F2-C

Reutilizar exclusivamente las APIs acreditadas de
F2-B.1, F2-B.2 y F2-B.3.

Objetivos siguientes:

1. Construcción de bases y columnas numéricas.
2. Resolución de parámetros efectivos de transformaciones.
3. Codificación de factores e interacciones.
4. Estabilización monotónica de la muestra común.
5. Candidatos a predicción específicos de cada bloque.
6. Protección de recursos antes de crear matrices.
7. Integración con los motores numéricos F1-B/C.
8. Validación individual de la matriz T01-T56.

Mantener las garantías D123-D125 y el criterio A6.
No autorizar ajuste con pesos activos no soportados.
