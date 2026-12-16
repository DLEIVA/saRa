# F2-C.3-A — Integracion numerica del constructor

Fecha: 16 de diciembre de 2026.
Rama: feature/regression.
Base: c435787.
Veredicto: PASS focal en R puro.

## 1. Contratos de referencia

- Decisiones D118-D125.
- Ratificacion metodologica F2-C.2.
- PHASE_F2C3_C4_RATIFICATION_1.1.0.md.
- Interfaces aceptadas F1-B y F1-C.
- Expansion estructural F2-B.2.
- Bases numericas F2-C.2.

No se modifican las convenciones estadisticas
previamente ratificadas.

## 2. Incrementos realizados

### A.1 — Inspeccion

- Integridad de fuentes anteriores.
- Interfaces efectivas del constructor.
- Resolucion semantica de variables.
- Identidades canonicas de componentes.
- Cardinalidades de factores acreditadas.
- Preflight estructural y numerico.

### A.2 — Plan canonico

Archivo:
R/regression-builder-plan.R.

- Identidades de bases por variable y familia.
- Bases ordinarias compartidas por centrado.
- Grado maximo efectivo de bases compartidas.
- Seleccion individual de exponentes.
- Parametrizaciones funcionales independientes.
- Orden canonico de operandos.
- Conservacion de procedencias estructurales.
- Dimensiones exactas de componentes y bloques.
- Cardinalidades obtenidas del resolver semantico.
- Preflight obligatorio.

78 aserciones iniciales.

Se corrigio un fixture con posiciones duplicadas
de parametros. El validador rechazo correctamente
la especificacion invalida.

### A.3 — Presupuesto agregado

Archivo:
R/regression-builder-budget.R.

- Contabilidad de bases unicas.
- Coste de componentes e interacciones.
- Selecciones intermedias de columnas.
- Matrices acumulativas.
- Copias, QR y covarianzas opcionales.
- Metadatos de filas y columnas.
- Bloqueo agregado aunque los componentes
  individuales sean admisibles.

73 aserciones iniciales.

### A.4 — Evaluacion integrada

Archivo:
R/regression-builder-evaluate.R.

- Evaluacion de una muestra identificada.
- Ajuste unico de cada base canonica.
- Seleccion de columnas efectivamente utilizadas.
- Comprobacion exacta de IDs entre operandos.
- Evaluacion de interacciones.
- Conservacion de identidades y procedencias.
- Registro de invalidaciones individuales.
- Errores globales provisionales diferenciados.
- Presupuesto agregado obligatorio.
- Ninguna autorizacion de ajuste OLS.

76 aserciones iniciales.

### A.5 — Refuerzo adversarial

- Preflight basado en el numero de filas analiticas
  cuando este se conoce.
- Revalidacion de recursos sobre la muestra efectiva.
- Presupuesto de registros de exclusion.
- Multiples motivos por observacion.
- Independencia del orden de evaluacion en T51.
- Distincion de errores dependientes de la muestra.
- Imposibilidad de eludir el presupuesto mediante
  un recuento provisional inferior al real.

49 aserciones adicionales.

## 3. T51 y T52

T51 se ha evaluado mediante dos iteraciones
explicitas del constructor.

La primera identifica el ID 106 por overflow
de la potencia ordinaria.

La segunda reconstruye las bases sobre 101-105
y reproduce la referencia ortogonal esperada.

Se verifica independencia del orden de evaluacion.

La estabilizacion automatica todavia no se acredita.

El ensayo no fuerza un fallo global de poly
en todos los entornos. Se requiere una prueba
controlada adicional de esa via de recuperacion.

T52 devuelve un error global estructurado,
sin acreditar exclusiones individuales arbitrarias.

## 4. Validacion

| Suite | Aserciones PASS |
|---|---:|
| builder-plan | 91 |
| builder-budget | 79 |
| builder-evaluate | 106 |
| Total C.3-A | 276 |
| C.1/C.2 previamente aceptadas | 494 |
| Total conjunto F2-C | 770 |

11 archivos y 186 grupos.

Cero fallos, errores, warnings y skips.

Integridad SHA256 de fuentes anteriores: PASS.
Integridad antes y despues de validacion: PASS.

Validacion con warnPartialMatchDollar activado.

Acumulado nominal:
8887 previamente consolidadas + 770 = 9657.

La campana conjunta de 9657 aserciones no se ha
ejecutado todavia.

## 5. Limites y obligaciones pendientes

- Vincular el evaluador al contexto de ejecucion
  acreditado y a las filas obtenidas mediante F1-B.
- La resolucion semantica no acredita por si sola
  continuidad fisica ni autorizacion de ejecucion.
- Implementar estabilizacion automatica D123.
- Conservar historial de exclusiones e iteraciones.
- Acreditar la recuperacion T51 mediante un fallo
  global provisional controlado.
- Revisar la clasificacion de errores spline
  dependientes de la muestra frente a errores
  estaticos de parametrizacion.
- Proteger indices de seleccion antes de
  materializarlos.
- Contabilizar el historial acumulado y las
  estructuras del plan.
- Cualificar overflow y underflow en productos.
- Revisar la contabilidad de objetos compartidos.
- Medir memoria real y fijar limites de produccion.
- Las provisiones de metadatos son estimaciones
  tecnicas provisionales.
- El presupuesto actual no garantiza el pico
  real de memoria.
- Construir matrices acumulativas F2-C.4.
- Implementar perfiles y metadatos F2-D.
- Acreditar la totalidad de T01-T56.
- Ejecutar no regresion integral.
- Completar auditoria y cierre formal F2.

El PASS focal no equivale al cumplimiento
integral de D123 o D125.

## 6. Transferencia a F2-C.3-B

Implementar el algoritmo de estabilizacion
automatico conforme a las diez reglas ratificadas.

1. Validar contexto y referencias semanticas.
2. Obtener muestra inicial mediante F1-B.
3. Aplicar preflight sobre dicha muestra.
4. Evaluar las bases y componentes requeridos.
5. Registrar la union de invalidaciones.
6. Diferenciar fallos globales y tecnicos.
7. Excluir simultaneamente filas acreditadas.
8. Invalidar bases provisionales.
9. Repetir sobre la muestra reducida.
10. Garantizar ausencia de readmision.
11. Terminar en un maximo de N+1 evaluaciones.
12. Conservar parametros efectivos e IDs finales.

Los errores tecnicos o estructurales bloquean
la ejecucion y no justifican retirar filas.

No conservar matrices provisionales de todas
las iteraciones en el historial.

Sin ajuste OLS, sin Codex y sin push.

## Evidencia local

/home/david/Software/saRa-experiments/F2-C/F2-C3A-acceptance-20261216-113938
