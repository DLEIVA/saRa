# F2-C.2 — Bases numéricas e interacciones

Base: a3ac4e6.
Rama: feature/regression.
Veredicto: PASS focal en R puro.

## Decisiones metodológicas ratificadas

1. Polinomios ordinarios: potencias completas hasta
   el grado solicitado. Centrado opcional mediante
   la media de la muestra analítica común.

2. Polinomios ortogonales: equivalencia con
   stats::poly y conservación de alpha y norm2.
   No reducir silenciosamente el grado.

3. Factores: dummy coding con k-1 columnas,
   referencia explícita y conservación del orden
   de los niveles declarados.
   Pendiente paridad sin intercepto con jamovi.

4. Splines: nudos internos finitos, estrictamente
   crecientes y situados dentro de las fronteras.
   No modificar automáticamente multiplicidades
   ni ordenar configuraciones inválidas.

5. Fronteras spline: finitas y estrictamente
   ordenadas. Extrapolación finita permitida,
   distinguiendo rango analítico y fronteras.

6. Grados de libertad: rechazo estructurado de
   configuraciones incompatibles, sin modificar
   silenciosamente los valores solicitados.

7. Interacciones: productos completos de columnas,
   conservando orden y procedencia.
   No eliminar columnas por deficiencia de rango.

8. Separación entre invalidez individual de
   transformación e imposibilidad global de
   construir una base. Delegar el rango y la
   estimabilidad en el motor F1-C.

## Implementación

### C.2-A — Polinomios ordinarios

- Construcción y evaluación separadas.
- Conservación de grado y centro ajustados.
- Detección individual de overflow.
- Preservación de diseños deficientes de rango.
- Evaluación de perfiles sin recalcular el centro.
- Protección focal de recursos.
- 74 aserciones, 19 grupos.

### C.2-B — Polinomios ortogonales

- Construcción mediante stats::poly.
- Conservación de parámetros de recurrencia.
- Evaluación con coeficientes previamente ajustados.
- Rechazo de cardinalidad insuficiente.
- Conservación de bases de diferentes grados.
- Protección focal de recursos.
- 65 aserciones, 19 grupos.

### C.2-C — Factores

- Dummy coding explícito.
- Conservación de niveles declarados y referencia.
- Columnas correspondientes a niveles ausentes.
- Distinción entre valores perdidos y desconocidos.
- Evaluación de factores ordinales como categóricos.
- Avisos por referencia o niveles no observados.
- 68 aserciones, 17 grupos.

### C.2-D — Splines

- B-splines y splines cúbicos naturales.
- Modos automático y manual.
- Nudos automáticos mediante cuantiles tipo 7.
- Rechazo de nudos repetidos o fronterizos.
- Intercepto de base independiente del modelo.
- Conservación de parámetros efectivos.
- Evaluación mediante splines::bs y splines::ns.
- Extrapolación y avisos diferenciados.
- 74 aserciones, 24 grupos.

### C.2-E — Interacciones

- Productos fila a fila de bases numéricas.
- Orden determinista: último operando varía primero.
- Procedencia por índice de columna y operando.
- Propagación de invalidez de operandos.
- Detección de productos no finitos.
- Conservación de columnas redundantes.
- Caché experimental por contexto de evaluación.
- 66 aserciones, 21 grupos.

## Archivos de implementación

- R/regression-builder-bases.R
- R/regression-builder-splines.R
- R/regression-builder-interactions.R

Cinco archivos adicionales de pruebas permanentes.

## Validación

| Incremento | Aserciones | Grupos |
|---|---:|---:|
| C.1 | 147 | 34 |
| C.2-A | 74 | 19 |
| C.2-B | 65 | 19 |
| C.2-C | 68 | 17 |
| C.2-D | 74 | 24 |
| C.2-E | 66 | 21 |
| Total conjunto | 494 | 134 |

Ocho archivos de pruebas.
Cero fallos, errores, warnings y skips.

C.2 aporta 347 nuevas aserciones en 100 grupos.

Integridad SHA256 de fuentes históricas: PASS.
Integridad antes y después de validación: PASS.
Validación con warnPartialMatchDollar activado.

Acumulado nominal del proyecto:
8887 previamente consolidadas + 494 focales = 9381.

La campaña conjunta de 9381 aserciones no se ha
ejecutado todavía.

## Limitaciones y obligaciones pendientes

- Integración de identidades canónicas F2-B.2
  con las bases numéricas.
- Selección de una única columna para cada átomo
  de potencia ordinaria según su grado efectivo.
- Correspondencia explícita de identificadores
  de filas entre todos los operandos.
- Estabilización de muestra común conforme a D123.
- Recalcular bases cuando cambia dicha muestra.
- No readmitir observaciones excluidas.
- Diferir errores globales provisionales cuando
  existan exclusiones individuales acreditadas
  que puedan resolverlos, conforme a T51.
- No excluir arbitrariamente filas para resolver
  una imposibilidad global de construcción.
- Cualificar desbordamientos, subdesbordamientos
  y productos de magnitudes extremas.
- Auditar entradas malformadas en interacciones
  y parámetros almacenados.
- Presupuesto agregado para bases, cachés,
  temporales y matrices acumulativas.
- Conectar obligatoriamente el preflight D125.
- Validar y declarar la dependencia splines
  en DESCRIPTION cuando corresponda.
- Paridad de codificación sin intercepto.
- Simple coding permanece bloqueado según D120.
- Estimabilidad mediante F1-C de perfiles
  con niveles no observados.
- Acreditación completa de T01-T56 pendiente.
- Sin integración GUI, Output u OMV.

El PASS de C.2 acredita los componentes focales
de construcción y evaluación, no la integración
numérica completa del constructor.

## Transferencia propuesta a F2-C.3

1. Resolver y comprobar el contexto semántico.
2. Obtener la unión de variables requeridas.
3. Aplicar filtros y exclusiones iniciales.
4. Ajustar provisionalmente las bases.
5. Detectar simultáneamente filas inválidas.
6. Repetir sobre la muestra reducida.
7. Terminar al alcanzar una muestra estable.
8. Conservar bases efectivas e IDs definitivos.
9. Mantener los límites de iteración de D123.
10. Transferir el resultado a F2-C.4.

F2-C.3 deberá distinguir errores globales
definitivos de errores que pueden resolverse
mediante exclusiones individuales ya acreditadas.

No se autoriza el ajuste OLS desde C.2.

Sin push ni consumo adicional de Codex.

## Evidencia local

/home/david/Software/saRa-experiments/F2-C/F2-C2-acceptance-20261215-230726
