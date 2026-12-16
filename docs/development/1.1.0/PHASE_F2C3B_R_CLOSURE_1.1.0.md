# F2-C.3-B — Estabilizacion automatica de la muestra

Fecha: 16 de diciembre de 2026.
Rama: feature/regression.
Base: d548b85.
Veredicto: PASS focal en R puro.

## 1. Contratos de referencia

- D61: precedencia de motivos de exclusion.
- D123: muestra analitica comun y estabilizacion.
- D124: prediccion especifica por bloque.
- D125: proteccion de recursos.
- Ratificacion F2-C.3/C.4 del 15 de diciembre.
- Cierre F2-C.3-A.

No se modifican las convenciones estadisticas
previamente ratificadas.

## 2. B.1 — Preparacion de muestra inicial

Archivo:
R/regression-builder-sample.R.

- Identificacion de variables originales requeridas.
- Union de predictores efectivos.
- Reutilizacion del motor historico F1-B.
- Conservacion del resultado original F1-B.
- Correspondencia explicita mediante IDs.
- Distincion de orden analitico y orden de ejecucion.
- Preflight sobre el numero real de filas analiticas.
- Exclusiones originales y filtros conservados.
- Bloqueo ante referencias no resueltas.

66 aserciones iniciales.

## 3. B.2 — Estabilizacion automatica

Archivo:
R/regression-builder-stabilize.R.

- Evaluacion iterativa de la muestra provisional.
- Exclusiones simultaneas acreditadas.
- Reduccion monotona de la muestra.
- Ausencia de readmision en una ejecucion.
- Reconstruccion de bases en cada iteracion.
- Maximo de N+1 evaluaciones.
- Conservacion de motivos multiples.
- Distincion entre errores globales provisionales
  y errores tecnicos terminales.
- Terminacion estructurada por muestra agotada.
- Reserva provisional para historial.
- Conservacion de las bases de la muestra estable.
- No conservacion de matrices provisionales
  en el historial.

88 aserciones iniciales.

## 4. B.3 — Mascaras y metadatos definitivos

Archivo:
R/regression-builder-masks.R.

- Mascaras iniciales y definitivas diferenciadas.
- Identidad y posiciones analiticas finales.
- Precedencia D61.
- Transformaciones validas, invalidas o no evaluadas.
- Conservacion de motivos originales.
- Registro de exclusiones por transformacion.
- Identificacion de la iteracion correspondiente.
- Recuentos reconciliados.
- Conservacion de candidatos historicos.
- Prediccion definitiva pendiente de F2-D.
- Rechazo de resultados terminales inconsistentes.

71 aserciones iniciales.

## 5. B.4 — Validacion adversarial

- Muestra comun para modelos acumulativos.
- Predictores exclusivos de bloques posteriores.
- Variables declaradas pero no utilizadas.
- Reconstruccion de bases centradas.
- Reinicio independiente al cambiar datos.
- T51 con estabilizacion automatica.
- T51 con fallo ortogonal controlado.
- T52 sin exclusiones arbitrarias.
- Verificacion de IDs, dimensiones y finitud.
- Verificacion de procedencia estructural.
- Rechazo de respuestas desalineadas.

56 aserciones adversariales iniciales.

### Incidencia detectada

La primera validacion B.4 produjo 1046/1051 PASS.

Los cinco incumplimientos pertenecian al mismo
escenario de una sola observacion analitica.

La causa fue la propagacion accidental del
nombre de una columna a la mascara logica de
filas de una interaccion.

Los valores numericos, dimensiones, identidades
y procedencias eran correctos.

### Correccion

R/regression-builder-interactions.R:

- row_valid = unname(row_valid)
- input_valid = unname(operand_valid)
- transform_valid = unname(row_valid)

No se relaja el validador terminal.

Se incorpora una prueba permanente con diez
aserciones para interacciones de una sola fila.

La correccion se limita a los atributos de
las tres mascaras.

Los tests historicos se conservan.

B.4: 66 nuevas aserciones en total.

## 6. Validacion consolidada

| Incremento | Aserciones nuevas |
|---|---:|
| B.1 | 66 |
| B.2 | 88 |
| B.3 | 71 |
| B.4 | 66 |
| Total C.3-B | 291 |
| C.3-A | 276 |
| Total C.3 | 567 |
| C.1/C.2 originales | 494 |
| Total conjunto F2-C | 1061 |

13 archivos.
238 grupos.
1061/1061 aserciones PASS.
Cero fallos, errores, warnings y skips.

Dos archivos historicos modificados de
forma justificada y verificada.

Resto de fuentes historicas: SHA256 PASS.
Integridad antes y despues: PASS.

Acumulado nominal:
8887 + 1061 = 9948.

No equivale a una nueva ejecucion integral
de las 9948 aserciones.

## 7. Obligaciones pendientes

- Vinculacion al contexto de ejecucion acreditado.
- Control de pesos activos A6.
- Construccion de matrices acumulativas C.4.
- Transferencia de matrices, respuesta e IDs a F1-C.
- Validacion de rango y estimabilidad.
- Prediccion y perfiles especificos por bloque.
- Paridad de codificacion sin intercepto.
- Revision de errores spline estaticos y dinamicos.
- Cualificacion de productos extremos.
- Proteccion de indices y estructuras del plan.
- Revision de estimaciones agregadas de recursos.
- Medicion del pico real de memoria.
- Dependencia splines en DESCRIPTION.
- Aceptacion integral T01-T56.
- No regresion integral.
- Auditoria y cierre formal F2.

La validacion terminal comprueba identidades,
dimensiones, finitud y procedencia, pero no
constituye un recalculo numerico independiente.

El presupuesto sigue siendo provisional.

## 8. Transferencia a C.4

Construir cada matriz acumulativa exclusivamente
sobre la muestra analitica comun estabilizada.

Conservar:

- Identidad y orden de componentes efectivos.
- Orden de columnas dentro de cada componente.
- Intercepto explicito segun especificacion.
- IDs y respuesta en identico orden.
- Bases ajustadas sobre la muestra definitiva.
- Procedencia de cada columna.
- Bloques vacios o sin cambios.
- Columnas conceptualmente distintas aunque
  sean numericamente redundantes.

No eliminar columnas por rango.
No rechazar exclusivamente por p >= n.

Aplicar las protecciones de recursos antes
de reservar matrices.

No ejecutar ajuste OLS dentro del constructor.

Sin Codex y sin push.

## Evidencia local

/home/david/Software/saRa-experiments/F2-C/F2-C3B-acceptance-20261216-120531
