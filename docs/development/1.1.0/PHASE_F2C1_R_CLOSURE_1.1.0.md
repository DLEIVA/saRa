# F2-C.1 — Protección anticipada de recursos

Fecha: 15 de diciembre de 2026.
Rama: feature/regression.
Base: e763680.
Veredicto: PASS focal en R puro.

## Preparación F2-C.0

Revisión del contrato F2, decisiones D11-D125,
matriz T01-T56 y funciones reutilizables.

Generación de referencias numéricas independientes
para 34 escenarios, con controles internos PASS.

Evidencia:
F2-C/F2-C0-oracles-20261215.

Las referencias son parciales y no constituyen
aceptación productiva de los escenarios.

## Implementación F2-C.1

Archivo:
R/regression-builder-resources.R.

### C.1-A/B — Aritmética segura

- Validación de cantidades enteras representables.
- Sumas y productos con protección de capacidad.
- Conteo anticipado de dimensiones.
- Presupuestos de memoria inyectables.
- Separación de matriz, copias, QR y covarianza.
- Protección de dimensiones superiores a capacidad R.
- Intercepto explícito.
- Ausencia de restricciones arbitrarias por p >= n.

### C.1-C — Dimensiones de bases y bloques

- Anchuras de potencias, polinomios ortogonales,
  factores, B-splines y splines naturales.
- Productos de anchuras para interacciones.
- Consumo de identidades estructurales F2-B.2.
- Conteo de componentes sin duplicar solicitudes.
- Presupuestos individuales y acumulados por bloque.
- Rechazo de df spline inferior al mínimo necesario.

### C.1-D — Preflight integral

- Cotas previas a la expansión estructural.
- Reconocimiento de solicitudes equivalentes.
- Bloqueo anticipado cuando la dimensión exacta
  acredita insuficiencia de recursos.
- Expansión protegida cuando la cota superior
  puede sobreestimar las dimensiones reales.
- Conteo exacto posterior a la deduplicación.
- Ninguna construcción de matrices ni ajuste OLS.

## Referencias T55 y T56

T55:
64 columnas, 1000 filas, 512000 bytes de matriz.

T56:
531441 columnas, 10000 filas,
42515280000 bytes de matriz.

T56 se bloquea antes de materializar la expansión
cuando el presupuesto inyectado es insuficiente.

Se verifica adicionalmente un diseño que supera
la capacidad entera de dimensiones de R.

## Validación focal

| Suite | Aserciones PASS |
|---|---:|
| builder-resources | 70 |
| builder-resource-blocks | 37 |
| builder-resource-preflight | 40 |
| Total | 147 |

Tres archivos y 34 grupos.
Cero fallos, errores, warnings y skips.

Se corrigió una coincidencia parcial de nombres
mediante un campo expansion explícitamente NULL.

Revalidación con warnPartialMatchDollar activado.

Integridad SHA256 antes y después: PASS.
Integridad de las fuentes aceptadas en F2-B.3: PASS.

Evidencia:
F2-C/F2-C1-acceptance-20261215-225607.

## Validación acumulada

F2-B.3: 8887 aserciones previamente consolidadas.
F2-C.1: 147 nuevas aserciones focales.

Total nominal: 9034 aserciones en 34 archivos
y 329 grupos.

La campaña conjunta de 9034 aserciones no se ha
ejecutado todavía. Se reserva para F2-C/F2-E.

## Límites y obligaciones pendientes

- Las estimaciones de memoria son aproximaciones
  de planificación, no garantías de pico real.
- Contabilizar bases intermedias, cachés, temporales,
  matrices de perfiles y costes de estabilización.
- Obtener cardinalidades de factores directamente
  de las referencias semánticas acreditadas.
- Verificar codificación con y sin intercepto
  conforme al contrato y D18.
- Auditar casos límite de aritmética representable,
  entradas inválidas y cotas de múltiples solicitudes.
- Cualificar multiplicidades, orden de nudos,
  fronteras y parámetros spline incompatibles.
- Medir y ratificar presupuestos de producción.
- Integrar el preflight como puerta obligatoria
  del constructor numérico.
- Mantener D125 en F2-C/D/E.

El PASS focal no acredita todavía el cumplimiento
integral de D125 ni la aceptación completa T55/T56.

## Transferencia propuesta a F2-C.2

C.2-A: potencias ordinarias y centrado explícito.
C.2-B: polinomios ortogonales y recurrencia ajustada.
C.2-C: factores, niveles declarados y dummy coding.
C.2-D: B-splines y splines naturales.
C.2-E: productos de columnas y bases compartidas.

Separar errores globales de construcción y motivos
individuales de invalidez de transformación.

Conservar la parametrización ajustada para F2-D.

F2-C.3 estabilizará la muestra común según D123.
F2-C.4 construirá las matrices acumulativas.

No modificar F1-B/C ni los contratos ya aceptados
sin justificación y autorización específica.

La implementación posterior y las convenciones
metodológicas pendientes requieren ratificación.
