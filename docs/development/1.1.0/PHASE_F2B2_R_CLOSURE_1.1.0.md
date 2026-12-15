# F2-B.2 — Cierre del motor de expansión estructural R

Fecha: 15 de diciembre de 2026.
Rama: feature/regression.
Base: 9f46b02.
Veredicto: PASS en el alcance estructural R.

## Implementación

- B.2-A: identidad estructural canónica, normalización de
  parámetros, productos y combinación de potencias compatibles.
- B.2-B: cierre jerárquico fuerte y preservación de unidades
  funcionales y factores.
- B.2-C: expansión intrínseca de bases, acumulación por bloques,
  prefijos efectivos, procedencias explícitas y automáticas,
  redundancias, dependencias y protección agregada de recursos.

La API de entrada para términos es
.saraRegressionExpansionTerm() y para modelos acumulativos
.saraRegressionExpansionBlocks().

Marginality() es una operación interna de cierre jerárquico,
no la API completa de expansión de solicitudes.

## Interpretación metodológica

Se distingue la expansión intrínseca de las bases solicitadas
de la incorporación automática de términos por marginalidad.

Una base ordinaria de grado d contiene las potencias 1,...,d.
En modo restringido se preservan todos los componentes
intrínsecos de las bases solicitadas, sin incorporar efectos
marginales no solicitados.

Una interacción entre una base ordinaria de grado 2 y Z
contiene XZ y X²Z. En jerarquía fuerte se incorporan además
X, X² y Z cuando no estén presentes.

Para potencias compatibles de la misma variable, grado 2
por grado 3 produce intrínsecamente los grados 2,...,5.
La jerarquía fuerte incorpora también el grado 1.

Interpretación fundamentada en el contrato F2, D102-D110,
D118, D122 y los escenarios T17, T20-T25 y T50.

Las bases ortogonales, spline y factoriales permanecen
como unidades estructurales hasta F2-C.

## Acumulación y procedencias

- Los componentes existentes no se duplican.
- La primera incorporación conserva bloque y procedencia.
- Las solicitudes redundantes conservan todas sus procedencias.
- Una solicitud explícita posterior no modifica retroactivamente
  los prefijos ni la procedencia de primera incorporación.
- Se preservan bloques vacíos y bloques sin incremento efectivo.
- La reconstrucción parte de las solicitudes actuales.
- Las variables predictoras requeridas proceden exclusivamente
  de las solicitudes efectivas y sus dependencias.

No se modifica la declaración persistente ni se reutilizan IDs.

## Validación

| Suite | Archivos | Grupos | Aserciones PASS |
|---|---:|---:|---:|
| F1-B/C históricas | 10 | 71 | 6427 |
| Núcleo estructural | 1 | 8 | 202 |
| Arquitectura F2-B.1 | 11 | 105 | 1604 |
| Expansión F2-B.2 | 3 | 45 | 250 |
| Total | 25 | 229 | 8483 |

B.2-A: 52 aserciones.
B.2-B: 50 aserciones.
B.2-C: 148 aserciones.

Cero fallos, errores, warnings y skips de testthat.
Identidad SHA256 de fuentes antes y después de la campaña.

Evidencia local:
F2-B.1/F2-B.2-acceptance-20261215-214903.

## Límites y transferencia

Los presupuestos de combinaciones y bytes son configurables
y provisionales. La estimación de memoria estructural es
un indicador preventivo, no una cota certificada del consumo.

T56 se ha comprobado en su vertiente estructural.
La protección de columnas efectivas, matrices, copias,
descomposiciones y covarianzas corresponde a F2-C.

La comprobación de eliminación y reordenación utiliza
declaraciones independientes; no acredita todavía las
transiciones persistentes de edición de F2-B.3.

Quedan pendientes la revisión individual R6 de la matriz
T01-T56 y la aceptación nativa de jamovi.

No se acredita ajuste, anidamiento numérico, inferencia,
GUI, exportación, Output ni publicación del módulo.

## Siguiente fase

F2-B.3: transiciones persistentes de edición estructural,
previsualización, confirmación, cancelación, dependencias,
historial e invalidación de propuestas obsoletas.

Reutilizar la arquitectura aceptada de F2-B.1 y el motor
estructural de F2-B.2.
