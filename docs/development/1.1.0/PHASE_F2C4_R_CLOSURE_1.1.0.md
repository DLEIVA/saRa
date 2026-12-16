# F2-C.4 — Matrices acumulativas y transferencia a F1-C

Fecha: 16 de diciembre de 2026.
Rama: feature/regression.
Base: 882b80c.
Veredicto: PASS focal en R puro.

## 1. Contratos de referencia

- D61: motivos y precedencia de exclusiones.
- D123: muestra analitica comun estabilizada.
- D124: prediccion especifica por bloque.
- D125: proteccion de recursos.
- D62-D75: rango, estimabilidad y resolucion numerica.
- Ratificacion F2-C.3/C.4 del 15 de diciembre.
- Cierres F2-C.1, C.2, C.3-A y C.3-B.

Se conservan las convenciones previamente ratificadas.

## 2. C.4.1 — Matrices acumulativas

Archivo:
R/regression-builder-matrices.R.

Interfaces:

- .saraRegressionBuilderMatrixLayout
- .saraRegressionBuilderMatrixResources
- .saraRegressionBuilderCumulativeMatrices

Propiedades acreditadas:

- Muestra analitica comun para todos los bloques.
- Identidad y orden de observaciones.
- Respuesta alineada con las matrices.
- Intercepto explicito segun especificacion.
- Orden acumulativo de componentes.
- Conservacion de columnas redundantes.
- Ausencia de reduccion automatica por rango.
- Construccion admisible con p mayor o igual que n.
- Validacion de dimensiones y prefijos.
- Proteccion agregada antes de reservar matrices.
- Rechazo de resultados numericos no finitos.
- Terminacion estructurada ante muestra vacia.
- Determinismo e inmutabilidad.

66 aserciones nuevas.

## 3. C.4.2 — Transferencia y procedencias

Archivo:
R/regression-builder-transfer.R.

Interfaces:

- .saraRegressionBuilderColumnCatalog
- .saraRegressionBuilderTransfer

Propiedades acreditadas:

- Catalogo global de columnas.
- Identidad posicional interna.
- Correspondencia con componentes canonicos.
- Identidad de bases y columnas de operandos.
- Procedencia estructural.
- Identificacion del primer bloque.
- Conservacion de parametros ajustados.
- Correspondencia exacta con las mascaras finales.
- Argumentos explicitos para F1-C.
- Ausencia de ajuste dentro del constructor.
- Ausencia de autorizacion productiva implicita.
- Reserva adicional para metadatos.

57 aserciones nuevas.

## 4. C.4.3-A/B/C — Aceptacion integrada

### Marginalidad

Escenario A:

1, X, Z, XZ, X^2, X^3.

6 columnas.
18 observaciones.
Rango 6.

Escenario B:

1, X, Z, XZ, X^2, X^3, X^2Z, X^3Z.

8 columnas.
18 observaciones.
Rango 8.

Ambos respetan jerarquia fuerte.

El primero contiene un polinomio cubico y
una interaccion lineal independientes.

El segundo contiene la interaccion de una
base cubica con otro predictor.

Se verifica la diferencia mediante matrices
de referencia explicitas.

Se acredita el anidamiento de ambos disenos.

### Bloques

- Bloque posterior vacio.
- Solicitud estructuralmente redundante.
- Bloque inicial con solo intercepto.
- Conservacion de identidad y columnas.

### Bases funcionales

- Polinomios ortogonales.
- Splines naturales.
- B-splines.
- Interacciones completas.
- Correspondencia numerica y estructural.

Las referencias funcionales usan stats::poly,
splines::ns y splines::bs.

83 aserciones nuevas.

## 5. C.4.3-D — Integracion efectiva con F1-C

La invocacion del motor OLS se realiza
exclusivamente en las pruebas.

Se conservan las interfaces existentes:

- .saraRegressionFit
- .saraRegressionCompare
- .saraRegressionEstimability
- .saraRegressionEvaluate

Controles:

- Ajuste de rango completo.
- Identificabilidad.
- Valores ajustados.
- RSS y grados de libertad.
- Comparacion de modelos de 6 y 8 columnas.
- Comparacion de bloques acumulativos.
- Muestra comun tras exclusiones.
- Rango deficiente.
- Estimabilidad de combinaciones lineales.
- Rechazo de indices de procedencia permutados.
- Rechazo de indices de procedencia repetidos.
- Verificacion del orden canonico de productos.

### Incidencia de aceptacion

Primera ejecucion:

1332/1334 PASS.

Dos incumplimientos en comparaciones
directas con stats::lm.fit.

Tres coeficientes y dos residuos proximos
a cero se devolvian como NA.

El diagnostico confirmo la clasificacion
precision_insufficient de F1-C.

No se identifico un error de transferencia.

Se conserva el escenario original y se
comprueba explicitamente la distincion
entre identificabilidad y resolucion numerica.

Se incorpora otro escenario de rango completo
con magnitudes numericamente resueltas.

Discrepancias maximas observadas:

- Coeficientes: 1.998401e-15.
- Residuos: 2.955969e-15.

No se modifica F1-C.
No se amplian tolerancias.
No se sustituyen NA por ceros.

### Estimabilidad

Diseno de cuatro columnas con rango 2.

Los cuatro coeficientes individuales
no son estimables.

Las dos sumas de coeficientes correspondientes
a columnas identicas son estimables.

Valores de referencia:

- Primera suma: 2.5.
- Segunda suma: 3.5.

Ambas magnitudes resueltas numericamente.

107 aserciones nuevas netas en C.4.3-D,
incluidas las revisiones de aceptacion.

## 6. Validacion consolidada

| Incremento | Aserciones nuevas |
|---|---:|
| C.4.1 | 66 |
| C.4.2 | 57 |
| C.4.3-A/B/C | 83 |
| C.4.3-D y revisiones | 107 |
| Total C.4 | 313 |

Validacion conjunta F2-C:

- 14 archivos.
- 280 grupos.
- 1374/1374 aserciones PASS.
- Cero fallos.
- Cero errores.
- Cero warnings.
- Cero skips.

Integridad de fuentes anteriores: PASS.
Integridad SHA256 antes y despues: PASS.

Sin modificaciones de fuentes previamente
consolidadas en F2-C.3-B.

Acumulado nominal:

8887 + 1374 = 10261.

No equivale a una nueva ejecucion integral
de las 10261 aserciones.

## 7. Obligaciones pendientes

El cierre es focal y no equivale a la
aceptacion integral de F2 ni a una
autorizacion de ajuste productivo.

Pendientes:

- F2-D: perfiles y prediccion por bloque.
- Vinculacion al contexto acreditado.
- Control de pesos activos A6.
- Conservacion de identidad del contexto.
- Revision de errores spline estaticos y dinamicos.
- Cualificacion de productos numericos extremos.
- Paridad de codificacion sin intercepto.
- Proteccion de indices y estructuras previas.
- Revision completa de estimaciones D125.
- Medicion del pico real de memoria.
- Dependencia splines en DESCRIPTION.
- Revision de coherencia numerica de procedencias.
- Cualificacion multiplataforma de la resolucion.
- F2-E: aceptacion integral T01-T56.
- No regresion integral.
- F2-F: auditoria y correcciones.
- F2-G: cierre formal.

El presupuesto agregado sigue siendo
una estimacion conservadora provisional.

Los identificadores posicionales no sustituyen
las identidades estructurales persistentes.

## 8. Transferencia a F2-D

Se dispone de:

- Muestra comun estabilizada.
- Matrices acumulativas.
- Identidades de observaciones.
- Respuesta alineada.
- Mascaras iniciales y finales.
- Motivos multiples de exclusion.
- Historial de estabilizacion.
- Parametros efectivos de las bases.
- Catalogo de columnas.
- Procedencias estructurales y numericas.
- Argumentos compatibles con F1-C.
- Planificacion provisional de recursos.

F2-D debe reconstruir perfiles y filas
de prediccion con los parametros ajustados
sobre la muestra comun, sin reestimarlos.

Cada bloque tendra sus propios candidatos
a prediccion.

Se distinguira entre:

- Candidatura.
- Validez de transformaciones.
- Estimabilidad.
- Disponibilidad numerica.
- Autorizacion de Output.

La ausencia de respuesta por si sola
no impide la candidatura a prediccion.

Las observaciones filtradas no reciben Output.

Sin Codex y sin push.

## Evidencia local

/home/david/Software/saRa-experiments/F2-C/F2-C4-acceptance-20261216-122455
