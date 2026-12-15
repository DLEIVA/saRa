# F2-C.3/C.4 — Ratificación operativa

Fecha: 15 de diciembre de 2026.
Rama: feature/regression.
Base técnica: 9257bf7.
Estado: RATIFICADO POR EL RESPONSABLE DEL PROYECTO.

## 1. Objeto y alcance

Concretar la implementación de D123 y D125,
incluyendo los escenarios T51 y T52, y preservar
D61, D118, D124 y los contratos F1-B/F1-C.

La presente ratificación no modifica las decisiones
estadísticas D11-D125 previamente aceptadas.

No constituye aceptación técnica de F2-C.3/C.4
ni acredita el cumplimiento integral de D125.

No se inicia implementación en este incremento
documental.

## 2. Diez reglas operativas ratificadas

### R01. Muestra analítica común

Todos los bloques acumulativos deben compartir
exactamente los mismos IDs analíticos y en el
mismo orden.

Obtener la unión de variables originales requeridas
por todos los componentes efectivos, incluidos
los generados automáticamente por la jerarquía.

Reutilizar F1-B para las exclusiones iniciales,
conservando filtros, máscaras y motivos.

### R02. Exclusión simultánea

En cada iteración, obtener la unión de las filas
con invalidez individual acreditada mediante las
transformaciones requeridas.

Excluirlas simultáneamente.

Conservar motivos múltiples, procedencias e IDs,
respetando la precedencia D61.

No confundir un error global de construcción
con una invalidez individual.

### R03. Sin readmisión

Las filas retiradas durante la estabilización
no pueden reincorporarse en la misma ejecución.

Los cambios en datos, filtros, opciones o
especificación reinician el proceso desde la
muestra activa correspondiente.

### R04. Reconstrucción completa

Cuando cambia la muestra, invalidar todas las
bases provisionales y la caché asociada.

Reconstruir los parámetros dependientes de ella:
centros, recurrencias ortogonales, nudos y
fronteras automáticos, entre otros.

Conservar las declaraciones semánticas que
no dependen de la muestra, como niveles y
referencias de factores.

Las bases definitivas deben corresponder
exclusivamente a la muestra común estable.

### R05. Resolución de T51

Los errores globales de construcción que dependen
de la muestra pueden mantenerse provisionalmente
pendientes mientras se completan comprobaciones
individuales viables y seguras.

No abortar prematuramente si una transformación
individual todavía puede acreditar exclusiones.

Si existen exclusiones justificadas, reducir
simultáneamente la muestra y reevaluar.

La retirada de filas nunca puede fundamentarse
únicamente en conseguir que una base global
sea construible.

Los errores estructurales, semánticos y de
recursos no se someten a este mecanismo.

### R06. Resolución de T52

Cuando existe una imposibilidad global y no hay
exclusiones individuales acreditadas que motiven
otra iteración, devolver un error estructurado.

No reducir grados, modificar nudos, sustituir
familias de bases ni buscar subconjuntos
convenientes de observaciones.

### R07. Terminación garantizada

Con N observaciones analíticas provisionales,
realizar como máximo N+1 evaluaciones.

Cada iteración no terminal debe reducir
estrictamente la muestra.

Registrar IDs iniciales, IDs retirados, motivos,
errores globales provisionales y parámetros
definitivos.

Ante agotamiento de muestra, devolver un estado
estructurado sin autorizar el ajuste.

### R08. Recursos agregados

Aplicar D125 antes de las expansiones y reservas
relevantes.

Considerar conjuntamente matrices de bases,
interacciones, cache, temporales, matrices
acumulativas y costes posteriores del motor.

Los presupuestos deben ser inyectables en pruebas.

Ante insuficiencia, devolver un estado estructurado
sin truncar ni modificar la especificación.

### R09. Sin restricciones estadísticas arbitrarias

No rechazar un modelo exclusivamente porque
el numero de columnas sea igual o superior
al numero de observaciones.

Conservar columnas conceptualmente distintas,
aunque sean redundantes numericamente.

Delegar rango, estimabilidad y anidamiento
efectivo en F1-C.

### R10. Separación de ajuste y predicción

Mantener una muestra común para el ajuste
de todos los modelos acumulativos.

Determinar candidatos a predicción mediante
mascaras especificas de cada bloque, según D124.

La ausencia de respuesta por si sola no impide
ser candidato a predicción.

Las filas filtradas nunca reciben Output.

Distinguir candidatura, estimabilidad y
disponibilidad numerica de una predicción.

## 3. Protección de recursos D125

Se ratifican cuatro niveles de protección.

| Nivel | Momento | Alcance |
|---|---|---|
| R1 | Antes de expansión | Componentes, dimensiones y productos cartesianos |
| R2 | Antes de bases | Bases, cache y temporales de construcción |
| R3 | Antes de matrices | Interacciones y matrices acumulativas |
| R4 | Antes de ajuste | Copias, QR, covarianzas y recursos del motor |

Las comprobaciones de C.1 y C.2 deben integrarse
como puertas obligatorias del constructor.

Los costes agregados deben considerar objetos
simultáneamente residentes y evitar duplicar
contablemente bases realmente compartidas.

No utilizar el presupuesto individual de cada
componente como garantía del presupuesto global.

Si una cota superior puede sobreestimar el coste
real por duplicidades, distinguirla de un conteo
exacto antes de decidir el bloqueo.

Los límites estructurales de expansión permanecen
aplicables independientemente del presupuesto
de matrices.

Un límite técnico no justifica retirar filas
para intentar reducir el coste del modelo.

Los presupuestos definitivos de producción y
las mediciones de memoria real siguen pendientes.

Las estimaciones actuales no garantizan el pico
real de memoria de R.

## 4. Escenario crítico T51

IDs: 101, 102, 103, 104, 105, 106.

X: 1, 2, 3, 4, 5, 1e200.

Transformaciones requeridas:

- Polinomio ordinario de grado 2.
- Polinomio ortogonal de grado 2.

Resultado esperado:

1. X al cuadrado no es finito en el ID 106.
2. La retirada de 106 se acredita mediante
   esta invalidez individual.
3. Un eventual fallo global provisional de
   poly no provoca una terminación prematura.
4. Reconstruir ambas bases sobre 101-105.
5. Conservar recurrencias ortogonales ajustadas
   exclusivamente sobre esos cinco IDs.
6. No readmitir 106.
7. Obtener una muestra común estable.

La aceptación exige ejecutar el constructor
integrado, no solamente probar ambas familias
de bases por separado.

## 5. Escenario de contraste T52

Polinomio ortogonal de grado 3 con solo tres
valores distintos en la muestra.

Resultado esperado:

- Error global estructurado.
- Ninguna retirada arbitraria de observaciones.
- Ninguna reducción automática de grado.
- Ninguna sustitución de familia.
- Ninguna autorización de ajuste.

## 6. Algoritmo operativo

1. Validar especificación y referencias semánticas.
2. Validar contexto de ejecución, filtros y pesos.
3. Aplicar protección estructural R1.
4. Determinar variables efectivas requeridas.
5. Obtener muestra provisional mediante F1-B.
6. Aplicar protección de recursos R2/R3.
7. Crear cache propia de la iteración.
8. Construir y evaluar transformaciones viables.
9. Registrar invalidaciones individuales.
10. Registrar errores globales de construcción.
11. Completar comprobaciones independientes seguras.
12. Si hay exclusiones justificadas, reducir muestra,
    invalidar cache y repetir.
13. Sin exclusiones, resolver errores globales.
14. Si no existen errores, declarar muestra estable.
15. Conservar IDs, respuesta y parámetros efectivos.
16. Transferir a construcción matricial F2-C.4.
17. Aplicar protección R4 antes del futuro ajuste.

La precedencia de estados estructurales,
semánticos y técnicos debe impedir resultados
parciales presentados como aceptados.

## 7. Transferencia a F2-C.4

La interfaz entre C.3 y C.4 debe transportar:

- Identidad de especificación y contexto.
- IDs originales y orden analítico definitivo.
- Respuesta alineada con dichos IDs.
- Mascaras iniciales y definitivas.
- Motivos de exclusión e historial de iteraciones.
- Identidades canónicas de componentes F2-B.2.
- Bases ajustadas y parámetros efectivos.
- Correspondencia entre átomos y columnas.
- Procedencias y orden de productos.
- Advertencias y diagnósticos.
- Plan de recursos y costes agregados.

C.4 debe preservar las identidades y el orden
de columnas de cada bloque acumulativo.

La igualdad del numero de filas no acredita
por si sola su correcta alineación.

## 8. Criterios mínimos de aceptación

| Escenario | Comprobación |
|---|---|
| T30 | Exclusión por predictor de bloque posterior |
| T31 | Filtros e IDs originales |
| T32 | Desbordamiento individual |
| T33 | Bases compartidas sobre muestra definitiva |
| T39 | Invalidación al cambiar datos u opciones |
| T40 | Determinismo |
| T51 | Recuperación por exclusión acreditada |
| T52 | Error global sin exclusiones arbitrarias |
| T53 | Candidatos específicos de cada bloque |
| T54 | Filtros, transformación y Output por modelo |
| T55 | Dimensiones exactas y costes anticipados |
| T56 | Bloqueo previo sin asignación masiva |

Pruebas adicionales:

- Exclusiones simultaneas con motivos múltiples.
- Estabilización con varias iteraciones.
- Muestra completamente agotada.
- Independencia del orden de evaluación.
- Invalidez en productos de interacciones.
- Correspondencia exacta de IDs entre operandos.
- Invalidación de parámetros y cache al reducir N.
- Insuficiencia del presupuesto agregado aunque
  los componentes individuales sean admisibles.
- Ausencia de readmisión durante una ejecución.
- Reinicio correcto ante cambios de contexto.
- Conservación de columnas deficientes de rango.

Distribuir las comprobaciones entre C.3, C.4,
F2-D y F2-E según corresponda.

## 9. Estado técnico de partida

F2-B.3:
8887 aserciones previamente consolidadas.

F2-C.1:
147 aserciones focales.

F2-C.2:
347 aserciones focales.

Validación conjunta C.1/C.2:
494/494 aserciones, 134 grupos, 8 archivos.
Cero fallos, errores, warnings y skips.

Acumulado nominal:
9381 aserciones.

La campaña conjunta de 9381 aserciones sigue
pendiente de ejecución.

HEAD técnico de partida:
9257bf7e2d35450c6690c2b0a6cd499b80486273.

## 10. Pendientes y autorización

La revisión de D123, D125, T51 y T52 queda
completada y ratificada metodológicamente.

Quedan pendientes:

- Implementación F2-C.3.
- Implementación F2-C.4.
- Cualificación de recursos agregados.
- Integración de identidades y contexto semántico.
- Validación integral T01-T56.
- No regresión conjunta.
- Auditoría y cierre formal de F2.
- Obligaciones pendientes de integración nativa.

La siguiente sesión comenzara con la integración
numérica de identidades y bases para F2-C.3.

Este incremento es exclusivamente documental.
Sin cambios productivos, sin Codex y sin push.
