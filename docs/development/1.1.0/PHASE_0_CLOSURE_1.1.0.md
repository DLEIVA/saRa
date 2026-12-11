# Cierre de Fase 0 de saRa 1.1.0

El expediente se organiza en `docs/development/1.1.0/` para dar al nuevo
análisis su propia especificación, decisiones, arquitectura, tareas y
evidencia. Los documentos generales enlazan a este expediente y conservan
el registro previo de 1.0.1.

| Tarea | Resultado y alcance |
|---|---|
| F0-A | PASS. Fast-forward de 100 commits desde `c94720b` hasta `7a19230cc6533e07d1911bd227f31f29b16dbe9a`. F0-E verificó el seguimiento local. Las comprobaciones remotas de F0-A no se repitieron. |
| F0-B | PASS estático. Historial y componentes inventariados. Véase la evidencia recuperable abajo. |
| F0-C | PASS. C1–C9 aprobados por el mantenedor, consolidados en la [especificación](SPECIFICATION_1.1.0.md). |
| F0-D | PASS condicionado y ratificado. Disponibilidad de componentes públicos acreditada por inspección. Edición y persistencia de términos transformados y casos nuevos, guardado por fila, invalidación y recálculo siguen pendientes de F1-A y cualificación del candidato. |
| F0-E | PASS documental. E1–E10 registradas. Verificación de alcance del diff, trazabilidad, enlaces internos y whitespace, incluidos archivos nuevos. Sin pruebas estadísticas, builds, GUI ni ejecución de F1-A. |
| F0-R | PASS condicionado. Revisión independiente de solo lectura. Identificó F0-R01 y F0-R02 (MEDIUM) y F0-R03 y F0-R04 (LOW). |
| F0-RF | PASS documental. El mantenedor autorizó corregir las cuatro incidencias. La [verificación focalizada](#revisión-y-corrección-documental) confirma su resolución documental. |
| Fase 0 | PASS documental definitivo. Las condiciones técnicas ratificadas en F0-D y la cualificación estadística y manual requieren evidencia en sus fases previstas. Commit y push documentales y ejecución de F1-A quedan preparados para autorizaciones independientes. |

## Revisión y corrección documental

| Incidencia | Resolución F0-RF |
|---|---|
| F0-R01 · MEDIUM | [A6](VALIDATION_1.1.0.md#pesos-activos-y-correspondencia-de-filas) exige comprobar pesos activos, entrega sin replicación, filtros, exclusiones, OLS y Output por fila en F1-A y repetirlo en F6 y F8. Incluye el tratamiento del bloqueo nativo. |
| F0-R02 · MEDIUM | El [contrato de predicción](ARCHITECTURE_1.1.0.md#predicción-e-intervalos) distingue las cantidades clásicas y HC. [F5-B](VALIDATION_1.1.0.md#predicción-f5-b) exige la comparación clásica, la salida conjunta, la invariancia bajo HC0–HC4 y la identificación de métodos que F6 verifica en jamovi. |
| F0-R03 · LOW | [Estado general](../STATUS.md) identifica la base 1.0.0 como traspaso histórico y dirige al estado vigente de 1.1.0. |
| F0-R04 · LOW | [Criterios metodológicos de F4](VALIDATION_1.1.0.md#documentación-metodológica-de-f4) obligatorios para F4-A y F4-B, con HMC histórico en su función complementaria. |

F0-RF verificó C1–C9 y E1–E10, la correspondencia entre arquitectura, tareas y validación, los enlaces internos, la preservación del contenido histórico, `git diff --check` y el whitespace de los archivos nuevos. El alcance se limita a documentación. HEAD, índice y referencias locales intactos. Sin incidencias documentales HIGH, MEDIUM o LOW pendientes en este alcance. F1-A, las pruebas estadísticas y las compilaciones quedan sin ejecutar.

## Seguimiento de las condiciones de F0-D

La prueba posterior [F1-A](PHASE_F1A_CLOSURE_1.1.0.md) acreditó en el
prototipo Linux la edición y persistencia de términos y casos (A1–A2, A5),
el mapeo por fila (A3), la invalidación (A4), la reapertura, recálculo y
convivencia (A5), y el ajuste sin ponderación con pesos activos (A6).
Siguen pendientes las correspondientes verificaciones del análisis
productivo en F6 y F8, incluida la cualificación Windows y el seguimiento
F1A-01 y F1A-02. El cuadro de cierre anterior refleja el estado de Fase 0
en el momento de su ratificación.

## Evidencia histórica de F0-B

- En `832e8c3`, `2a41569` y `1a03be6` aparecen RESET, ACF y la cabecera del complemento. `d56c3d0` amplía diagnósticos y pruebas. El último archivo completo de diagnósticos se conserva desde `0e09e77` en la punta catalana `18a1434`.
- `18a1434:R/linreg.b.R` y `jamovi/linreg.a.yaml` describen un add-on que consume modelos de `jmv::linReg` y altera su presentación. Sirven de referencia para salidas. En la auditoría no se localizaron motor independiente, constructor de polinomios o splines, DFFITS, DFBETAS ni VIF/GVIF propios.
- `cc15a0d` retira el add-on y el puente privado de imágenes. `c94720b`, destino de `v1.0.0`, conserva `R/regression-diagnostics.R` y cinco bloques de pruebas dedicadas en `tests/testthat/test-audit-statistics.R`. `f2c832f` elimina los auxiliares inactivos y car, lmtest, plyr y latex2exp como dependencias directas.
- F0-B clasificó la ACF numérica como reutilizable directamente, la normalidad, extracción básica de influencia y varias geometrías como adaptables. Ajuste independiente, contratos de resultados e integración requieren desarrollo. DW y heterocedasticidad requieren revisión de sus métodos y oráculos.
- `18a1434:audit/i18n/CIERRE_VALIDACION_1.1.0.md` informa de 372 comprobaciones históricas, revisión GUI y OMV. Carece de SHA exacto ejecutado y versiones exactas del entorno. Esta evidencia histórica no califica el nuevo análisis. La [matriz de recuperación](ARCHITECTURE_1.1.0.md#recuperación-histórica) identifica fuentes, destinos y pruebas nuevas.

## Trazabilidad de aceptación

| Alcance | Localización | Fase que obtiene evidencia |
|---|---|---|
| C1 | [Muestra](SPECIFICATION_1.1.0.md#c1-muestra-analítica) | F1, F6, F8 |
| C2 | [Constructor](SPECIFICATION_1.1.0.md#c2-constructor-de-modelos) | F1-A, F2, F6 |
| C3 | [Inferencia](SPECIFICATION_1.1.0.md#c3-ajuste-e-inferencia) | F1, F3 |
| C4 | [Diagnósticos](SPECIFICATION_1.1.0.md#c4-diagnósticos) | F4 |
| C5 | [Simulación](SPECIFICATION_1.1.0.md#c5-durbinwatson-y-simulaciones) | F4-B |
| C6 | [Influencia](SPECIFICATION_1.1.0.md#c6-influencia) | F5-A, F6 |
| C7 | [Dependencias](SPECIFICATION_1.1.0.md#c7-dependencias) | F1-A, F3–F4, F8 |
| C8 | [Complementos](SPECIFICATION_1.1.0.md#c8-funcionalidades-complementarias) | F3-B, F5, F6 |
| C9 | [Predicciones](SPECIFICATION_1.1.0.md#c9-predicciones) | F1-A, F5-B, F6, F8 |
| E1–E10 | [Ratificación y decisiones pendientes](DECISIONS_1.1.0.md) | [Tareas](TASKS_1.1.0.md) y [criterios de prueba](VALIDATION_1.1.0.md) |

F0-E partió del árbol limpio, con HEAD y `origin/feature/regression` en
`7a19230` y `v1.0.1` en `5f217be3ef26456b7a249eba22c28182aa1c1387`.
Git 2.34.1 y Rscript 4.6.2. La referencia de código para este traspaso sigue
siendo ese HEAD. Los cambios documentales se dejan sin preparar en el índice
ni confirmar en un commit. [Estado para continuar](STATUS_1.1.0.md)
