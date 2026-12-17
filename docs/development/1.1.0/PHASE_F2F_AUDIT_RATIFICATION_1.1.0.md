# F2-F — Ratificación de la auditoría independiente

Fecha: 17 de diciembre de 2026.

## Identidad y alcance

- Rama: `feature/regression`.
- Candidato: `0f8ab5caaa91aafd85da5cbc50e037a3c85d8bd1`.
- Entorno: R 4.6.2, Ubuntu 22.04.5 LTS.
- Alcance: núcleo estadístico y constructor R.
- Veredicto técnico propuesto: **PASS-R/Linux**.
- Aceptación formal del mantenedor: pendiente.
- Cierre F2-G: pendiente.

## Evidencia consolidada

| Componente | Resultado |
|---|---:|
| Escenarios contractuales F2-E | 56/56 PASS-R |
| Controles registrados F2-E | 4915/4915 |
| Baterías independientes F2-F | 17/17 |
| Controles independientes F2-F | 24083/24083 |
| Archivos de pruebas permanentes | 52/52 |
| Casos de prueba permanentes | 722 |
| Aserciones permanentes | 12452/12452 |
| Expedientes F2-F verificados en B1 | 27/27 |
| Huellas verificadas en B1 | 440/440 |
| Artefactos del registro R03-E | 4/4 |

Los recuentos corresponden a conjuntos de pruebas distintos.
No se interpretan como escenarios estadísticos mutuamente
independientes. Se excluyen del recuento las repeticiones
de baterías corregidas.

El registro activo de F2-E coincide byte a byte con el
registro definitivo R03-E. T50 es la única fila modificada
en dicha ratificación.

## Hallazgos y limitaciones

### OBS-01 — Disponibilidad de predicciones B-spline

Clasificación propuesta: LOW, no bloqueante.

En un diseño de rango completo de 18 columnas y 1000 filas,
el perfil ID 998 es estimable, pero la evaluación funcional
devuelve `precision_insufficient`. El ajustado y el residuo
están disponibles. El ajustado concuerda con la referencia
OLS independiente a la precisión examinada.

D123 y T54 distinguen estimabilidad, candidatura y
disponibilidad. No se acredita incumplimiento contractual.

Transferencia a F5: estudiar recuperación certificada de
perfiles analíticos sin alterar las garantías numéricas.

### OBS-02 — D125

PASS técnico provisional.

Se acredita aritmética protegida, rechazo anticipado T56,
protecciones acumulativas y mediciones efectivas en los
pipelines ordinarios y funcionales examinados.

Las reservas internas no son un límite físico garantizado
de memoria RSS. Quedan pendientes los umbrales productivos,
la caracterización adicional de diseños deficientes con
R02 activo y la cualificación nativa y multiplataforma.

### Incidencias del instrumental

- AUD-01: comparador de splines, corregido y ratificado.
- AUD-02: directorio de pruebas, corregido y ratificado.
- AUD-03: recuento R02, corregido y ratificado.

Las evidencias originales y sus ratificaciones se conservan.

No se han confirmado defectos productivos HIGH o MEDIUM
en el alcance auditado. No se ha modificado el núcleo R
durante F2-F.

## Obligaciones no canceladas

- D18: paridad jmv T01-T05.
- T38: persistencia OMV efectiva en F6/F8.
- T39 y T54: invalidación y Output nativos.
- T45/D120: simple coding permanece bloqueado y no cualificado.
- A6: pesos activos y comportamiento nativo.
- A-02: identidad física y revinculación.
- D-01/D-02: integración y confirmación nativas.
- D-04/D125: cualificación de recursos.
- E-01/E-02: avisos, estados y traducciones EN/ES/CA.
- D117: API pública y comportamiento nativo.
- F3: inferencia, contrastes y márgenes de precisión.
- F4: supuestos.
- F5: influencia, efectos y predicciones.
- F6/F8: integración y aceptación nativa y multiplataforma.

Los 56 PASS-R no constituyen una aceptación de las
funcionalidades nativas ni una autorización de Output.

## Conclusión

Se propone aceptar F2-F dentro de su alcance R/Linux y
autorizar la consolidación documental F2-G.

No se autoriza publicación, integración nativa, cambio de
versionado ni modificación productiva por esta acta.
