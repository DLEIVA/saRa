# F2-G — Cierre técnico de F2

## Identidad y alcance

Fecha: 17 de diciembre de 2026.

Rama: `feature/regression`.

Candidato productivo auditado:

`0f8ab5caaa91aafd85da5cbc50e037a3c85d8bd1`

Entorno de aceptación: R 4.6.2 sobre Ubuntu 22.04.5 LTS.

Veredicto técnico definitivo: **PASS-R/Linux**.

Este cierre comprende la implementación del constructor
de modelos en R, sus transformaciones, matrices,
representación, edición, evaluación y transferencia
al núcleo estadístico.

No constituye aceptación nativa de jamovi, publicación
de la versión 1.1.0 ni autorización de Output.

El mantenedor ha ratificado el cierre y autorizado
la consolidación Git el 17 de diciembre de 2026.

## Resultados

| Lote | Alcance | Resultado |
|---|---|---|
| F2-A0 | Contrato funcional y metodológico | PASS preparación |
| F2-A1 | Piloto tecnológico Linux | 18/18 PASS estructural |
| F2-B | Representación, expansión y edición | PASS-R |
| F2-C | Bases, muestra, matrices y recursos | PASS-R |
| F2-D | Perfiles, máscaras y metadatos | PASS-R |
| F2-E | Aceptación y no regresión | 56/56 PASS-R |
| F2-F | Auditoría independiente y ratificación | PASS-R/Linux |
| F2-G | Consolidación documental | PASS; cierre aceptado |

## Evidencia cuantitativa

| Evidencia | Resultado |
|---|---:|
| Escenarios contractuales T01-T56 | 56/56 |
| Controles registrados F2-E | 4915/4915 |
| Baterías independientes F2-F | 17/17 |
| Controles independientes | 24083/24083 |
| Archivos de pruebas permanentes | 52/52 |
| Casos de prueba permanentes | 722 |
| Aserciones permanentes | 12452/12452 |
| Ratificación F2-F.7 | 86/86 |
| Expedientes verificados en F2-F.6-B1 | 27/27 |
| Huellas verificadas en F2-F.6-B1 | 440/440 |

Los recuentos se mantienen separados según su naturaleza.
No representan escenarios mutuamente independientes.

La revalidación permanente se realizó sobre una
instalación aislada del paquete del commit exacto,
con cero fallos, errores, advertencias y omisiones.

## Conciliación de T50

R03-E registra T50 como PASS-R:

- Referencia A0: 23/23.
- Referencia C0: 23/23.
- Controles complementarios G1: 144/144.
- Cinco componentes estructurales.
- Quince columnas.
- Rango efectivo trece.

El registro definitivo coincide byte a byte con
el registro activo de F2-E. El único cambio respecto
al registro anterior es la aceptación de T50.

## Hallazgos

No se han confirmado nuevos defectos productivos HIGH
o MEDIUM durante F2-F.

OBS-01: disponibilidad de una predicción B-spline
estimable en un diseño de rango completo.
Clasificación propuesta LOW, no bloqueante,
con seguimiento en F5.

OBS-02: D125 dispone de evidencia favorable en R,
incluyendo rechazo anticipado T56 y mediciones de
memoria. La estimación acumulativa sigue siendo
provisional y no constituye una garantía del pico RSS.

Las tres incidencias del instrumental de auditoría
fueron corregidas y ratificadas. Se conservan las
ejecuciones originales.

No se modificó el código productivo durante F2-F.

## Obligaciones pendientes

- D18: paridad jmv T01-T05.
- T38: persistencia efectiva OMV.
- T39 y T54: invalidación y Output nativos.
- T45/D120: simple coding bloqueado y no cualificado.
- A6: comportamiento con pesos activos.
- A-02: identidad física y revinculación.
- D-01/D-02: garantías de edición y confirmación.
- D-04/D125: límites técnicos y recursos.
- D117: APIs públicas y comportamiento nativo.
- E-01/E-02: avisos, estados y traducciones.
- C-I01/C-I02: obligaciones nativas conservadas.
- INFO-01 y obligaciones transferidas desde F1.
- Cualificación EN/ES/CA y Linux/Windows.

Se mantienen los estados y clasificaciones originales
de las obligaciones heredadas. No se declaran resueltas
por la aceptación técnica de F2.

## Evidencias externas

Dropbox:

`saRa_GUI_Validation/F2-F/`

Expediente de ratificación:

`F2-F.7-ratification-20261217-210208`

Campaña contractual local:

`F2-E/F2-E-campaign-20261216-224825`

Registro final:

`registration-R03-E-0f8ab5c`

## Documentos asociados

- [Auditoría F2-F](PHASE_F2F_AUDIT_RATIFICATION_1.1.0.md)
- [Trazabilidad contractual](TRACEABILITY_T01_T56.tsv)
- [Baterías independientes](AUDIT_BATTERIES.tsv)
- [Comprobaciones de ratificación](RATIFICATION_CHECKS.tsv)
- [Transferencia a F3](F2_TO_F3_HANDOFF_1.1.0.md)
- [Contrato F2](F2_BUILDER_CONTRACT_1.1.0.md)

## Conclusión

Se acepta el cierre técnico de F2 en R/Linux y
se autoriza la consolidación exclusivamente documental.

El inicio de F3 requiere autorización propia.
No se autoriza modificar código productivo,
actualizar el versionado ni publicar el módulo.

## Ratificación del mantenedor · 17 de diciembre de 2026

El mantenedor acepta formalmente F2 en su alcance
R/Linux y autoriza el cierre documental, el commit
y el push de `feature/regression` a GitHub.

Se ratifica el PASS-R/Linux de F2-F y el cierre
técnico de F2 mediante F2-G.

OBS-01 se acepta como LOW no bloqueante,
con seguimiento en F5.

D125 conserva su carácter provisional y requiere
cualificación adicional.

Se mantienen todas las obligaciones heredadas
de aceptación nativa y multiplataforma.

Esta autorización no incluye el inicio de la
implementación de F3, el cambio de versionado,
la modificación de otras ramas ni la publicación
de la versión 1.1.0.
