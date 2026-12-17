# Plan de saRa 1.1.0

## Actualización vigente · 17 de diciembre de 2026

Checkpoint: F2 cerrada y ratificada en R/Linux.
Consolidación documental autorizada.

- F2-A: preparación y piloto estructural.
- F2-B: representación, expansión y edición en R.
- F2-C: bases, muestra, matrices y recursos.
- F2-D: perfiles, máscaras y metadatos.
- F2-E: 56/56 escenarios PASS-R.
- F2-F: auditoría independiente PASS-R/Linux.
- F2-G: cierre documental aceptado por el mantenedor.

Siguiente lote propuesto: F3.0, diseño y ratificación
de inferencia, contrastes y precisión numérica.

Las obligaciones de integración nativa, A6, D18,
D120, D125 y las pruebas Linux/Windows permanecen.

Se conserva el objetivo inicial de 10 de enero
de 2027. La previsión actualizada de dedicación,
recursos y publicación requiere revisión separada.

Las secciones históricas siguientes conservan
los estados correspondientes a su fecha.

[Cierre F2](PHASE_F2_CLOSURE_1.1.0.md) ·
[Transferencia a F3](F2_TO_F3_HANDOFF_1.1.0.md)

## Actualización histórica · 15 de diciembre de 2026

Checkpoint: F2-B.1 R consolidada. Siguientes incrementos autorizados: F2-B.2 y F2-B.3 en R puro.

Véase el [cierre R de F2-B.1 y contrato revisado](PHASE_F2B1_R_CLOSURE_1.1.0.md).

Las decisiones tecnológicas revisadas allí documentadas
prevalecen sobre las formulaciones anteriores incompatibles.
Se conservan los requisitos metodológicos y las obligaciones
de aceptación no modificados expresamente.

Las secciones siguientes conservan la trazabilidad del
diseño anterior y deben interpretarse conforme a esta
actualización.

| Fase | Entrega | Horas técnicas combinadas |
|---|---|---:|
| F1 | Viabilidad nativa temprana, muestra común, QR y estimabilidad. | 8–12 |
| F2 | Preparación F2-A0, viabilidad F2-A1, constructor, transformaciones por bloque, matrices, parametrización y aceptación T01–T56. | 12–18 |
| F3 | Ajuste, comparaciones, inferencia clásica y HC0–HC4. | 10–16 |
| F4 | Diagnósticos y simulaciones, incluidos HMC histórico, DW y ACF. | 14–22 |
| F5 | Influencia, gráficos, predicción C9 y efectos ajustados. | 18–30 |
| F6 | Integración nativa, guardado y traducciones. | 10–16 |
| F7 | Mantenimiento del candidato y comprobación de compatibilidad. | 4–8 |
| F8 | Cualificación integral y aceptación manual Linux/Windows. | 12–20 |
| F9 | Auditoría y publicación tras autorización. | 5–9 |
| Total | Estimación F0-D, conservada en F0-E. | 93–151 |

F1-A está cerrada para el prototipo Linux y F1-B está cerrada en R puro.
[Cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md) · [Cierre F1-B](PHASE_F1B_CLOSURE_1.1.0.md)
F1-C está cerrada técnicamente en R puro. El mantenedor ratificó 5h,
5h-RV y 5i y aceptó INFO-01. El [acta F1-C.6](PHASE_F1C_CLOSURE_1.1.0.md)
conserva los FAIL de 3, 4, 5d, 5e y 5g y sus resoluciones posteriores.
F1-C quedó consolidada y publicada en `feature/regression` (`b4fb46e`).

[F2-A0](PHASE_F2A0_CLOSURE_1.1.0.md) tiene PASS de preparación funcional
y metodológica y está publicada en `cad18253`. El
[piloto F2-A1](PHASE_F2A1_CLOSURE_1.1.0.md) tiene PASS ratificado el 14 de
diciembre (18/18 escenarios). F2-B requiere autorización específica y
concreción de identidad, API y vigencia de vistas antes de la edición
productiva.
La aceptación de los 56 escenarios y la integración nativa siguen
pendientes. [Dependencias y propuestas](TASKS_1.1.0.md#traspaso-de-f2-a0)

Ruta crítica: F1-A validó la interacción y el guardado; F1-B/C y F2 fijan muestra, diseño y estimabilidad; F3 entrega inferencia a F5; F6 integra los contratos aprobados; F7–F9 estabilizan, cualifican y publican. F4 puede avanzar tras F2 y las aprobaciones de sus métodos. El detalle de dependencias y aceptación está en [Tareas](TASKS_1.1.0.md).

## Recursos y fechas

- **Dedicación personal:** 56 horas, aproximadamente 14 por semana. Las 93–151 horas son una estimación técnica combinada de trabajo activo, que incluye implementación, revisión y correcciones ordinarias. Separar dedicación personal, consumo de Codex, cómputo desatendido y esperas.
- **Fecha objetivo inicial:** 10 de enero de 2027, como hito de planificación. El alcance completo requiere más de 56 horas si estas se entienden como esfuerzo total.
- **Candidato validable:** fecha por estimar una vez demostradas la interacción nativa y la parametrización del constructor. Exige alcance implementado y pruebas focalizadas superadas para iniciar F8.
- **Publicación:** fecha por revisar formalmente al cerrar F2. Registrar evidencia de F1-A, progreso real, consumo de Codex, dedicación personal efectiva y previsión por fase. La publicación exige cualificación, aceptación manual y autorización expresa.

Mantener C1–C9 y los criterios completos. Si la previsión excede el hito inicial, revisar calendario y recursos.
