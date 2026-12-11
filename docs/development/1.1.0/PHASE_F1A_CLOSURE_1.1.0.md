# Cierre de F1-A de saRa 1.1.0

**PASS técnico automatizado y PASS manual en Linux, 6/6 en cada recorrido.**
El mantenedor confirmó la aceptación manual del prototipo
`saraF1A::nativeProbe` 0.0.1. La línea base de `feature/regression` fue
`77c3dbe445464a7a40e3aaefdccfd993659b6cc5`. El cierre acredita la
viabilidad del prototipo. La cualificación del candidato productivo en
Linux y Windows corresponde a F6 y F8.

## Evidencia automatizada reutilizada

137 PASS en R local 4.6.2 y 137 PASS en R integrado 4.5.0, sin fallos,
avisos ni saltos en las comprobaciones focalizadas. Compilación Linux
PASS y 20 checkpoints OMV verificados durante la validación nativa.
Error absoluto máximo de Output frente al oráculo independiente de
4,26 × 10⁻¹⁴. Se conservó el JMO original con SHA-256
`812de7f2adba6d64f3a8f8c85fd2e34fd9e303c0fb31a87c12339dcc66ed4d0b`.
jamovi 2.7.30.0, Flatpak con metadatos 2.7.27 y despliegue Linux
`e327557fb5ed856676649205e56f7bd9501c1939001ae7c5266871195712736b`,
jmvcore integrado 2.7.12 y jmv 2.7.7. Se usaron perfiles aislados.

## Matriz definitiva

| Caso | Automatizado | Manual | Confirmación del mantenedor e información del guardado |
|---|---|---|---|
| A1 · Constructor | PASS | PASS | Cuatro bloques acumulativos, orden B2, B1, B3, B4, detección de incumplimiento transitorio de jerarquía, traslado de X² × F entre B3 y B4, recuperación de coeficientes y restauración del editor. El OMV conserva la reordenación. |
| A2 · Casos nuevos | PASS | PASS | P1 pasa de 1,81 a 2,73 al cambiar X de −0,7 a 0,2. P2 mantiene 4,92. Reapertura y F9 confirmados. El OMV conserva ambos perfiles editados y predicciones. |
| A3 · Mapeo Output | PASS | PASS | Las cinco cifras de Rid 1063, con Y ausente, coinciden a precisión visible. Las filas filtradas y no predecibles quedan vacías. La copia de entrada manual se identificó por huella con el OMV automatizado de A3. |
| A4 · Invalidación | PASS | PASS | Predicciones invariantes al cambiar referencia, recálculo al cambiar bloque y filtro, intervalos más estrechos al pasar del 95 % al 90 % con predicciones invariantes. Retirada y regeneración de las cinco columnas sin duplicados visibles. El OMV final conserva KeepB, referencia B, B2 y 90 %. |
| A5 · Persistencia e independencia | PASS | PASS | Opciones, resultados y cinco Output restaurados. F9 efectivo y coincidencia visible de jmv con su referencia. El guardado del recorrido manual contiene ambos análisis y sus opciones y tablas jmv coinciden exactamente con la referencia archivada. |
| A6 · Pesos activos | PASS | PASS | El mantenedor observó el aviso al activar W, 33 filas activas, 28 ajustadas, coeficientes OLS y predicciones visibles invariantes y cinco Output activos. Con confianza fija al 95 %, observó los sellos UTC `14:15:07.486738` (W activo) y `14:15:33.292150` (W retirado). Este último consta en el OMV final. El cotejo exhaustivo de Output con W activo corresponde a la validación automatizada previa. |

## Inventario y alcance de la verificación documental

Los expedientes están en Dropbox, bajo `saRa_GUI_Validation`, fuera de Git.

- `F1-A-20261211-0bRnhf/f1-a-preparacion.tar.gz` contiene el prototipo,
  el JMO, el fixture, el oráculo, los logs de R y el procedimiento.
- `F1-A-nativa-20261211-fpghaj/f1-a-validacion-nativa.zip` contiene los
  resultados nativos, capturas, 20 checkpoints auditados y
  `numeric-evidence.json`.
- En la misma carpeta que la validación nativa,
  `f1-a-aceptacion-manual.zip` contiene los cinco guardados manuales,
  las copias de entrada que acreditan reapertura o referencia y su manifiesto.
  Los archivos se preservan por perfil de origen.

| Archivo de guardado manual | SHA-256 |
|---|---|
| `a1-manual-pass.omv` | `6f7480afc89292cd8c296c0d2af8a04ad6d1b6b6c5c15baa3c632d313e463021` |
| `a2-manual-pass.omv` | `16f7784fa54f168f15683969f46f5d16525be6796129166f534fd2478f6c9965` |
| `a4-manual-pass.omv` | `0535d76a3e3edd846d9697aa7abb65c8d2e275c13c14c02ece3bf42f2188f9c5` |
| `a5-manual-pass.omv` | `3aeb5c9ff3b66612010d1450db7ce2b26dfdd6642a008ab4ddc7d6a18b1e365b` |
| `a6-manual-pass.omv` | `d413b7d37146aa1b02d9681e6301be75371af5f48e222bf5f4c1fa9e0525699e` |

La revisión documental verificó los SHA-256 de los dos expedientes previos,
la integridad ZIP de los guardados manuales y sus metadatos, opciones y
resultados serializados. Los cinco guardados contienen los 36 Rid únicos
del fixture y registran 33 filas de entrada y 28 ajustadas. Se identificaron
las copias de reapertura de A1 y A2 por igualdad de huellas. Se inspeccionaron
los archivos existentes sin volver a ejecutar jamovi, ajustes estadísticos
ni la compilación. No se localizaron capturas manuales ni un guardado manual
independiente con W activo. Las acciones transitorias, su aviso, la revisión
visual y el sello con W activo se acreditan por confirmación del mantenedor.

## Incidencias abiertas

| ID | Hallazgo | Seguimiento |
|---|---|---|
| F1A-01 | Durante la automatización, alternar W conservó el sello. Se forzó un cálculo nuevo mediante una edición reversible de confianza. El mantenedor confirmó sellos nuevos al alternar W con confianza fija en su última comprobación. | Obligatorio en F6 y F8. Activar y retirar W sin editar otras opciones, registrar sello y aviso, cotejar filas, coeficientes y las cinco columnas. Repetir A6 en Linux y Windows durante F8. |
| F1A-02 | Panel de opciones vacío en una reapertura automatizada. F9 y reselección permitieron recuperar el editor de A5. El mantenedor no reprodujo el incidente. | En F6 y F8, reabrir en perfil nuevo y comprobar que el editor y sus valores aparecen al seleccionar el análisis antes de F9. Registrar cualquier recuperación posterior. |
| F1A-03 | Propuesta de reordenar un bloque mediante una sola acción para evitar estados inválidos intermedios. | Evaluar en F2/F6 con IDs estables, preservación de términos y validación de jerarquía sobre el orden final. |

## Decisiones y traspaso a F1-B

Conservar IDs explícitos y estables para bloques y términos. Mantener
provisionalmente Array/Group para perfiles de casos nuevos y generalizar
el esquema a varios predictores. Conservar Output como mecanismo público
de guardado y `weightsSupport: 'none'`. Se mantiene el alcance C1–C9.

Se recomienda autorizar F1-B por separado. Su primer lote debe verificar
la muestra común entre bloques y preservar la identidad original con filtros,
faltantes, no finitos y etiquetas duplicadas, frente a una máscara
independiente. Usar las evidencias del prototipo como referencia y
especificar el tratamiento de la fila con respuesta ausente y predictores
válidos de acuerdo con C9. F1-C y las decisiones metodológicas pendientes
requieren su propio alcance y autorización.

[Estado](STATUS_1.1.0.md) · [Tareas](TASKS_1.1.0.md) · [Validación](VALIDATION_1.1.0.md)
