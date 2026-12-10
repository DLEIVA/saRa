# Expediente de preparación de saRa 1.0.1

Auditoría documental desde `5f0cab77f2ca3b0ebefa662148faa5dacac54cc6`,
candidato congelado `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8` y base
aceptada `c94720b9640e21bed63f0f031fe55c97c4a37393` (tag `v1.0.0`).
GitHub apuntaba a `5f0cab7` en la rama de auditoría y a `8fd469f` en
`maintenance/1.0.1`. No hay cambios en `R/`, `jamovi/`, `data/`,
`DESCRIPTION`, `NAMESPACE` ni `NEWS` entre candidato y auditoría.
La versión declarada sigue siendo 1.0.0. Esta revisión reutiliza los
expedientes y coteja huellas. Las fases 9D, 9E y 10 quedan pendientes.

## Matriz de requisitos y evidencias

PASS se refiere al alcance y entorno indicados. FAIL identifica un
resultado desfavorable conservado. PENDING requiere ejecución, evidencia
o decisión explícita. Los expedientes citados viven bajo
`saRa_GUI_Validation` en Dropbox, salvo los documentos del repositorio.

| Fase y requisito | Estado y evidencia | Límite o pendiente |
| --- | --- | --- |
| 1 · Eliminar regresión inactiva, imports y referencias | PASS. `f2c832f` y diff del candidato frente a `c94720b`. Eliminados `lmtest`, `car`, `latex2exp` y `plyr` directos. | Regresión independiente reservada a 1.1.0. |
| 2 · Paletas y notas nativas | PASS. `e8394a9`, `cdb2db5` y aceptación visual Linux de fase 4. | Letras y caché de notas de jmvcore siguen en el registro histórico. |
| 3 · Traducción nativa y recuperación ES/CA | PASS. `abfd8e6`, `7fe87a6`, `53badbf`. Auditoría de catálogos y marcadores, actualizada en 7/8 y 9A. | F9-01 afecta análisis persistidos y tiene expediente separado. |
| 4A–D · Inventario, dependencias, disposición y actualizaciones de frecuencia | PASS en el alcance aceptado. Cierre `2b1d7b7`; 4E.2D manual 23/23, filtro/peso 10/10 y OMV EN/ES/CA 6/6 en 4D. | F4-08 persiste. El rendimiento global de la GUI carece de mejora demostrada. |
| 4E · Auditoría global y correcciones | PASS en el alcance aceptado. `ff82ebe` pasó 36/36 visuales. 4E.5F/H/I registran los cierres de selección, notas, títulos y resultados. | F4E.4-06 se conserva por decisión del mantenedor. Las incidencias nativas de jmvcore mantienen su alcance. |
| 5A–E · Refactorización y equivalencia | PASS técnica. Hitos `35f5be7`, `497e15d`, `8818d5a`, `02520b6`, `b2cc623`. Corrida acumulada 5/5 interactiva. Inspección histórica 11 PASS y 4 FAIL con cierre condicionado. | Los cuatro FAIL se trasladaron a F6-05 y F6-08. Se conserva el expediente original. |
| 5F · Auditoría integrada | PASS técnica, 15 unidades verificadas con el candidato `b2cc623`. | Reutilizar oráculos de la corrida aceptada. |
| 6A–D · Terminología, IC, estados, normalidad y errores gráficos | PASS dentro del cierre condicionado de `207a710`. 96 automatizadas, repartidas en 33/12/39/12. F6-05 se comprobó en la retirada y recuperación. | F6-03 acepta formato nativo de celdas. F6-08 obtuvo aceptación Linux en 9C y requiere cobertura Windows equivalente. |
| 7 y 8 · Auditoría ES/CA | PASS y aceptación del mantenedor. `f91075d`, 593 claves por catálogo, 82 cambios ES y 88 CA, 23 automatizadas y 18 manuales. | La recepción multiplataforma y las incidencias persistidas siguen en 9. |
| 9A · Fuente, catálogo y build Linux | PASS 6/6, incluida equivalencia estructural y semántica. **FAIL** de igualdad binaria del JMO archivado. `9-local-r4`. | Conservar las huellas binarias distintas y el criterio de comparación acotado. |
| 9B · Suites y equivalencia estadística | PASS 9/9. R local 3760 PASS, 0 FAIL, 0 WARN, 3 SKIP. R integrado 3758 PASS, 4 FAIL, 3 WARN, 0 SKIP. Referencia y candidato coinciden en recuentos y firmas. | Conservar los FAIL/WARN/SKIP históricos y sus condiciones. Los 14 fallos del diagnóstico inicial eran compartidos y se trataron en el ejecutor. |
| 9C · Linux EN/ES/CA, gráficos, persistencia, filtros/pesos | PASS 51/51 automatizadas, 24/24 visuales y 7/7 adicionales del mantenedor. F6-08 aceptada en los tres idiomas en Linux. | Mantener F9-01/02 para clasificación 9E. |
| 9D · Windows y primer tramo Linux → Windows | PASS histórico comunicado en el checkpoint, 31/31 comprobaciones manuales con JMO nativo, 33/33 paquetes, 16 DLL propias, 0 bibliotecas Linux, 22/22 OMV originales verificados. | PENDING la primera ejecución del nuevo automatizador en Windows y la vinculación de las comprobaciones pendientes al JMO exacto de esa sesión. |
| 9D · Windows → Linux → Windows | PASS Linux en cinco OMV y superioridad X/Y en los siete. **FAIL** de intercambio en `Integral_CA` y `Filtros_Pesos_ES`, con cuatro límites Wilcoxon indefinidos y notas `lmom` en cada original. | PENDING recálculo nativo de ambos, contraste en Linux de nuevas copias y comprobación de retorno a Windows. |
| 9E · Cierre de incidencias y dossier | PENDING. La matriz y la propuesta de clasificación quedan preparadas. | Incorporar las fichas Windows, la revisión independiente y la decisión del mantenedor por incidencia. |

Fuentes por fase [hoja de ruta](ROADMAP.md), [informe técnico](REPORT.md),
[aceptaciones](STATUS.md), [criterios](DECISIONS.md), [protocolo y alcance de
9A–9E](PHASE_9_PLAN.md), [checkpoint Windows](CHECKPOINT_20261209.md) y
[limitaciones históricas](KNOWN_ISSUES.md). Cotejo de solo lectura en esta
auditoría: SHA-256 de los siete OMV definitivos, cinco copias de retorno y
dos diagnósticos. El inventario consolidado es
`9D-prueba-aislada-linux-j3FxiE/INVENTARIO_RETORNO.json`.

## Resolución del mantenedor (2026-12-10)

F9-03, 9D, 9E y fase 9 cerradas para `8fd469f`. Intercambio y retorno
7/7 en cada dirección, superioridad Linux 7/7 y aceptación Windows 35/35.
El automatizador se difiere sin bloqueo. Las tablas y el protocolo
siguientes conservan la propuesta histórica y los FAIL.
[Expediente final](REPORT.md#cierre-definitivo-de-fase-9)

## Clasificación propuesta para 9E

| ID | Hallazgo y evidencia | Propuesta y condición de decisión |
| --- | --- | --- |
| F9-01 | Cambio de idioma con análisis persistidos reproducido en Linux en saRa y en jamovi nativo. Recálculo y reapertura actualizan parte de los textos. Sin alteración numérica en las tablas examinadas. Evidencia `9-local-r4/Windows/06_Incidencias/F9-01_F9-02.md`. | Limitación externa, candidata a **no bloqueante**. En Windows comparar saRa y un análisis nativo antes y después de cambiar idioma, recalcular y reabrir. Registrar textos persistidos y comprobar datos y resultados. Confirmación del mantenedor PENDING. |
| F9-02 | Diferencia entre el título de análisis de `catsummary.a.yaml` y el título de resultados de `catsummary.r.yaml`. Ambos tienen traducción. Reproducida en Linux. | Incidencia propia de presentación, candidata a **no bloqueante** y revisión en 1.1.0. Confirmar títulos en Windows en análisis nuevo y reabierto, su traducción y ausencia de impacto observado en resultados. Confirmación PENDING. |
| F9-03 | Incompatibilidad `lmom` al usar el JMO Linux en Windows. El mantenedor comunicó que desapareció con el JMO nativo y la auditoría R2 registra 33/33 paquetes. Aun así, los dos OMV conservan notas de DLL y límites `NaN`. | **Abierta, bloqueante para completar 9D.** La persistencia de resultados previos al recálculo nativo es una hipótesis. Recalcular ambos OMV con el JMO nativo identificado, verificar los cuatro límites y sus notas en cada uno y contrastar las copias nuevas y su retorno. Una carga de paquetes PASS no demuestra esos límites. |

| Incidencia histórica | Estado documentado y comprobación de cierre |
| --- | --- |
| F4-08, desplazamiento con cardinalidad alta | Reproducida en Linux y en jamovi nativo en los escenarios documentados. No bloqueante en el alcance de fase 4. En Windows registrar movimiento y recuperación con/sin frecuencias y control nativo. Mantener sin atribución causal a `addRow()`. |
| F4E.4-06, nominal → ordinal | Comportamiento conservado por decisión `44bc34e`, no bloqueante para 1.0.1. Windows registra columna ya seleccionada y contraste con el selector. Revisión diferida a 1.1.0. |
| jmvcore, notas y selección vacía | Conservar letras omitidas, caché de notas de tabla [#1926](https://github.com/jamovi/jamovi/issues/1926) y pérdida de recuento en selección vacía con sus versiones, firmas y skips estrechos. Contrastar en Windows con retirada/restauración de pares y selección inicial si el escenario está disponible. |
| `addRow()` y protobuf | El benchmark de serialización es aislado. El sondeo protobuf autónomo quedó bloqueado por `RProtoBuf_new`. Los PASS OMV acreditan comportamiento visible. En Windows registrar disponibilidad del sondeo y la versión; la ausencia queda PENDING o limitada por decisión, sin cambiar dependencias. |
| F6-03 y F6-08 | F6-03 es limitación aceptada del formato nativo. F6-08 tiene aceptación Linux EN/ES/CA. Windows debe registrar ancho normal y estrecho, texto íntegro, clipping y solapamiento en las familias del plan. |
| Reproducibilidad y matriz R | Mantener el FAIL binario del build y el PASS semántico separados. Mantener las firmas de 9B históricas por runtime. Cualquier divergencia nueva requiere diagnóstico y revisión. |

El listado de [correcciones resueltas de fase 4](KNOWN_ISSUES.md#resolved-in-phase-4)
preserva sus verificaciones originales. En 9E se adjunta una ficha por
incidencia con ID, versión, análisis, idioma, pasos, resultado, evidencia y
decisión. «Sin reproducción» se limita al escenario ensayado.

## Única sesión Windows para completar la evidencia de 9D y 9E

1. **Preparar una vez.** Usar el checkout Windows y la cuenta exclusiva de
   validación descritos en el [flujo permanente](CHECKOUTS.md). Verificar
   rama, SHA publicado, candidato, JMO/caché, siete entradas y los cinco
   retornos según el inventario. Registrar Windows/arquitectura, jamovi ZIP,
   R integrado, jmvcore, R externo, Rtools y jmvtools. Crear una salida nueva.
2. **Ejecutar el modo 9D.** Usar el [comando PowerShell completo](WINDOWS_AUTOMATIZADOR.md#ejecución)
   con `-Commit 8fd469fa75c75227f9406da2c5e6077bf6fdbcb8 -Validar9D`.
   Completar build, auditoría DLL y carga con R integrado, dos recálculos,
   superioridad X/Y en los siete y comparación de las cinco copias Linux.
   Si se interrumpe, repetir la misma invocación. Revisar `RESUMEN.json`,
   JMO, SHA-256, DLL y procedencia de las bibliotecas.
3. **Revisar el bloqueo Wilcoxon.** Confirmar cuatro límites finitos y
   notas de confianza sin `lmom` en cada OMV. Referencias Linux en orden
   inferior/superior por mediana: Integral CA 39.032681–41.517215 y
   40.871958–44.952538; filtrado ES 39.254019–40.680169 y
   40.871958–43.956163. Revisar notas 95 % solicitado y 96.28 % o 95.7 %
   informado, respectivamente. Conservar originales y ambos FAIL.
   Para cada caso corregido archivar un nuevo OMV Windows, SHA-256 y
   referencia al JMO nativo. Si difiere, registrar el FAIL y preservar
   sus datos. En el caso filtrado, comprobar filtro activo, ponderaciones y
   superioridad frente a la referencia de ese documento.
4. **Validar manualmente las cinco devoluciones.** Abrir, recalcular tras
   un cambio reversible, guardar y reabrir `Nuevo_CA/EN/ES` e
   `Integral_EN/ES`. Registrar datos, niveles, NA, filtros/pesos cuando
   apliquen, análisis/opciones, idioma, tablas, notas y gráficos. Reutilizar
   los 31 PASS Windows históricos con su alcance; repetir solo escenarios
   sin evidencia pertinente al JMO de esta sesión. Para cerrar el retorno
   de los dos bloqueados, Linux debe aceptar el nuevo OMV Windows y
   entregar su copia a Windows. Si Linux puede responder durante esta
   sesión, completar el segundo tramo antes de cerrarla. Si no llega a
   tiempo, marcar únicamente esas dos reaperturas PENDING.
5. **Capturar 9E en el mismo perfil.** Ejecutar los contrastes de F9-01,
   F9-02, F4-08, F4E.4-06, notas/selección y F6-08 de la matriz. Para
   F6-08 cubrir EN/ES/CA, ancho normal y estrecho, t(1), colas finitas,
   cuantiles infinitos, Lorenz y Q-Q. Registrar alcance y sondas
   indisponibles. Devolver un resumen único con PASS/FAIL/PENDING,
   manifiestos, capturas y decisión o revisión pendiente por ID.

## Fase 10 · Inventario de versión

| Ubicación | Actuación futura |
| --- | --- |
| `DESCRIPTION` | `Version: 1.0.1` y `Date` de la preparación aprobada. Revisar que `Imports`, licencia, autores, URL y contacto correspondan al candidato. |
| `jamovi/0000.yaml` | `version: 1.0.1` y `date` sincronizada. Revisar mantenedor, datasets, `usesNative` y `minApp` (actual 1.0.8). Confirmar el mínimo frente al alcance de compatibilidad; un cambio requiere aprobación. `jms` identifica el esquema. |
| Doce definiciones `jamovi/*.a.yaml` | Actualizar de forma coordinada la declaración de versión de `bivcat`, `bivmix`, `bivnum`, `bivord`, `catsummary`, `contvars`, `discvars`, `numsummary`, `ordsummary`, `testnorm`, `umw` y `wilcoxt`. Revisar compatibilidad de opciones, IDs y reapertura OMV con el salto. |
| `NEWS` y notas de publicación | Anteponer el bloque aprobado desde el [borrador 1.0.1](CHANGELOG_1.0.1_DRAFT.md). Conservar las entradas históricas y el expediente de aceptación 1.0.0. Preparar notas nuevas para GitHub y jamovi. |
| Archivos generados y artefactos | Preparar con jmvtools en exportación aislada. Revisar cualquier diff generado R, catálogos compilados, `jamovi.yaml`, `jamovi-full.yaml`, DESCRIPTION instalado, `Meta/package.rds`, identificador interno de build y nombres `saRa_1.0.1…jmo`. Generar manifiestos, SHA-256 y dossier nuevos por plataforma. |
| Referencias auxiliares | `scripts/6a/validate.py` busca literalmente `saRa_1.0.0.jmo`. Si se reutiliza para fase 10, resolver el nombre para el nuevo build con un cambio explícito de infraestructura. `scripts/9/test_compare_r.R`, `scripts/9/test_reproducibility.py` y la caché Windows fijada a 9D conservan sus fixtures y huellas históricas. |
| Otros metadatos de distribución | El checkout revisado carece de workflow de release y de JMO versionado. Los PO no declaran `Project-Id-Version`. Revisar README, enlaces y ejemplos de distribución; ajustar solo referencias vigentes al artefacto. Registrar la referencia que consumirá la biblioteca, el SHA de publicación y, si se autoriza, el tag `v1.0.1` y su release GitHub. |

## Fase 10 · Procedimiento y lista final

- [x] **Puerta 9D/9E.** El mantenedor acepta el retorno completo y cierra F9-03, 9D y 9E.
- [ ] **Autorizar las operaciones.** Confirmar la rama que consumirá
  jamovi, HEAD, seguimiento, ref remota y árbol limpio. Obtener
  autorización específica para versionado, integración si procede,
  commit/push, tag/release y envío a la biblioteca. Preservar el
  tag `v1.0.0` y su commit. La rama de auditoría contiene infraestructura
  que no forma parte del delta funcional congelado.
- [ ] **Preparar 1.0.1.** Aplicar el inventario, cotejar el diff con
  `8fd469f` y revisar el delta del changelog con `c94720b`. Revisar
  títulos, ayuda, ejemplos, inglés, licencia y dependencias frente a
  los requisitos vigentes. [Guía oficial](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules/)
- [ ] **Cualificar artefactos de la versión final.** Compilar desde el SHA
  de release en ambos entornos autorizados. Registrar versión, build,
  catálogos, DLL/dependencias y SHA-256. Verificar instalación y
  reapertura de OMV representativos en perfiles de prueba. Reutilizar
  evidencia funcional que conserve su identidad y alcance; usar pruebas
  focales para el salto de versión y volver a validar cualquier cambio
  funcional que aparezca. Separar las huellas binarias por plataforma.
- [ ] **Publicar con autorización.** Confirmar el commit en la referencia
  que la biblioteca leerá. Si procede, crear tag/release GitHub
  `v1.0.1` con las notas y artefactos aprobados. Para actualizar la
  biblioteca, enviar el repositorio y las notas de revisión mediante el
  formulario oficial y confirmar el correo del mantenedor. La biblioteca
  realiza sus propios builds multiplataforma. [Formulario de jamovi](https://dev.jamovi.org/submit)
- [ ] **Verificación posterior.** Registrar confirmación y versión
  efectivamente visible en la biblioteca, instalación y apertura básica,
  enlace al release si existe y resultado del cotejo. Archivar el dossier
  y actualizar el estado tras la aceptación. Conservar todos los
  resultados y versiones anteriores para diagnóstico.
