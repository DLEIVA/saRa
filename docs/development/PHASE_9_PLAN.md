# Fase 9 — Auditoría final de saRa 1.0.1

Candidato funcional fijo `8fd469fa75c75227f9406da2c5e6077bf6fdbcb8`.
La versión declarada sigue siendo 1.0.0. La preparación se publica en
`task/9-final-audit`. La ejecución y las correcciones requieren autorización
posterior. Las fases 7 y 8 están cerradas dentro de su alcance lingüístico.

Desde un checkout limpio del commit que contiene este plan, ejecutar en Linux
los bloques autorizados en este orden. Cada comando incluye las unidades previas.

```bash
salida="$HOME/Dropbox/saRa_GUI_Validation/9-local-r4"
./ejecutar_9.sh --salida "$salida" --hasta 9A
./ejecutar_9.sh --salida "$salida" --hasta 9B
./ejecutar_9.sh --salida "$salida" --hasta 9C
```

Usar Git, Bash, Python 3.10+ con las dependencias de los recorridos CDP
(PyYAML, websocket-client y protobuf), R local con las dependencias de
`DESCRIPTION`, devtools, testthat, pkgload y jmvtools con su Node, más
Flatpak con jamovi y las bibliotecas de R integrado de la auditoría previa.
9C necesita la sesión gráfica Linux y las herramientas del
[ejecutor CDP](../../tests/gui/e2e/README.md). El ejecutor usa la caché nativa
existente de `build/R4.5.0-x64-linux`, conserva el módulo de mantenimiento
instalado y usa perfiles desechables. `--cache` y `--evidencias` admiten rutas
alternativas. Se verifican los ZIP archivados de 5D.2, 5D.3, 5E.2,
5E.2-compatibilidad y 5E.3 antes de reutilizar sus fixtures, scripts u oráculos.

`identidad.json` registra el SHA del candidato, el del ejecutor, la referencia
`a337156`, las huellas de los insumos, el runtime y la caché. Los artefactos y
logs de cada unidad quedan en directorios por intento. Repetir el mismo comando
verifica los manifiestos y retoma las unidades pendientes. Si cambia un insumo
o falla la verificación de un checkpoint, conservar el expediente y usar otra
salida. Consultar `RESUMEN.md`, `progreso.log` y `Dossier.html`. La revisión
humana queda PENDING en el resumen automático y se registra de forma separada
en el expediente manual.

## 9A — Fuente, dependencias e identidad del JMO

- Verificar el árbol congelado y el alcance textual frente a `a337156`.
  Comprobar la ayuda de Mann–Whitney, el inventario, las 593 claves por
  catálogo, terminología, marcadores, etiquetas y cobertura nativa.
- Registrar versiones de R y dependencias declaradas, jmvcore, jmvtools,
  Node, despliegue Flatpak y ejecutable jamovi. Ejecutar el control existente
  del selector de frecuencias.
- Preparar y compilar desde exportaciones aisladas. Verificar los R generados y
  cotejar el catálogo compilado completo con el PO revisado. Registrar el hash
  de compilación interno, SHA-256 del JMO y manifiesto de todos sus archivos.
- Repetir el build con la misma identidad. Conservar ambos SHA-256 del JMO,
  el resultado binario y las huellas originales de cada archivo extraído que
  difiera. Si las huellas del JMO difieren, el resultado binario es FAIL.
- Evaluar por separado la equivalencia estructural y semántica. Exigir el mismo
  inventario de archivos y aplicar el criterio focal de
  [Decisions](DECISIONS.md#9a--criterio-propuesto-de-equivalencia-del-jmo).
  Si una diferencia queda sin justificar, la unidad falla y conserva el
  diagnóstico en el intento. El criterio queda sujeto a revisión independiente
  y aprobación del mantenedor. La equivalencia funcional sigue PENDING en 9B y 9C.

Conservar `9-local-r2` y `9-local-r3`. En este último quedaron aprobadas
las seis unidades de 9A. Para reanudar la auditoría con el ejecutor corregido,
usar `9-local-r4`. La nueva identidad se genera automáticamente y se vuelven
a verificar las unidades de 9A antes de 9B.

## 9B — Suites y equivalencia estadística acumulada

- Ejecutar testthat completo en R local y R integrado sobre exportaciones
  aisladas de `a337156` y `8fd469f`. Sustituir en ambas copias el árbol
  `tests/testthat` por la misma exportación del ejecutor. Verificar los
  SHA-256 por archivo y registrar en `pruebas.json` el manifiesto, su SHA-256 y
  las tres revisiones. Desactivar el límite de fallos en ambos runtimes y
  conservar ambos logs completos antes de evaluar los recuentos y las firmas
  históricas. Para los runtimes históricos, el perfil
  esperado es 0 FAIL, 0 WARN, 3 SKIP en local y 4 FAIL, 3 WARN, 0 SKIP en
  integrado. Validar las firmas históricas además de los recuentos. Una firma
  o un perfil distinto requiere revisión, incluso si una incidencia desaparece.
- Ejecutar de nuevo los comparadores de 5F (5A–5E) en ambos runtimes con el
  candidato y `a337156`, que incorpora la fase 6 aprobada. Complementar con
  tablas 6A, estados 6C y las once familias de distribuciones, gráficos y
  rechazos de 6D. Las comparaciones directas de fase 9 parten de la fase 6
  integrada. Las corridas históricas documentan la equivalencia entre los
  hitos anteriores y sus propias bases.
- Conservar el comparador `identical(num.eq=FALSE, single.NA=FALSE)` para
  precisión, tipos, NA, NaN, Inf, estructura y orden. Los oráculos numéricos de
  6A usan IDs y celdas numéricas. Los demás conservan los campos de sus
  capturas existentes. La localización del producto se verifica en 9A/9C.
  Las capturas de 5E que usan traducciones sintéticas reciben exactamente las
  mismas entradas a ambos lados. Si difiere un campo de presentación, registrar
  su ruta y el valor antiguo y nuevo, y cotejarlo con el inventario o la
  decisión aprobada antes de proponer una expectativa específica.

## 9C — Linux EN/ES/CA y persistencia OMV

- Ejecutar los doce análisis por idioma con el JMO de 9A. Los recorridos
  incluyen estados vacíos y parciales, recuperación de selección, pruebas y
  notas de normalidad, títulos y opciones representativas, intervalos y
  avisos gráficos. Guardar y reabrir los OMV de datos ordinales bivariantes,
  Normalidad, Wilcoxon y ambas distribuciones. Abrir además el OMV archivado
  de datos categóricos con el candidato y comprobar sus datos y opciones.
- Completar visualmente títulos, opciones, resultados, notas, errores y
  gráficos en EN/ES/CA. Usar los escenarios de
  [validación GUI](GUI_VALIDATION.md) y el
  [protocolo lingüístico](VALIDATION.md#fases-7-y-8--validación-local).
  Revisar cambios de tipo de columna, filtros, pesos y valores perdidos.
  Redimensionar los gráficos de 6D en el cliente y comprobar legibilidad y
  ausencia de solapamiento a anchuras normales y estrechas (F6-08).
- Preparar un OMV sintético por idioma para transferir a Windows con análisis
  de los cinco grupos de la matriz 9D. Conservar su SHA-256 y una referencia
  de datos, niveles, filtros, pesos, opciones, tablas, notas y gráficos.

## 9D — Protocolo manual Windows y OMV entre plataformas

1. Registrar versión y arquitectura de Windows, versión del ejecutable
   jamovi, versión de R integrado y de jmvcore y origen de cada lectura.
   Con Rj u otro mecanismo nativo disponible, registrar `R.version.string`
   y `packageVersion("jmvcore")`. Identificar las lecturas inaccesibles
   como PENDING. Usar un perfil de prueba y conservar la instalación habitual.
2. En PowerShell ejecutar `Get-FileHash -Algorithm SHA256 <ruta-al-jmo>`.
   Contrastar con el manifiesto del expediente e instalar en jamovi desde
   archivo. Registrar la arquitectura, procedencia, versión y build interno.
   Si el JMO Linux carece del contenido compatible con Windows, registrar
   el resultado de instalación y verificar un JMO Windows construido
   nativamente del mismo SHA con las herramientas del mantenedor, registrando
   las dependencias, el log y su propia huella. Mantener PENDING hasta disponer
   del artefacto compatible y probarlo.
3. Ejecutar cada fila en EN, ES y CA. Registrar PASS, FAIL o PENDING por
   combinación, con captura, valores de referencia y condición observada.

| Análisis | Comprobación |
| --- | --- |
| Datos categóricos, ordinales y numéricos | Seleccionar y retirar variables, revisar tablas de frecuencias, valores perdidos, orden, etiquetas traducidas y gráficos. |
| Cuatro análisis bivariantes | Contrastar orientación, recuentos y estadísticas, títulos y gráficos con la referencia Linux. Incluir selección parcial y recuperación. |
| Normalidad | Ejecutar pruebas sobre una columna válida y una constante. Comprobar títulos, nota de Lilliefors y diagnóstico. |
| Mann–Whitney y Wilcoxon | Confirmar exclusión de casos, grupos o pares, pruebas, intervalos, tamaños del efecto, notas y gráficos. |
| Distribuciones continua y discreta | Cambiar familia, validar parámetros y cuantiles, verificar las funciones y comprobar gráficos y mensajes, también al estrechar el panel. |

4. Verificar los hashes del OMV antes de transferirlo. Abrir los OMV Linux en
   Windows, guardar copias con sufijo Windows y reabrirlas en Linux. Repetir
   con documentos creados en Windows y devueltos desde Linux. Verificar
   idioma, datos, niveles, NA, filtros, pesos, análisis, orden, opciones,
   tipos y valores numéricos, notas y gráficos, incluido el recálculo tras
   un cambio reversible. Guardar OMV de cada tramo, hashes y capturas.
5. Conservar el expediente en `9-local/Windows` y vincular cada registro con
   el SHA del candidato, el JMO exacto y el log o captura correspondiente.

## 9E — Incidencias, revisión y dossier final

Abrir un registro por incidencia del [listado histórico](KNOWN_ISSUES.md),
con plataforma, versión, análisis, pasos, resultado, evidencia y decisión
del mantenedor. Distinguir reproducida, sin reproducción en el escenario
evaluado, pendiente y regresión. Una aceptación de alcance requiere evidencia
y decisión explícita.

- F4-08. Comparar scroll con cardinalidad alta, con y sin frecuencias y
  frente a jamovi nativo. Registrar desplazamiento y recuperación por
  plataforma, sin inferir su relación causal con `addRow()`.
- F4E.4-06. Reproducir nominal → ordinal con una columna ya seleccionada y
  contrastar con el selector. Registrar por separado el comportamiento actual
  y la decisión de diseño sobre admitir ordinales.
- jmvcore. Registrar saltos de letras en pies, caché de notas de tabla
  `#1926` tras mutación y retirada de pares, selección vacía, serialización
  de claves de `addRow()` y disponibilidad de la prueba protobuf independiente.
  Mantener los skips estrechos y conservar en bruto los avisos históricos.
- F6-08. Registrar anchuras, texto completo y posible clipping o solapamiento
  en gráficos EN/ES/CA de ambos clientes. Incluir t(1), colas finitas,
  cuantiles infinitos, Lorenz y Q-Q. F6-03 conserva el formato nativo.
- Adjuntar los resultados automáticos, las comparaciones numéricas, el
  manifiesto y SHA del JMO por plataforma, las fichas manuales y los OMV.
  Para cada check manual registrar ID, fecha, entorno, idioma, resultado
  PASS/FAIL/PENDING, observación y ruta de evidencia. La aceptación del
  mantenedor y la revisión independiente quedan pendientes hasta recibir
  el expediente. Registrar cualquier limitación aceptada con su alcance.
