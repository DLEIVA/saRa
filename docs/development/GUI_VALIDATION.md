# GUI-0 · Viabilidad de la validación gráfica de saRa

## Validación visual y manual conjunta de 5A–5E

Las cinco comprobaciones interactivas se ejecutan desde la terminal Linux sobre el candidato acumulado `b2cc623`. Se abre un perfil aislado por análisis y otro para reabrir el OMV de 5E. El idioma vivo es ES por defecto, con EN y CA disponibles. El dossier conserva las capturas verificadas EN/ES/CA para la inspección visual. La decisión de cierre corresponde al mantenedor.

Desde la raíz del checkout, en una terminal de la sesión gráfica:

```bash
./ejecutar_aceptacion_5.sh --idioma es \
  --salida "$HOME/Dropbox/saRa_GUI_Validation/aceptacion-fase-5-automatizada-es"
```

El ejecutor usa el JMO del kit y compara sus 881 archivos con el módulo instalado. Lee los fixtures, capturas y oráculos de GUI-2 y de los ZIP históricos por SHA-256. Se puede indicar otra ubicación con `--evidencias`, `--jmo` o `--modulo`. Los perfiles temporales se crean en `~/.local/share/saRa-validation` y Flatpak recibe acceso sólo al perfil correspondiente. El JMO y los OMV originales quedan protegidos por copias de sesión.

Abre `Dossier.html` para revisar los estados capturados y el resultado de cada recorrido. Las imágenes se abren a tamaño completo. `RESUMEN.md` reúne los PASS/FAIL, y `resultados.json` y `identidad.json` conservan las huellas y el origen de la evidencia. Ante un fallo, consulta el `error.txt` del intento y repite el comando en la misma carpeta tras resolver la incidencia. El ejecutor retoma el primer bloque pendiente o fallido después de verificar las huellas de los PASS anteriores. Si cambia la identidad de entrada o se altera un checkpoint, conserva la evidencia y elige una salida nueva. `--preparar` verifica las entradas y genera el dossier inicial sin abrir jamovi.

### Materiales preparados

El dossier de siete páginas conserva las capturas representativas de sus builds originales y presenta los cinco resultados esperados, las diferencias conocidas y la hoja de 20 comprobaciones. El CSV editable contiene las mismas 15 filas visuales y cinco interactivas. El kit incluye 15 fixtures, cinco por idioma, y el único JMO acumulado `b2cc623`. Los 57 archivos del manifiesto se verificaron en la copia sincronizada de Dropbox. [Materiales de aceptación](https://www.dropbox.com/home/saRa_GUI_Validation/aceptacion-fase-5)

### Revisión visual del dossier

El módulo instalado `saRa` 1.0.0 identifica `b2cc623448ab14a7256addb43ddb59c27601a5e0`. Sus 881 archivos coinciden byte a byte con el JMO del kit, de SHA-256 `44243e01ff858aec7d43f7ef9d5eb764c255d36e4f77ba0dc4ea01b0daf4f145`. Se conserva una copia local verificada de los 881 archivos de `b8f0774` fuera del directorio de módulos, con manifiesto e instrucciones de restauración locales.

En `Dossier.html`, revisa las capturas del candidato acumulado y las franjas históricas EN/ES/CA. Abre los PNG originales si algún detalle queda pequeño. Para Pie, coteja ambos temas y sus mapas en el bloque 5E. El PDF y el CSV originales se conservan como evidencia del protocolo anterior.

| Tres filas por bloque | Qué comprobar en cada idioma |
| --- | --- |
| `5A-V-EN`, `5A-V-ES`, `5A-V-CA` | Tablas nominal y ordinal legibles, títulos y notas localizados, orden de niveles y márgenes, siete pares en el fixture GUI-2. Las esperadas pertenecen a la nominal. |
| `5B-V-EN`, `5B-V-ES`, `5B-V-CA` | Capturas de asociación ordinal. Comprobar la nota del estado constante y que ejes, leyenda y niveles del heatmap son legibles y coherentes con la orientación. |
| `5C-V-EN`, `5C-V-ES`, `5C-V-CA` | Comprobar títulos y notas de la tabla y los rótulos del gráfico. Identificar par, medianas e intervalo coherentes con el caso archivado. |
| `5D-V-EN`, `5D-V-ES`, `5D-V-CA` | Comprobar el mensaje localizado del rechazo de t y la salida recuperada. Revisar ejes y rótulos del gráfico recuperado. |
| `5E-V-EN`, `5E-V-ES`, `5E-V-CA` | Comprobar títulos, leyendas y etiquetas literales en el estado guardado y en Pie. Se admiten desplazamientos conocidos de etiquetas si siguen legibles y asociados a su categoría. El mapa y los dos originales de ambos temas están en la página 6. |

Los cambios de suavizado en iconos de 5A/5B y de pintura de la lista ES en 5E.3 ya están registrados. El dossier conserva capturas de los builds históricos indicados en cada página.

### Recorridos automatizados

Como respaldo para una comprobación puntual, el lanzador `scripts/5-manual/lanzar.sh` del kit usa una copia privada bajo la carpeta de datos de jamovi Flatpak. El kit publicado conserva su lanzador histórico. La ejecución automatizada utiliza el lanzador CDP del checkout.

| ID | Acciones en la sesión | Resultado que acredita PASS |
| --- | --- | --- |
| `5A-M` | En Categorical Data bivariante, coloca `NomRows` en filas y `NomCols` en columnas. Activa recuentos observados y esperados. Retira y repón `NomCols`. En Ordinal Data bivariante, usa `OrdRows` y `OrdCols` y repite la retirada y reposición. | Se restaura el orden y nivel no observado de ambos pares, con márgenes y siete observaciones. La nominal recupera las esperadas y la nota de categorías vacías. |
| `5B-M` | Abre `5B-<idioma>.omv`; en Ordinal Data bivariante usa `OrdRows` y `OrdCols`. Activa gamma, tau-b, barras, heatmap y alluvial. Cambia la orientación de filas a columnas. Cambia `OrdCols` por `OrdConstant` y vuelve a `OrdCols`. | Ejes y leyendas corresponden a la selección y orientación. La tabla normal se recupera y la nota del índice indefinido aparece únicamente cuando corresponde al estado constante. |
| `5C-M` | Abre `5C-<idioma>.csv`. En Wilcoxon crea el par `Before` / `After`. Activa descriptivos, IC de medianas, método exacto y el gráfico descriptivo. Retira el único par y vuelve a añadirlo. | Sin par completo desaparece la tabla de la prueba; al reponerlo vuelve localizada y recupera la nota de empates. El gráfico muestra el mismo par, medianas e intervalo. |
| `5D-M` | Abre `5D-<idioma>.omv` y selecciona el análisis guardado Continuous Distributions. Mantén seleccionada t, con tablas y gráficos activos. Cambia sus grados de libertad a `-1` y luego a `1`. | Con `-1` aparece el rechazo localizado y se retiran celdas y gráficos obsoletos. Con `1` vuelven las salidas válidas. |
| `5E-M` | Abre `5E-<idioma>.omv` y selecciona el análisis guardado Categorical Data. Con `Sèrie A`, `Segona sèrie` y `Sense dades` seleccionadas, cambia barras a frecuencias absolutas y verifica el resultado antes de cambiar Lollipop a absolutas. Retira y repón `Sèrie A`. Guarda como otro OMV en la carpeta de sesión y reábrelo. | Cinco gráficos por variable válida y ninguno para `Sense dades`. Cada cambio afecta sólo a su tipo de gráfico. Tras reabrir, se mantienen la selección, su orden, los modos guardados y los resultados correspondientes. |

El mantenedor revisa la presentación en el dossier y registra la decisión explícita de aceptación. Ante una discrepancia, registra el bloque, el estado y la captura correspondiente. La integración requiere autorización expresa.

### Resultado final comunicado por el mantenedor

La corrida automatizada en ES sobre `b2cc623` obtuvo **5 PASS, 0 FAIL**. La inspección visual obtuvo **11 PASS, 4 FAIL**. El detalle conserva las calificaciones originales.

| Bloque | Interactiva | Visual EN | Visual ES | Visual CA |
| --- | --- | --- | --- | --- |
| 5A | PASS | PASS | PASS | PASS |
| 5B | PASS | FAIL | FAIL | FAIL |
| 5C | PASS | PASS | PASS | PASS |
| 5D | PASS | PASS | FAIL | PASS |
| 5E | PASS | PASS | PASS | PASS |

En 5B, al retirar una variable de `bivord`, permanecen visibles tres tablas sin resultados calculados. GUI-2 registra las mismas tablas y celdas vacías en los estados `none` y `removed` de `b8f0774` y `35f5be7` en EN/ES/CA. Corresponde a F6-05, que cubre la presentación de los estados vacío y parcial, incluida la retirada de una variable.

En 5D, el pie de los cinco gráficos t(1) en ES pierde el inicio de «El gráfico» por el borde izquierdo. Los PNG completos de 900 × 400 del estado `repaired` coinciden byte a byte entre la referencia `8818d5a`, el candidato `02520b6` y el estado `t-recuperada` de `b2cc623`. El PNG de densidad tiene SHA-256 `60fae2b5a1fb8964e2fe02f2493f9b2a27cea9857174ed2b05dfcdfccc69075f` en los tres. El recorte ya está en el recurso original, antes de mostrarlo en el dossier. Se incorpora F6-08 para adaptar los mensajes al ancho del gráfico.

Los dos hallazgos son preexistentes en los escenarios comparados. El mantenedor aprobó el cierre condicionado de fase 5, conservó los cuatro FAIL y trasladó las correcciones visuales a F6-05 y F6-08. También autorizó integrar el checkpoint revisado `a4120f9` en mantenimiento. [Corrida final en Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation/aceptacion-fase-5-automatizada-es) · [Inventario de fase 6](PHASE_6_INVENTORY.md)

## 5E.3 — Gráficos categóricos en jamovi

**Identidad y entorno.** Referencia `02520b6de0b5f7c490092a00f492523ba244c396`, funcionalmente idéntica a `6c5e44e`. Candidato `b2cc623448ab14a7256addb43ddb59c27601a5e0`. La prueba corregida en `5bd42c5` conserva el código funcional. Los JMO reconstruidos tienen SHA-256 `054149a00e710a941968e201ff602dce7640a1f44f15b5695ccd7ed91a1906ba` y `44243e01ff858aec7d43f7ef9d5eb764c255d36e4f77ba0dc4ea01b0daf4f145`, respectivamente. Se contrastaron los hashes por archivo con los módulos de los perfiles. Linux, Flatpak 2.7.27 según metadatos, ejecutable jamovi 2.7.30.0, R integrado 4.5.0 y jmvcore 2.7.12. Xephyr 1440 × 960, viewport 1280 × 800, escalas 1 y 1, familia sans-serif resuelta a Noto Sans. Matriz de doce perfiles principales en EN, ES y CA con temas nativos predeterminado y SPSS.

**Escenario y oráculos.** OMV sintético de diez filas, dos variables válidas y otra sin datos útiles. El oráculo independiente verificó frecuencias, porcentajes, odds, índices, orden, nivel vacío, empate de moda, Unicode, notas y distinción entre `Missing` literal y filas ausentes. En la vista se comprobaron títulos localizados, leyendas de Pie y Doughnut mediante OCR, los cinco recursos PNG de 600 × 600 por variable válida y el relleno de barras inalterado entre builds en cada tema, con el color esperado para cada uno. Se reutilizó la comparación de 90 configuraciones de capas por runtime de 5E.2 como evidencia de geometrías. El escenario verificó imágenes actuales y decodificadas después de la pintura, ausencia de recursos activos al inicio, retirada y recuperación de variables y ausencia de recursos para la columna sin datos. Al cambiar los modos de barras y Lollipop en el tema predeterminado se verificaron los cambios del gráfico correspondiente para cada variable y la estabilidad de Doughnut, Pareto y del otro gráfico de frecuencias.

| Tema por idioma | Estados estructurados idénticos | PNG completos idénticos | Viewports idénticos |
| --- | ---: | ---: | ---: |
| Predeterminado EN | 10/10 | 56/70 | 2/9 |
| Predeterminado ES | 10/10 | 56/70 | 1/9 |
| Predeterminado CA | 10/10 | 56/70 | 2/9 |
| SPSS EN, ES y CA, cada uno | 3/3 | 12/15 | 1/3 |
| **Total** | **39/39** | **204/255** | **8/36** |

Los 51 PNG completos que difirieron eran de Pie. Los mapas muestran desplazamientos locales del render de etiquetas y diferencias de rasterización. Las cuatro repeticiones en perfiles nuevos (ambos builds y temas, EN) reprodujeron diferencias de Pie dentro de cada build, con los mismos patrones de variación por tipo de imagen. El código de render y la semilla de producción se conservaron. En 27 viewports la diferencia se limitó a la zona de Pie. En ES hubo además una diferencia de pintura en la lista de variables al quedar vacía la selección, fuera de los resultados y con idéntico estado estructurado. Se conservaron las dos capturas y el recorte de esa zona.

**Persistencia.** Guardar y reabrir el OMV en un perfil nuevo con tema predeterminado pasó en los seis pares build/idioma. Coincidieron los datos sintéticos, la selección y los modos relativos guardados, las tablas y el análisis protobuf tras excluir únicamente el índice transitorio de sesión. Se capturaron de nuevo los diez recursos completos en cada reapertura.

**Evidencia.** Dropbox confirmó `/saRa_GUI_Validation/evidencia-5E.3.zip`, 22 668 905 bytes, identificador `id:78abixtvlbgAAAAAAA4X4Q`, SHA-256 `c23f6654d6edc7fa32beb486b46f915b7a1bd822af72d85913b6ccd22839e671`. Contiene 984 archivos en el manifiesto verificado, con escenarios, registros, OMV, PNG originales y mapas. [Carpeta de evidencias](https://www.dropbox.com/home/saRa_GUI_Validation)

**Validación manual pendiente.** En EN, ES y CA, abrir el OMV sintético con el candidato y seleccionar las dos variables válidas y la columna sin datos. Confirmar cinco gráficos por variable válida, niveles y leyendas coherentes y ausencia de gráficos para la columna vacía. Alternar barras y Lollipop por separado y comprobar que cambia sólo el tipo de gráfico elegido. Retirar y reponer una variable, comprobar que sus gráficos desaparecen y vuelven con la selección y que el OMV reabre con los modos guardados. Revisar visualmente las etiquetas de Pie en ambos temas. Registrar PASS, FAIL o NA por comprobación. El mantenedor aprobó la revisión técnica de `b5910f5` y cerró 5E por equivalencia automatizada. La inspección visual humana y la aceptación manual siguen pendientes.

**Resultado.** Piloto viable con el jamovi Flatpak de escritorio y el software ya disponible. Se automatizó la selección de una variable, la retirada y la restauración, se extrajeron tablas del cliente y se verificó el cambio EN → ES → CA → EN con reinicios aislados. El piloto cubre Numerical Data en saRa 1.0.0, build **b8f0774**. La equivalencia de 5A y la aceptación de los otros análisis quedan fuera de esta ejecución.

## Entorno y aislamiento

- GNOME con sesión Wayland, servidor Xwayland y socket X11 disponible para jamovi. Se abrió un servidor X11 anidado Xephyr de 1440 × 960 con autenticación y sin escucha TCP. Es una pantalla independiente para el piloto que requiere el escritorio anfitrión.
- Flatpak con metadatos 2.7.27 y ejecutable jamovi 2.7.30.0. El cliente Electron sirve los marcos de opciones y resultados desde distintos orígenes locales del servidor Python de jamovi. El motor ejecuta el R integrado 4.5.0. La copia de prueba del módulo, en un perfil temporal, coincidió archivo por archivo con el módulo estable instalado y conserva su metadato `b8f0774` (identidad registrada durante el piloto).
- El Flatpak se abrió con perfil Chromium dedicado y sin el permiso normal de acceso al directorio personal. Se habilitó el directorio único del piloto, con una copia del CSV sintético y del módulo. El servidor de jamovi usa un directorio de datos propio en ese entorno. Se cerraron solo los procesos del piloto.
- El acceso a Xephyr, el arranque gráfico con Flatpak y las conexiones locales CDP requirieron ejecución escalada en Codex. También se necesita permiso de escritura específico para guardar la evidencia en el directorio personal solicitado. La depuración fue exclusivamente por loopback, con puerto efímero. Los puertos, cookies y registros internos de la sesión quedan fuera de la evidencia.
- **Herramientas disponibles**: Xephyr, Xwayland, Xorg, ImageMagick import, xwd, xwininfo, xprop, Pillow, Python websocket-client, Chrome y Firefox. El Python del sistema dispone de GI y pyatspi, cuya interfaz de accesibilidad queda sin probar.
- **Herramientas ausentes en las rutas y entornos comprobados**: xdotool, wmctrl, Xvfb/xvfb-run, PyAutoGUI y Playwright. No se instaló software. El servidor incluido también ofrece un modo web que podría evaluarse para CI con navegador headless. Esta variante queda por validar y no cubriría los diálogos nativos de Electron por sí sola.

## Caso piloto y evidencias

Fixture sintético **saRa_4D6_validation_data.csv**, sin filtro activo ni ponderación. SHA-256 del CSV original y de la copia **bea85d1a990da8e0bae7c36ed2b68598df10de7ac80d367846cb92595c91412e**. Se abrió el archivo desde la línea de comandos de jamovi en el perfil de prueba. Se localizó el análisis por los identificadores de módulo saRa y análisis numSummary, y la variable por su elemento de lista. Los clicks CDP se dirigieron al centro del elemento localizado en ese momento, con el desplazamiento del iframe calculado en ejecución.

| Estado | Comprobación | Captura | Datos visibles del cliente |
| --- | --- | --- | --- |
| EN, inicial | Se abre Numerical Data. Statistics presenta etiquetas sin valores ni tabla de frecuencias. | `01-en-initial.png` | `01-en-initial.json` |
| EN, seleccionado | NumericLow con frecuencias y estadísticos, incluida la mediana activada explícitamente. | `02-en-selected.png` | `02-en-selected.json` |
| EN, retirado | Desaparecen las frecuencias y la columna NumericLow. Queda la estructura vacía de Statistics, incluida la etiqueta Median como preferencia conservada. | `03-en-removed.png` | `03-en-removed.json` |
| EN, restaurado | Las dos tablas, sus títulos, cabeceras, celdas y notas coinciden exactamente con el estado seleccionado. Los dos JSON son idénticos byte a byte. | `04-en-restored.png` | `04-en-restored.json` |
| ES, tras reiniciar | En un análisis nuevo, aparecen Estadísticos y Frecuencias de NumericLow. N y los recuentos se mantienen. | `05-es-selected.png` | `05-es-selected.json` |
| CA, tras reiniciar | En un análisis nuevo, aparecen Estadístics y Freqüències de NumericLow. N y los recuentos se mantienen. | `06-ca-selected.png` | `06-ca-selected.json` |
| EN, tras volver a reiniciar | En un análisis nuevo, aparecen Statistics y Frequencies of NumericLow. N y los recuentos se mantienen. | `07-en-after-restart.png` | `07-en-after-restart.json` |

La verificación independiente del CSV obtuvo 500 filas, **480 observaciones válidas**, 20 ausentes y diez niveles numéricos. Los recuentos de 1 a 10 fueron 54, 50, 50, 61, 45, 41, 47, 50, 43 y 39. Se compararon las diez filas de frecuencias, sus acumulados y porcentajes al redondeo del cliente. El acumulado final fue 480 y 100,0 %. Los estadísticos visibles comprobaron N=480, media=5,26, mediana=5,00, DE muestral=2,85, mínimo=1 y máximo=10.

El cliente guarda el idioma elegido desde Preferencias y pide reiniciar. Cada reinicio cargó el mismo CSV sintético en el mismo perfil de prueba. La secuencia de idioma verificó títulos y recuentos en análisis nuevos con opciones por defecto. La conservación del mismo análisis al guardar, reiniciar y reabrir un OMV queda por probar. Los selectores de accesibilidad que incorporan texto traducido requieren adaptación por idioma. El nombre literal NumericLow dentro de la lista del proveedor funcionó en los tres idiomas. También fue necesario esperar a que las tablas tuvieran filas completas, porque el título puede aparecer antes que los datos.

Los PNG de 1280 × 800 proceden del viewport del cliente mediante Page.captureScreenshot. Las barras del sistema y otras ventanas quedan fuera. Cuando una tabla continúa bajo el área visible, su JSON conserva el contenido extraído del DOM. El JSON representa valores presentados y su precisión de pantalla. Una futura comparación de valores sin redondear debe verificarse por separado mediante exportación o el motor R.

En la revisión de los artefactos, las capturas 04–07 muestran tablas total o parcialmente atenuadas o fuera del área visible. Los JSON respaldan el contenido extraído del DOM en esos estados. La estabilidad visual de la captura tras el renderizado queda pendiente. El script de idiomas exigía el título de la tabla de estadísticos, N y los recuentos. Los títulos de frecuencias localizados se corroboraron en los JSON archivados.

## Cobertura pendiente

| Comprobación | Estado y motivo |
| --- | --- |
| Diálogos nativos y AT-SPI | Sin ejecutar. El piloto actuó sobre el cliente web de Electron y abrió el CSV desde la línea de comandos. |
| CI sin escritorio, modo web y navegador headless | Sin ejecutar. Xephyr depende de la sesión gráfica anfitriona. Xvfb y Playwright no estaban disponibles en los entornos comprobados. |
| Guardar y reabrir el mismo análisis en OMV tras reiniciar | Sin ejecutar. Los reinicios crearon análisis nuevos con opciones por defecto. |
| Otros once análisis, filtros, pesos y otras plataformas | Fuera de la matriz ejecutada en GUI-0. |
| Validación de 5A y aceptación manual | Pendientes de su proceso propio. El piloto utilizó el build estable anterior a 5A. |

## Arquitectura propuesta para los doce análisis

1. **Lanzador aislado por build.** Perfil efímero, pantalla dedicada, copia de solo prueba del módulo, CSV/OMV sintéticos versionados, puertos dinámicos y cierre por PID del lote. Manifiesto con versiones, hash de fixtures, build, idioma, viewport y opciones por caso. Xephyr funciona para escritorio Linux. Xvfb o un servidor web independiente con navegador headless son alternativas para CI si se autorizan y se validan.
2. **Adaptador de interfaz.** CDP con Python como punto de partida reproducido. Playwright sobre Electron/CDP puede evaluarse si se autoriza posteriormente. Priorizar identificadores del análisis, roles y nombres accesibles, ámbito del marco y nombres exactos de las variables. Esperar condiciones de finalización verificables. Reservar AT-SPI para diálogos nativos tras comprobar su árbol de accesibilidad. La captura por ID de ventana X11 queda como alternativa al viewport del cliente.
3. **Oráculos separados.** Afirmaciones sobre la interfaz, extracción de tablas HTML a JSON con claves y etiquetas, y cálculos de referencia a partir del CSV o de la API R. Para los gráficos, verificar presencia, paneles, etiquetas y estados vacíos, y adjuntar PNG para inspección. Evitar acoplar la suite al protocolo interno de jamovi. Controlar el ancho de ventana y la posición de desplazamiento cuando se comparen imágenes.
4. **Matriz de casos.** Tres univariantes (categórico, ordinal y numérico) con selección, ausencia, niveles vacíos y frecuencias. Cuatro bivariantes (categórico, ordinal, numérico y mixto) con selecciones incompletas, niveles no observados, orientación y resultados concomitantes. Dos distribuciones (discreta y continua) con cambio de familia y parámetros activos. Mann–Whitney, Wilcoxon y Normality Tests con notas, pares, empates y datos insuficientes. Añadir EN/ES/CA, guardar/reabrir OMV y escenarios de filtrado y pesos como capas de cobertura.

## Conservación y revisión de la evidencia

Carpeta Dropbox `saRa_GUI_Validation/GUI-0/`. El paquete contiene `INFORME.md`, `MANIFIESTO.json`, siete PNG y siete JSON de resultados del fixture sintético. El CSV, los perfiles y los registros internos se conservan fuera del paquete.

La revisión documental comprobó SHA-256 de los 14 artefactos y del fixture contra el registro original, examinó los siete PNG y las tablas guardadas, y confirmó la identidad byte a byte de los JSON 02 y 04. Al inicio, el árbol estaba limpio y HEAD, seguimiento y referencia remota de `task/5-refactoring` coincidían en `407e5331fe20f7a0c2220526f31f2666f30289f6` (Git 2.34.1). Se usaron exclusivamente artefactos archivados.

La propuesta de automatización requiere aprobación por separado. Para una futura revisión manual del build correspondiente, abrir el fixture en Numerical Data, comprobar el estado inicial, añadir NumericLow con la mediana activada, retirarla y restaurarla. Esperar que desaparezcan las frecuencias al retirar la variable y que reaparezcan con N=480 al restaurarla. Reiniciar en ES, CA y EN y comprobar los títulos y recuentos en un análisis nuevo en cada idioma.

## GUI-1 · Infraestructura reutilizable

ChatGPT Módulo saRa aprobó GUI-0 como prueba de viabilidad. Su revisión independiente verificó el acceso a GitHub y Dropbox, la recuperación de los JSON, la equivalencia de selección y restauración y las traducciones EN/ES/CA.

GUI-1 parte de `maintenance/1.0.1` en `2b1d7b7bde308fbfab6b3565c09aa25b73f27fe3`, con un worktree y una rama independientes. La fuente de ese commit difiere del build instalado `b8f0774` exclusivamente en documentación. Se verificó que el módulo instalado coincide archivo por archivo con la copia usada por GUI-0. Las sesiones copiaron ese build a un perfil desechable.

La infraestructura vive en [tests/gui/e2e](../../tests/gui/e2e/README.md). Crea una pantalla Xephyr autenticada, un perfil Flatpak efímero y un cliente CDP restringido a loopback. Identifica los análisis por su ID y resuelve las opciones mediante los identificadores, roles y etiquetas visibles disponibles en sus marcos. La espera exige la forma de resultados prevista por el escenario, estabilidad del DOM, opacidad normal y fin de las animaciones finitas. Para las capturas desplazadas verifica la cobertura de filas y controles en el marco y en el viewport exterior. El extractor conserva títulos, celdas, notas, controles y errores visibles.

El paquete de evidencia contiene informes JSON y HTML, PNG, manifiesto SHA-256 y un PDF opcional de la selección en la primera serie. Los JSON incluyen las instantáneas de cada estado y los índices de los elementos cubiertos por cada pieza. El PDF rasterizado facilita la revisión por páginas. Los PNG permiten revisar detalles finos y los JSON conservan los valores y las etiquetas legibles por máquina.

El escenario Numerical Data usa 81 observaciones válidas en 40 niveles y dos ausentes. La capa funcional comprueba los cuatro estados, la capa estadística compara frecuencias y estadísticos contra el fixture, y la capa de internacionalización contrasta títulos, etiquetas y el encabezamiento de la nota en EN, ES y CA. La aceptación visual queda pendiente de revisión humana o de ChatGPT. Los escenarios Bivariate Categorical y Bivariate Ordinal incluyen datos sintéticos, secuencias de selección, identificadores de opciones y un cálculo de referencia de frecuencias, porcentajes y márgenes. La preparación del OMV con niveles declarados y su ejecución gráfica quedan pendientes.

El alcance verificado corresponde a tablas y controles desplegados en el cliente Linux. Una tabla demasiado ancha o un control que no quepa completo provoca un fallo explícito de cobertura. Los gráficos, los diálogos nativos, CI sin escritorio, otras plataformas, la reapertura de OMV y la aceptación manual del mantenedor quedan pendientes.

### Resultados de GUI-1

| Capa | Resultado |
| --- | --- |
| Funcional | 6/6 sesiones (dos perfiles independientes por idioma) y 24 estados registrados. Las tablas seleccionadas y restauradas coincidieron en las seis sesiones. |
| Estadística | 6/6 comparaciones contra el fixture. Se comprobaron los 40 niveles y el recuento de ausentes, junto con N, media, DE, mínimo y máximo. |
| Internacionalización | 6/6 comparaciones de títulos, etiquetas y encabezamientos de nota en EN, ES y CA. |
| Reproducibilidad | 3/3 comparaciones exactas de los cuatro estados DOM entre series, una por idioma. |
| Evidencia visual | 66 PNG. En cada estado seleccionado, cuatro piezas cubren 51 elementos de tabla, incluidos encabezamientos y notas, y tres piezas cubren 44 elementos de control. El PDF de 24 páginas ocupa 1,56 MB y se pudo rasterizar una página de muestra. La revisión visual formal queda pendiente. |

La prueba preliminar detectó un empate de redondeo en el CSV de 80 observaciones válidas. El fixture final usa 81 para evitar ese empate sin hacer afirmaciones sobre esa regla de formato. La primera llamada de la matriz se interrumpió con SIGTERM tras cinco sesiones. Una nueva matriz con perfiles independientes completó las seis sesiones y produjo los artefactos finales.

Herramientas verificadas en Linux: Git 2.34.1, Python 3.13.9, websocket-client 1.8.0, Xephyr 21.1.4 y Pillow 12.0.0. La metadata Flatpak reportó 2.7.27 y el piloto anterior había identificado el ejecutable 2.7.30.0 en ese entorno. Se verificaron tres pruebas unitarias Python, la sintaxis de Bash y las 34 aserciones del selector en Node 16.14.2. La suite local R 4.6.2 con jmvcore 28.3 dio 3403 PASS, 0 FAIL, 0 WARN y 3 SKIP conocidos. La suite R embebida de jamovi no se repitió para este cambio de infraestructura.

Las evidencias están en [Dropbox GUI-1](https://www.dropbox.com/home/saRa_GUI_Validation/GUI-1). El paquete de 96 archivos incluye el fixture numérico sintético. Se verificaron los hashes del manifiesto y la cobertura registrada de los mosaicos. Los perfiles y registros internos se excluyeron del paquete.

Para la revisión manual, abrir el informe y el PDF. Comprobar en cada idioma que las piezas de Numerical Data muestran el encabezamiento y la nota de frecuencias, que la tabla alcanza el nivel 40 y el acumulado 81 (100 %) y que la selección retirada deja la tabla de estadísticos sin valores. Comparar después las instantáneas de selección y restauración en el JSON.

## GUI-2 · Equivalencia gráfica de 5A

ChatGPT Módulo saRa aprobó la revisión técnica de GUI-1 en `91455e0b8c543358c12dde6e2326d0dc24ece10b`. GUI-2 usa [el runner bivariante](../../tests/gui/e2e/README.md) para comparar el módulo estable y 5A en Linux con el mismo runtime Flatpak, viewport CSS 1280 × 800, escala 1 y posiciones de desplazamiento reproducibles.

| Build | Commit | SHA-256 del archivo JMO |
| --- | --- | --- |
| Estable | `b8f0774c5adccbb6e140b1aa72f67ab93317bca6` | `e435ed2204001925de196361a3b8fd866bf4670f97a19a0f1a4aa2183af7fb7c` |
| 5A | `35f5be7acc6e226fac1247b991b860b95711883a` | `a28df5ea1a81637da1d93c356950a46460ded837209151246a666665fd132a48` |

La compilación de 5A en un worktree separado usó el compilador nativo, el runtime Flatpak R 4.5.0 y una copia de la caché de dependencias del build estable. El compilador regeneró `jamovi/0000.yaml` con el hash corto solamente en el worktree de compilación. Se contrastaron los archivos de los dos módulos con sus archivos JMO y los catálogos compilados ES y CA coincidieron byte a byte. El candidato se cargó mediante una copia en cada perfil temporal. El módulo instalado del mantenedor se verificó contra el JMO estable.

Los OMV deterministas tienen las mismas ocho filas en cada idioma. Siete pares son completos. Las variables tienen datos enteros, niveles nominales u ordinales declarados y un nivel fijado sin observaciones en cada eje. Se prueban las medidas activadas en conjunto, con frecuencias esperadas en Categorical Data, y siete estados de selección por análisis. El oráculo cuenta pares completos y contrasta observadas, esperadas, porcentajes y márgenes a la precisión visible. Para selecciones incompletas el nominal oculta las tablas y el ordinal conserva sus marcadores sin valores anteriores. Se comprobaron los títulos y las etiquetas de tabla y control, y la nota nominal de niveles vacíos. Los guardados OMV se comparan por contenido semántico porque el escritor nativo añade análisis y metadatos del archivo.

La comparación visual conserva PNG completos y piezas de resultados con filas, títulos y notas. La vista general vuelve al origen de las regiones desplazables. Pillow informa diferencias de píxeles por magnitud, con una imagen de diferencia cuando corresponde. La aceptación visual se mantiene pendiente de revisión humana o de ChatGPT.

### Revisión manual pendiente

Abrir el PDF emparejado y, si un detalle requiere ampliación, comprobar el PNG de tamaño completo. Para ambos análisis y los tres idiomas, revisar los estados vacío y de selección incompleta, la tabla completa y los resultados tras recuperar la variable. Deben conservarse los nombres sintéticos, el orden de los niveles, los márgenes de nivel no observado y el total de siete pares. En Categorical Data, revisar además las esperadas y la nota de categorías vacías. Abrir la copia OMV guardada para comprobar el tipo de cada variable, el orden y la retención del nivel fijado. Registrar la aceptación manual por separado de las comparaciones de Pillow.

Entorno registrado: Git 2.34.1, Python 3.13.9, websocket-client 1.8.0, Pillow 12.0.0, Xephyr 21.1.4, jamovi ejecutable 2.7.30.0 y metadata de Flatpak 2.7.27. Pasaron seis pruebas Python, la comprobación de sintaxis Bash y el caso de regresión de Numerical Data en inglés. La suite R completa no se repitió para el cambio de infraestructura.

En las ejecuciones preliminares, el guardado nativo normalizó los metadatos de importación de niveles enteros. El generador adoptó esa representación y fija las fechas de las entradas ZIP. Una repetición detectó una escritura tardía al cerrar un perfil y otra detectó una casilla sin activar al inicio. Se acotó el reintento de limpieza y se añadió una comprobación del estado real después de activar cada casilla.

### Resultados definitivos

| Capa | Resultado |
| --- | --- |
| Funcional, estadística y lingüística | 12/12 sesiones por capa, con dos builds, dos análisis y tres idiomas. |
| Comparación estructurada | 42/42 estados idénticos. Coincidieron tablas, títulos, etiquetas, notas, controles, selecciones, visibilidad, geometría registrada y cobertura de piezas. |
| Guardado y reapertura de OMV | 6/6 ciclos idénticos por contenido. Se guardó y reabrió el análisis nominal en una sesión nueva por build e idioma. Se preservaron los tipos de las cuatro variables, los niveles, el orden, la retención de niveles vacíos y los datos. |
| Pillow | 52/57 pares de imágenes exactos. Los otros cinco difirieron en 5–10 píxeles de los iconos de búsqueda o transferencia, con hasta 11 unidades de diferencia por canal. Las tablas coincidieron píxel a píxel. Las regiones también mostraron variación entre sesiones del mismo build. |
| Aceptación técnica de 5A | ChatGPT Módulo saRa aprobó GUI-2 y el mantenedor aceptó 5A por equivalencia automatizada. |
| Inspección visual humana y aceptación manual | Pendientes. |

La prueba preliminar con grupos desplegados de forma distinta produjo una diferencia real de presentación en el panel de controles. El escenario definitivo normaliza y comprueba el estado de los grupos Celdas, Estadísticos y Gráficos antes de comparar las imágenes.

SHA-256 de los OMV reproducibles.

- EN `0c5df7b2a55619991a5572a39c57c2d70313a41c0175b29e4eb45596a413b3ce`
- ES `aaf9199eab129dfde1d65e64190e543ee5b32c7835dd6c65122c38fed4518fea`
- CA `abad28c556c787806f206c304e352833c17572698083f8c49d203414240d28f6`

El [paquete completo de Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation/GUI-2) contiene el informe compacto, JSON, los PNG originales, los mapas y recortes de diferencias, los OMV y un PDF representativo de 12 páginas. `manifest.json` registra los hashes SHA-256 de todos los archivos del paquete y `equivalence.json` registra las huellas individuales de ambos módulos.

## 5B.3 · Asociación ordinal en jamovi

La revisión independiente de 5B.2 fue aprobada por ChatGPT Módulo saRa. El mantenedor autorizó 5B.3 en `task/5-refactoring`. Al inicio, Git 2.34.1 confirmó que HEAD, la referencia de seguimiento y GitHub coincidían en `f6b0b78`. Las referencias de mantenimiento y GUI eran `2b1d7b7` y `b353c63`.

### Identidad de los módulos

| Build | Commit | SHA-256 del JMO |
| --- | --- | --- |
| 5A | `35f5be7acc6e226fac1247b991b860b95711883a` | `a28df5ea1a81637da1d93c356950a46460ded837209151246a666665fd132a48` |
| 5B | `497e15d01bacf146e299160749491425bc352b0f` | `60193aba550256332b9065a7903dc27f9de4f84bca6f6caf2cf464e5781a4594` |

Se reutilizó el JMO de 5A y se compiló 5B en un worktree separado con jmvtools 28.4, R integrado 4.5.0 y una copia de la caché. El compilador detectó jamovi 2.7.30 (metadatos Flatpak 2.7.27). El runner contrastó los 881 archivos de cada módulo con su JMO. Los catálogos compilados ES y CA coinciden byte a byte. Se usaron perfiles Flatpak desechables, X11 anidado y viewport 1280 × 800 a escala 1. Python 3.13.9, websocket-client 1.8.0 y Pillow 12.0.0.

### Comprobaciones

- Fixture de GUI-2 con ocho filas, siete pares completos, empates y niveles declarados sin observaciones, ampliado con una variable constante. El oráculo independiente enumera pares y comprueba los cinco recuentos, los ocho índices a precisión visible y la nota localizada para los cuatro índices indefinidos. Se comprueban ejes intercambiados, selecciones parciales, retirada, restauración y recuperación de la selección original.
- Bar plot, Heatmap y Alluvial plot por separado, con filas y columnas en X. Se comprueba que cambia el recurso, que el PNG se decodifica, que llegan dos cuadros de animación y que el recurso sigue vigente al capturar. La captura del viewport muestra la parte visible del gráfico. El PNG del recurso conserva el gráfico completo de 900 × 400.
- Ocho pruebas Python aprobadas, sintaxis Bash válida y los tres hashes del fixture original de GUI-2 reproducidos. La compilación solo generó el metadato de build en el worktree temporal. Las pruebas completas de R de 5B.2 se conservaron como evidencia previa.
- El intento continuo terminó con SIGTERM tras las dos primeras sesiones. La matriz definitiva se ejecutó por idioma y guardó un manifiesto por pareja.

### Resultados definitivos

| Capa | Resultado |
| --- | --- |
| Funcional, estadística y lingüística | 6/6 sesiones por capa, una por build e idioma. |
| Estados estructurados | 45/45 idénticos. También coincidieron la geometría registrada y la cobertura de las piezas. |
| Gráficos | 18/18 recursos PNG y 18/18 capturas de viewport idénticos. |
| Imágenes totales | 82/90 pares idénticos. Las diferencias de los ocho pares restantes se conservaron. |

Cada diferencia ocupó cinco píxeles de un rectángulo de 3 × 3 del icono de búsqueda, con un máximo de 11 unidades por canal. Se observaron variaciones en la misma región entre el ensayo EN y la ejecución definitiva de `497e15d`. Las regiones de las tablas coincidieron píxel a píxel. El paquete contiene los PNG originales, mapas y recortes, los JSON, tres PDF emparejados, los OMV sintéticos y los manifiestos SHA-256. La revisión visual humana y la aceptación manual siguen pendientes.

Dropbox confirmó `INFORME.md` y `evidencia-5B.3.zip` en la carpeta [5B](https://www.dropbox.com/home/saRa_GUI_Validation/5B). El ZIP contiene 294 archivos verificados. Su SHA-256 es `a7c426368e73d4ee1ad81b20ffd4b45e274d08dd9742b7f2ebbc5ec61378883c`.

### Revisión manual pendiente

Para cada idioma, cotejar las piezas PNG de la tabla de pares, los índices y las notas en el estado constante. Verificar los resultados al retirar y recuperar la variable. Abrir los PNG completos de los gráficos en ambas orientaciones para revisar títulos, ejes, leyendas y niveles no observados. Examinar los mapas de diferencias junto a sus dos originales. Registrar la aceptación manual por separado.

### Aceptación automatizada de 5B

ChatGPT Módulo saRa aprobó la revisión independiente del checkpoint `958aa3e`. El mantenedor cerró 5B por equivalencia automatizada para el candidato `497e15d`. La inspección visual humana y la aceptación manual siguen pendientes.

## 5C.3 · Wilcoxon en jamovi

La revisión independiente de 5C.2 fue aprobada por ChatGPT Módulo saRa. El mantenedor autorizó 5C.3 en `task/5-refactoring`. Al inicio HEAD, seguimiento y remoto coincidían en `fd96658`. Mantenimiento estaba en `2b1d7b7` y la rama GUI en `b353c63`.

| Build | SHA-256 del JMO |
| --- | --- |
| 5B `497e15d` | `60193aba550256332b9065a7903dc27f9de4f84bca6f6caf2cf464e5781a4594` |
| 5C `8818d5a` | `4deb312d59252ed8d755dc19b218065d17f1a06fc906afcde6390d0e6d97c94d` |

Se reutilizó el archivo verificado de 5B y se compiló 5C en un worktree separado con jmvtools 28.4, R integrado 4.5.0 y una copia de la caché. El compilador detectó jamovi 2.7.30 (metadatos Flatpak 2.7.27). El runner comparó todos los archivos de cada módulo con su JMO. Los dos catálogos compilados ES y CA coincidieron byte a byte. Se usaron perfiles Flatpak desechables en Xephyr, viewport 1280 × 800 y escala 1.

### Comprobaciones

- Fixture CSV determinista de 14 filas. El oráculo independiente verifica T, z, ambos p, correlación biserial, medianas, Hodges–Lehmann, intervalos y las tres filas de rangos. Se combinaron empates, ceros, un único par válido, intervalos no disponibles y un IC efectivo de Hodges–Lehmann del 88 % cuando se pide 95 %.
- F4E.4-02. El oráculo obtiene 13 y 12 pares válidos por análisis, o 11 en ambos con eliminación listwise. Añadir un par incompleto con un dato válido conserva los resultados listwise de los otros dos pares. F4E.4-03. Retirar todos los pares oculta la tabla T. Restaurar el primer par recupera sus valores y notas. F4E.5-03. El título reconstruido coincide con el catálogo de cada idioma.
- La captura espera un recurso de imagen decodificado, deja pasar dos cuadros de animación y confirma su vigencia tras capturar. Se guardó el PNG completo de cada gráfico y la captura correspondiente del viewport. El bootstrap usa 999 réplicas y el helper de producción fija la semilla 104729 y restaura el estado aleatorio. La repetición EN de 5B reprodujo los tres PNG byte a byte. La referencia numérica de intervalos se regeneró con R 4.5.0, DescTools y boot y coincidió byte a byte con el JSON versionado.
- Diez pruebas Python aprobadas y sintaxis Bash válida. El código funcional y el chequeo estático de fase 4 quedaron intactos. Se registró en 5F la ampliación futura del chequeo a las funciones auxiliares. Se reutilizó la auditoría estadística completa de 5C.2.

### Resultados

| Capa | Resultado |
| --- | --- |
| Funcional, estadística y lingüística | 6/6 sesiones por capa, una por build e idioma. |
| Comparación estructurada | 36/36 estados idénticos, con las mismas tablas, notas, títulos, controles, selecciones, geometría y cobertura. |
| Gráficos completos | 9/9 PNG idénticos píxel a píxel, tres exactos y seis bootstrap. |
| Imágenes totales | 57/57 pares idénticos píxel a píxel, incluidos los seis viewports de gráficos. |

El paquete contiene los CSV sintéticos, JSON, PNG originales, PDF con los gráficos emparejados y manifiestos SHA-256. La comparación automatizada encontró igualdad exacta en las imágenes capturadas. La inspección visual humana y la aceptación manual siguen pendientes.

Dropbox confirmó `INFORME.md` y `evidencia-5C.3.zip` en la carpeta [5C](https://www.dropbox.com/home/saRa_GUI_Validation/5C). El ZIP contiene 199 archivos verificados. Su SHA-256 es `768b1503cf7a4ac3f61fd080973430ffd97666933579d01a0a81b0657f8fe193`.

### Revisión manual pendiente

En cada idioma, cotejar la tabla de cada par y las notas en los estados listwise, corto, cero e insuficiente. Confirmar que al retirar los pares desaparece la tabla y que vuelve con el título localizado y la nota de empates original. Consultar los PDF y los PNG completos para revisar leyendas, medianas e intervalos. Registrar la aceptación manual por separado.

### Aceptación automatizada de 5C

ChatGPT Módulo saRa aprobó la revisión independiente del checkpoint `a34022f`. El mantenedor cerró 5C por equivalencia automatizada para el candidato `8818d5a`. La inspección visual humana y la aceptación manual siguen pendientes.


## 5D.3 — Distribuciones continuas en jamovi

La revisión independiente de `e7caa28` aprobó 5D.2. El mantenedor autorizó compilar el candidato, ejecutar perfiles aislados en EN/ES/CA, guardar y reabrir un OMV sintético, archivar las evidencias y publicar el checkpoint documental de 5D.3. HEAD, seguimiento y remoto vivo coincidían en `e7caa28` al inicio.

| Build 1.0.0 | SHA-256 del archivo JMO |
| --- | --- |
| Referencia `8818d5a`, equivalente en código a `a34022f` | `4deb312d59252ed8d755dc19b218065d17f1a06fc906afcde6390d0e6d97c94d` |
| Candidato `02520b6de0b5f7c490092a00f492523ba244c396` | `d37149a06ff858026e0836cedaa80c641bf2592f6af99fc334a51c37e603d152` |

El compilador nativo detectó jamovi 2.7.30. Los metadatos de Flatpak indican 2.7.27 y el asunto del despliegue indica 2.7.30. Se reutilizó la caché del build de 5C con R integrado 4.5.0. El primer intento se detuvo porque Flatpak no veía la caché aislada. El build válido montó solo la copia de trabajo y su caché, con acceso a home y red revocado. Los 881 archivos de cada módulo extraído coincidieron con su JMO. Los catálogos ES y CA de los dos builds coincidieron byte a byte. El runner copió esos módulos verificados a perfiles desechables, con Xephyr, viewport 1280 × 800 y escala 1.

### Cobertura y resultado

- Seis familias por sesión: Normal, t, χ², F, Exponencial y Uniforme. Se contrastaron densidad, acumulada, supervivencia, intervalo y cuantil. El oráculo independiente llamó directamente a `stats`, con parámetros propios, para verificar celdas a la precisión visible, colas extremas e infinitos. Para Normal, la supervivencia visible en `x=10` fue `7.62e−24`; para Uniforme se comprobó densidad cero fuera de soporte, CDF 0 por debajo y 1 por encima y un cuantil superior de 1 en el límite.
- Se leyeron los títulos numéricos y las notas en los PNG completos mediante Tesseract 4.1.1. Pasaron 30 títulos por sesión, 180 en total. Las ventanas previstas para t(1) y F(2,2) dieron 9.03 % y 8.33 % de masa omitida, respectivamente, como muestran sus notas. Los gráficos de cuantiles infinitos incluyen la nota de representación finita. También se verificaron títulos de análisis, tablas, encabezados de gráficos y controles en los tres idiomas.
- En la misma instancia, t con grados de libertad `-1` mostró el rechazo localizado de la ruta gráfica, con celdas vacías y sin recursos de imagen activos. Normal calculó con los grados de libertad inválidos retenidos en el campo inactivo. Al volver a t reapareció el rechazo. Al corregir a `1` regresaron las tablas y los cinco gráficos de referencia de t. La condición genérica ante una media Normal `NaN` es preexistente según 5D.2 y se deja registrada sin intervención.
- Se guardó y reabrió el OMV sintético de cada sesión en un perfil nuevo, con los mismos datos, tablas y cinco gráficos completos. El análisis persistido se cotejó con el esquema protobuf del runtime. Se comparó el contenido completo del mensaje tras excluir exclusivamente el campo `index`, que cambia al restaurar la sesión. Los valores del índice quedan registrados en el JSON.
- El capturador espera un recurso actual decodificado y dos cuadros de animación, y confirma que el recurso sigue vigente tras la captura. El primer recorrido conservó los 120 gráficos completos y 33 estados exactos, con una discrepancia ES de viewport por un gráfico aún cargando. El recorrido definitivo exigió también los cinco gráficos completos al recuperar Normal y obtuvo igualdad en los viewports. El primer recorrido permanece en la evidencia con mapas y recortes, incluidos cambios menores en bordes de casillas y estado de la cinta. Pasaron diez pruebas Python y la comprobación de sintaxis Bash.

| Capa | Resultado final |
| --- | --- |
| Perfiles | 6/6 sesiones principales y 6/6 reaperturas, con códigos de salida 0 |
| Estados estructurados | 33/33 exactos |
| PNG completos | 135/135 exactos, incluidos gráficos iniciales, recuperación y reapertura |
| Viewports | 30/30 exactos |
| Total de imágenes | 165/165 pares exactos, sin máscaras |

### Reproducción y archivo

La cápsula incluye el escenario, los oráculos, los comandos nativos y de ejecución, los registros, el esquema de reproducción, los JSON, los PNG, los mapas de diferencia del primer recorrido, los OMV y el manifiesto SHA-256. El `README.md` del ZIP identifica las variables de los módulos y el esquema protobuf del runtime. Los comandos de repetición, desde el checkout con las herramientas del proyecto y las variables indicadas, son:

```bash
export TMPDIR="$audit_dir" PYTHONPATH=tests/gui/e2e
Rscript --vanilla "$audit_dir/evidence/oracle.R" "$audit_dir/evidence/oracle.json"
bash "$audit_dir/evidence/matrix.sh" en es ca
python3 -B "$audit_dir/evidence/check_dom.py" "$audit_dir/evidence"
python3 -B "$audit_dir/evidence/check_render.py" "$audit_dir/evidence"
python3 -B "$audit_dir/evidence/compare.py" "$audit_dir/evidence"
python3 -B -m unittest discover -s tests/gui/e2e -p 'test_*.py'
bash -n tests/gui/e2e/launch.sh
```

Dropbox confirmó `/saRa_GUI_Validation/evidencia-5D.3.zip`, de 13 876 796 bytes, identificador `id:78abixtvlbgAAAAAAA3txw`. El manifiesto interno cubre 431 archivos y se verificó antes del empaquetado. SHA-256 del ZIP `442e4a7ec170709aae95dad4cb2bf68b2e94be1ea84646a39742f993814aa830`. [Carpeta de evidencias en Dropbox](https://www.dropbox.com/home/saRa_GUI_Validation)

### Revisión manual pendiente

- Abrir las distribuciones continuas en el candidato y cotejar los títulos y notas de los PNG de referencia en EN, ES y CA. Los gráficos de t y F deben mostrar la masa fuera de la ventana y los cuantiles infinitos deben conservar su nota.
- Introducir `-1` en los grados de libertad de t, pasar a Normal, volver a t y corregir a `1`. Normal debe calcular inmediatamente, el valor inválido debe conservarse hasta corregirlo y el rechazo debe desaparecer tras la corrección.
- Abrir el OMV sintético guardado. Deben conservarse los datos, las opciones, las tablas y los cinco gráficos. Registrar el entorno, el resultado y PASS/FAIL/NA.

El mantenedor aprobó documentalmente la revisión independiente de `68a6c46` y cerró 5D por equivalencia automatizada para `02520b6`. No se detectaron regresiones en el alcance comprobado. Siguen pendientes la inspección visual humana y la aceptación manual en jamovi. [Informe](REPORT.md#5d3--equivalencia-gráfica-de-distribuciones-continuas)
