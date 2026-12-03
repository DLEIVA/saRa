# GUI-0 · Viabilidad de la validación gráfica de saRa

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
