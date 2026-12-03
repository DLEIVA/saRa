# Validación gráfica de saRa en Linux

GUI-1 ejecuta Numerical Data en el cliente real de jamovi Flatpak. El runner genera el CSV sintético y crea un perfil nuevo por ejecución e idioma. Usa un build de saRa que ya existe en el equipo y copia sus archivos al perfil de prueba.

## Requisitos y ejecución

Se necesita una sesión gráfica Linux con X11 o Xwayland, Xephyr, xauth, mcookie, xwininfo, Bash, jamovi Flatpak, Python 3.10+ y websocket-client. Pillow es opcional para generar el PDF. La sesión debe permitir abrir Xephyr y conectar por loopback. La ruta de salida debe ser nueva, estar fuera del checkout y tener un directorio padre existente.

```bash
audit_dir=$(mktemp -d)
TMPDIR="$audit_dir" python3 -B tests/gui/e2e/run.py \
  --module "$HOME/.jamovi/modules/saRa" --build b8f0774 \
  --output "$audit_dir/evidence" --runs 2 --pdf
```

Para una comprobación corta, añadir `--locale en --runs 1`. Repetir `--locale` para restringir la matriz a varios idiomas. El runner compara `--build` con `build-hash` en la metadata del módulo. Corresponde al operador verificar la procedencia del módulo y su compatibilidad con el commit evaluado.

Xephyr elige su propia pantalla y usa autenticación X11 sin escucha TCP. El Flatpak inicia con el acceso a home revocado y un perfil temporal explícito. Electron expone CDP en loopback con puerto efímero. El adaptador solo acepta la URL WebSocket del puerto local anunciado. Se conservan las evidencias del CSV sintético y se limpian los perfiles, cookies y registros al salir. Los archivos que producen la aplicación y su perfil quedan bajo el directorio temporal de cada sesión.

## Resultados y criterios de aceptación

| Capa | Verificación |
| --- | --- |
| Funcional automatizada | Abrir Numerical Data, comprobar el estado inicial, seleccionar NumericLow, retirarlo y restaurarlo. Las tablas deben desaparecer o reaparecer según la selección. Los resultados seleccionados y restaurados deben coincidir exactamente. Se comprueba el idioma configurado y se espera el resultado de cada acción. |
| Comparación estadística | Contrastar 40 filas de frecuencias, acumulados y porcentajes, dos ausentes, N, media, DE muestral y extremos con los valores generados independientemente en Python y la precisión visible. El fixture de 81 valores válidos evita empates de redondeo en los porcentajes. |
| Internacionalización | Contrastar los títulos de ambas tablas, cinco etiquetas estadísticas, encabezamiento de la nota y etiqueta de la opción de frecuencias. El nombre sintético de la variable se conserva. |
| Evidencia visual | Revisar los PNG o su PDF y confirmar que las tablas tienen contraste normal y que las piezas solapadas cubren títulos, filas, notas y controles. La cobertura geométrica se comprueba por código. La decisión visual queda pendiente de revisión humana o de ChatGPT. |

Para aceptar la reproducibilidad, las cuatro instantáneas de cada idioma deben coincidir en las dos series independientes. La comparación cubre títulos, tablas, notas, controles y errores visibles. Las imágenes se conservan para inspección.

La espera combina la condición esperada por el escenario, estabilidad de la instantánea del DOM durante 700 ms, visibilidad y opacidad de las tablas, ausencia de animaciones finitas activas y fuentes listas. Las capturas desplazadas esperan dos frames y vuelven a comprobar el estado de pintura. Se verifica la cobertura de las esquinas de cada fila o control dentro del iframe y de la ventana exterior. Ante una fila o un control que no cabe íntegro, se registra el fallo de cobertura. El enfoque usa el DOM del cliente y se probó en el runtime descrito en el informe. Para gráficos remotos u otros análisis hará falta una condición de finalización específica.

## Archivos

- `report.json` contiene resultados por serie e idioma y los estados del DOM. Los estados individuales también se guardan por separado.
- `report.html` permite revisar los estados y las imágenes. Abrirlo junto a sus PNG.
- Los PNG ofrecen una vista general de los cuatro estados y piezas solapadas de todas las filas visibles por desplazamiento y de los controles desplegados en el estado seleccionado. El JSON documenta la cobertura de las piezas y las tablas de la restauración.
- `visual-evidence.pdf` reúne las capturas del estado seleccionado en la primera serie, con una imagen por página y un rótulo de origen. Se conserva el PNG para revisar detalles finos.
- `manifest.json` registra el build, el entorno y los hashes SHA-256 de los archivos. `synthetic.csv` registra el fixture numérico utilizado.
- `contingency-plan.json` incluye los dos escenarios bivariantes y su referencia estadística calculada a partir de pares sintéticos.

## GUI-2 · Comparación bivariante de dos builds

Preparar el archivo JMO estable y compilar el candidato con el compilador nativo de jamovi desde su propio checkout. Extraer cada archivo en su directorio aislado o usar un directorio ya verificado. Pasar la subcarpeta `saRa` de la extracción y el archivo JMO correspondiente. El runner comprueba el identificador de build y compara individualmente los hashes de todos los archivos del módulo con el JMO antes de abrir el perfil de prueba.

```bash
audit_dir=$(mktemp -d)
TMPDIR="$audit_dir" python3 -B tests/gui/e2e/run_bivariate.py \
  --stable /ruta/estable/saRa --stable-archive /ruta/estable/saRa.jmo \
  --candidate /ruta/candidato/saRa --candidate-archive /ruta/candidato/saRa.jmo \
  --output "$audit_dir/evidence"
```

Por defecto se ejecutan `bivcat` y `bivord` en EN, ES y CA sobre `b8f0774` y `35f5be7`. Las opciones `--locale` y `--analysis` permiten ensayos parciales y el informe registra el número de pares que se pidió ejecutar. El perfil cambia en cada combinación de build, idioma y análisis.

Los OMV de datos se generan con cuatro variables enteras, dos nominales y dos ordinales, con tipos y niveles fijados, incluyendo un nivel sin observaciones por eje. Las entradas ZIP tienen orden y fechas fijos. El runner recorre los estados vacío, solo fila, solo columna, completo, ejes intercambiados, retirada y recuperación. El build estable proporciona el catálogo lingüístico de referencia. Los resultados completos se contrastan con conteos y cálculos independientes derivados de los pares sintéticos. Se compara aparte la equivalencia exacta de resultados, notas, control y selección entre ambos builds. En el recorrido nominal de cada idioma se guarda el OMV desde jamovi, se abre en una sesión nueva, se comprueba que la tabla guardada aparece y se vuelve a guardar. Los dos guardados se contrastan con los tipos, datos, orden y metadatos de todos los niveles del original.

El runner mide el viewport y la escala, vuelve al origen del desplazamiento para las vistas generales y registra la geometría y los elementos cubiertos por las piezas de las tablas. Pillow compara cada par de PNG sin máscaras. Distingue igualdad exacta, discrepancias de hasta dos unidades por canal y diferencias mayores que requieren inspección. Una discrepancia de baja amplitud es una descripción numérica. Su relevancia la decide la revisión visual. `equivalence.json` registra las capas por separado. El PDF muestra capturas representativas por pares y los PNG conservan toda la resolución. `manifest.json` contiene SHA-256 de los artefactos, incluido el informe de equivalencia.

## 5B.3 · Asociación ordinal y gráficos

Usar el mismo runner con los módulos extraídos y sus archivos JMO. La opción de asociación ejecuta exclusivamente Ordinal Data.

```bash
audit_dir=$(mktemp -d)
TMPDIR="$audit_dir" python3 -B tests/gui/e2e/run_bivariate.py \
  --stable /ruta/5A/saRa --stable-archive /ruta/5A/saRa_35f5be7.jmo \
  --candidate /ruta/5B/saRa --candidate-archive /ruta/5B/saRa_497e15d.jmo \
  --stable-build 35f5be7 --candidate-build 497e15d --ordinal-association \
  --output "$audit_dir/evidence"
```

El OMV amplía el fixture de GUI-2 con una variable ordinal constante. Se activan los ocho índices y se recorren nueve estados de tablas. Un oráculo enumera pares completos y contrasta los cinco recuentos, los ocho índices a la precisión visible y las notas localizadas. El estado recuperado debe reproducir las tablas iniciales, incluidas las notas.

Cada gráfico se activa por separado y se captura con filas y columnas en el eje X. La espera exige un recurso nuevo respecto a la orientación anterior, decodificación correcta, dos cuadros de animación y estabilidad del recurso hasta la captura. El PNG completo del recurso se archiva junto a la captura del viewport desplazado al gráfico. Se comparan ambas imágenes y se conservan los mapas de diferencias. El PDF empareja los PNG completos de los gráficos con muestras de tablas para la revisión.

[Informe técnico y estado](../../../docs/development/GUI_VALIDATION.md)

## 5C.3 · Wilcoxon

Usar el runner con `--wilcoxon`, `--stable-build 497e15d` y `--candidate-build 8818d5a`, pasando ambos módulos extraídos y sus JMO como en 5B.3. Usar `--locale en`, `--locale es` o `--locale ca` para ejecutar una pareja de perfiles por separado.

El fixture CSV contiene siete columnas numéricas y 14 filas. El escenario comprueba doce estados. El oráculo Python determina los casos completos, los rangos promediados, los estadísticos T y z, ambas probabilidades y la correlación. La referencia de los intervalos se puede regenerar con `wilcoxon-reference.R fixture-en.csv wilcoxon-reference.json` mediante Rscript 4.5.0 con DescTools, boot y jsonlite del entorno jamovi. Incluye la nota y el encabezado del IC de Hodges–Lehmann cuando el nivel efectivo difiere del solicitado.

Se guarda el PNG completo de cada intervalo de mediana, además del viewport desplazado al primer gráfico. El recurso debe estar decodificado y seguir vigente tras la pintura. Los intervalos bootstrap son reproducibles por la semilla 104729 del helper existente. La ejecución exige que sus PNG completos y los de intervalos exactos coincidan píxel a píxel. Las diferencias del viewport se conservan para revisión.
