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
- `contingency-plan.json` incluye dos escenarios bivariantes preparados y su referencia estadística calculada a partir de pares sintéticos.

## Escenarios bivariantes preparados

`contingency_cases()` define el mismo recorrido para `bivcat` y `bivord`, con identificadores de análisis y opciones de jamovi. Se puede reutilizar el adaptador de marcos, el extractor, las esperas y el generador de evidencias. El primer paso pendiente es guardar un OMV sintético desde jamovi con los pares de `input`, declarando los tres niveles de cada variable aunque el último carezca de observaciones. Para Ordinal Data se debe fijar además el orden declarado. CSV por sí solo no representa estos metadatos.

1. Abrir el análisis con ambas selecciones vacías. Seleccionar solo filas y después solo columnas. Comprobar la estructura de selección incompleta y que no se reutilicen valores anteriores.
2. Seleccionar ambas variables. Activar observadas, porcentajes por fila, columna y total. Comprobar conteos y totales contra `contingency_reference()`, incluidos el caso incompleto descartado y los márgenes de los niveles vacíos.
3. En Categorical Data, activar `exp` y comparar con el producto de márgenes dividido por el total. En Ordinal Data, comprobar el orden de los niveles. Las proporciones con denominador vacío aparecen como `null` en la referencia para que el escenario contraste el estado indefinido.
4. Intercambiar ejes, comparar con la referencia transpuesta y retirar una variable. Verificar de nuevo el estado incompleto.

Los escenarios bivariantes permanecen preparados para ejecución futura. La aceptación de GUI-1 cubre la matriz numérica, la reproducción y la evidencia registrada. Los diálogos nativos, CI sin escritorio, OMV y otras plataformas requieren validación propia.

[Informe técnico y estado](../../../docs/development/GUI_VALIDATION.md)
