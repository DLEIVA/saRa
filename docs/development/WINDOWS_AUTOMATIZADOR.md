# Automatizador Windows de saRa

Estado **PENDING en Windows**. El ejecutor compila desde el SHA indicado
con `git archive`, sin instalar el JMO en el perfil habitual. La auditoría
del JMO usa el R integrado y las bibliotecas nativas de la copia ZIP
(`base`, `jmv` y la biblioteca del propio R).

## Preparación

- Usar Windows x64, PowerShell 5.1 o posterior, Git y Python 3.11 o
  posterior con `websocket-client` disponible. Para 9D se necesita
  también `protobuf`, igual que en el ejecutor CDP de Linux.
- Disponer del ZIP de jamovi 2.7.41, R externo 4.5 x64 UCRT con los
  paquetes `jmvtools` y `node` ya disponibles, y Rtools45. El ejecutor
  detecta `Rscript.exe` en PATH o en la instalación estándar y Rtools45
  mediante `RTOOLS45_HOME` o su ruta estándar. Para ubicaciones alternativas
  pasar `-Rscript`, `-Rtools` o `-Python`.
- Desde una cuenta de Windows exclusiva de validación, distinta de la
  habitual, abrir PowerShell en una copia Git fuera de Dropbox. Cerrar
  otras instancias de jamovi de esa cuenta antes de validar 9D. El
  ejecutor no instala paquetes, no abre el ZIP original in situ y
  deposita el módulo de prueba en el directorio de módulos de su copia
  temporal del ZIP. La GUI usa además un perfil Chromium temporal.
- Mantener la estructura de Dropbox del inventario de retorno. Las
  rutas `copia` del inventario se resuelven desde la raíz de evidencias
  que contiene la carpeta del inventario. `-Entradas` apunta al
  directorio Linux de las siete copias originales verificadas, junto
  al archivo `SHA256SUMS`. El JMO Windows histórico se usa solo como
  caché verificada, sin reutilizar su propio paquete saRa compilado.

## Ejecución

Ajustar las dos variables de ruta iniciales y usar una carpeta de
salida nueva. Repetir exactamente la invocación para reanudar.

```powershell
$evidencias = 'D:\Dropbox\saRa_GUI_Validation'
$zip = 'C:\SaRa\jamovi-2.7.41-win64.zip'
$entrada = Join-Path $evidencias '9D-intercambio-linux-dFksyC\entradas'
$retorno = Join-Path $evidencias '9D-prueba-aislada-linux-j3FxiE\INVENTARIO_RETORNO.json'
$cache = Join-Path $evidencias '9-local-r4\Windows\01_Modulo_Windows\saRa_1.0.0_win-x64.jmo'
$salida = Join-Path $evidencias '9D-windows-nativo-r1'
.\ejecutar_windows.ps1 -Commit 8fd469fa75c75227f9406da2c5e6077bf6fdbcb8 `
    -JamoviZip $zip -JmoDependencias $cache -Salida $salida `
    -Validar9D -CuentaValidacion (whoami.exe) -Entradas $entrada -InventarioRetorno $retorno
```

Para compilar y auditar únicamente, omitir desde `-Validar9D` y elegir
otra salida. `RESUMEN.json` registra identidad, estados y SHA-256 por
etapa. El ejecutor verifica artefactos PASS antes de reutilizarlos y
crea un directorio nuevo por reintento. Código 1 indica fallo y código 2
indica GUI pendiente por un prerrequisito de esa etapa. En modo de solo
compilación las etapas OMV quedan PENDING.

## Revisión del mantenedor

- Revisar `build.json`, `dll.json` y `dependencias.json`. Esperar DLL PE
  x64, cero bibliotecas de Linux y PASS para los paquetes cargados,
  incluido `lmom`. Comprobar la procedencia de `jmvcore` en `base`.
- En cada OMV bloqueado, comprobar que el recálculo F9 confirmó todos
  los análisis de saRa, los cuatro límites coinciden con la referencia
  Linux y las notas de confianza reemplazan al error `lmom`.
  `comparacion.json` registra la reparación separada de la equivalencia.
- Verificar las pruebas independientes de superioridad X e Y y la
  apertura, el recálculo y la equivalencia de las cinco copias de
  retorno Linux. Las copias nuevas y sus hashes quedan en la etapa
  correspondiente.
- La aceptación manual de Windows permanece PENDING en el informe.
  Revisar las copias y sus notas en jamovi y completar el contraste
  bidireccional antes de considerar F9-03, 9D o 9E.

## Incidencias de ejecución integral diferidas (2026-12-10)

Se registraron una importación de `fcntl` incompatible con Windows,
una dependencia de Pillow sin documentar y un problema de acceso a
objetos Git al cambiar de cuenta. El mantenedor difiere la ejecución
integral y su diagnóstico, sin bloqueo para 1.0.1. La aceptación de los
retornos se obtuvo manualmente.
