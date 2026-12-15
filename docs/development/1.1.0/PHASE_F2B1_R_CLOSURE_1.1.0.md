# F2-B.1 — Cierre del componente R

Fecha: 15 de diciembre de 2026.

Rama: feature/regression.

Núcleo estructural R1: d0cb8a7.
Arquitectura integrada RC2:
0ca6d6135c0bca79a846196edda4a1325e4b3b57.

## 1. Dictamen y alcance

PASS técnico del componente R integrado,
consolidado localmente.

F2-B.1 no se considera cerrada en su alcance
nativo. La aceptación del componente R no
sustituye la cualificación en jamovi.

## 2. Ratificación del mantenedor

El 15 de diciembre de 2026 el mantenedor ratificó
las seis decisiones arquitectónicas revisadas
de F2-B.1-D, incluidas sus condiciones adicionales,
y autorizó F2-B.2 y F2-B.3 en R puro.

Las decisiones revisadas tienen precedencia sobre
los requisitos tecnológicos incompatibles de
documentos anteriores.

Se conservan los requisitos metodológicos
D11-D125, salvo las revisiones arquitectónicas
expresamente ratificadas, y las obligaciones
T01-T56, A6, D18, F6 y F8.

## 3. Arquitectura vigente

### R1. Núcleo estructural

Esquema estructural v1, grafo solicitado,
identificadores conceptuales locales, historial
y asignador monotónico.

Se conserva la distinción entre declaración
persistente y representaciones derivadas.

No se permite reutilizar identificadores retirados
ni retroceder silenciosamente el historial.

### R2. Resolución semántica

La referencia nativa Variable al dataset actual
constituye la referencia operativa.

No se exige acreditar continuidad física
histórica de una columna para resolver una
referencia semánticamente compatible.

Se mantienen separados los identificadores
conceptuales, las referencias activas y la
información histórica sobre identidad física.

Una columna homónima compatible puede resolverse
sin afirmar que sea físicamente la original.

No se permite sustituir automáticamente una
referencia por otra de nombre diferente ni
recuperar nombres históricos como fallback.

Se validan roles, tipos, niveles, referencias
y dependencias.

Los cambios incompatibles bloquean la resolución
y requieren revisión. Los intercambios conocidos
de modelo y los cambios relevantes de procedencia
deben tratarse explícitamente.

No se permite reducir silenciosamente el modelo.

Se bloquea la reutilización de una misma columna
mediante distintos identificadores estadísticos
como respuesta o predictor.

Los roles auxiliares pueden compartir columnas.
Las transformaciones múltiples deben partir
de la misma identidad conceptual.

### R3. Transporte exacto

El esquema estructural conserva la versión 1.

El transporte utiliza transport_version = 2L.

Los parámetros double finitos se representan
mediante cadenas hexadecimales canónicas de
16 caracteres, en orden de bytes de red.

Se normaliza el cero negativo a cero positivo.
Se rechazan tokens inválidos, no canónicos
o correspondientes a valores no finitos.

El agregado contiene:

- transport_version;
- envelope: representación estructural tipada;
- bindings: referencias semánticas activas.

El diseño nativo previsto utiliza Group y Array
con campos Variable para las referencias activas.

La migración del transporte anterior exige
verificación explícita de su procedencia numérica.

No se recupera silenciosamente un legado cuando
la declaración actual está presente pero es
inválida o corresponde a una versión desconocida.

La entrada decimal localizable y la persistencia
nativa v2 siguen pendientes de cualificación.

### R4. Edición declarativa

Una declaración persistente y un borrador local.

Cancelar descarta el borrador sin escribir.

Aplicar prepara una propuesta completa de
declaración, validada estructuralmente.

Se comprueba la base observada, sin afirmar
atomicidad, exclusión de escritores, CAS
ni confirmación autoritativa del host.

R valida la declaración recibida antes de
permitir el procesamiento estadístico.

Una declaración inválida se conserva para
diagnóstico y reparación.

La recuperación es explícita, no automática.

En el incremento actual R4 admite cambios de
enlaces sobre el mismo grafo estructural.

Las modificaciones estructurales y la recuperación
de revisiones anteriores requieren las transiciones
controladas de F2-B.3, preservando el historial.

### R5. Vigencia y procedencia

La validación y las operaciones futuras deben
utilizar una misma entrada capturada en R.

La captura registra declaración, datos,
orden de filas, filtros, pesos y evaluador.

La comparación exacta identifica cambios
en la entrada, pero no acredita vigencia
en el host al publicar un resultado.

Los resultados históricos no recuperan permisos
de ejecución ni se presentan como actuales
sin la correspondiente cualificación.

Los estados desconocidos de filtros o pesos
no se consideran inactivos.

Los pesos activos no soportados producen un
diagnóstico explícito de bloqueo conforme a A6.

No se autoriza todavía ajuste integrado,
publicación, exportación ni Output.

La muestra efectiva y la correspondencia
de filas requieren validación posterior.

Las capturas son objetos internos temporales.
No se autoriza deserializar capturas externas.

### R6. Aceptación

Se adapta la matriz de aceptación al contrato
revisado, sin contabilizar pruebas experimentales
como aceptación productiva nativa.

Se mantienen T01-T56, A6 y las obligaciones
posteriores F6 y F8.

## 4. Implementación

- R/regression-spec.R
- R/regression-spec-wire.R
- R/regression-spec-wire-v2.R
- R/regression-spec-resolve.R
- R/regression-spec-declaration.R
- R/regression-spec-edit.R
- R/regression-spec-execution.R

El incremento RC2 incorpora cinco componentes R,
once archivos de pruebas permanentes y doce
fixtures autónomas, sin nuevas dependencias.

No modifica análisis activos ni el motor OLS.

## 5. Aceptación técnica

| Bloque | Aserciones |
|---|---:|
| Regresión histórica | 6427 |
| Núcleo estructural | 202 |
| Transporte hexadecimal | 1282 |
| Resolución semántica | 106 |
| Declaración integrada | 48 |
| Edición declarativa | 59 |
| Vigencia y procedencia | 57 |
| Correcciones transversales | 19 |
| Puertas finales | 33 |
| Total | 8233 |

Dos ejecuciones independientes del candidato
aislado y una desde el repositorio productivo.

24699 aserciones ejecutadas en esas tres campañas.

Cero fallos, errores, advertencias y omisiones.

22 archivos permanentes y 184 grupos efectivos.

Se acreditan las huellas SHA256 del código,
la reproducibilidad histórica y la identidad
binaria del sobre estructural de referencia.

La limpieza formal posterior conserva exactamente
las expresiones R de las pruebas.

## 6. Rendimiento

Benchmark preliminar con 1000000 filas y
tres columnas:

- Datos: 19,07 MiB.
- Captura: 19,09 MiB.
- Preparación: 0,440 segundos.
- Comparación: 0,395 segundos.

Resultados correspondientes al equipo Linux
utilizado y al escenario ensayado.

Pendientes datasets anchos y pico de memoria.
No constituye una cualificación exhaustiva
de recursos.

## 7. Obligaciones pendientes

- A-02: resolución y metadatos nativos.
- D-01: aplicación y edición en el host.
- D-02: vigencia y publicación en runtime.
- C-I01/C-I02: transporte nativo exacto v2.
- A6: detección nativa de pesos activos.
- Correspondencia efectiva de filas y filtros.
- Persistencia OMV del agregado.
- Entrada decimal localizable.
- Recuperación estructural F2-B.3.
- Cualificación de los distintos modos de exportación.
- Aceptación integral T01-T56.

Se conservan D-04, E-01 y E-02 y las demás
incidencias anteriores no resueltas expresamente.

## 8. Evidencias externas

Dropbox/saRa_GUI_Validation:

- F2-B.1-A-20261215
- F2-B.1-B-20261215
- F2-B.1-C-20261215
- F2-B.1-C-manual-20261215
- F2-B.1-D-20261215
- F2-B.1-D-ratificacion-20261215
- F2-B.1-RC2-acceptance-20261215
- F2-B.1-RC2-productive-20261215
- F2-B.1-RC2-productive-commit-20261215

No se incorporan artefactos experimentales al
repositorio productivo.

## 9. Continuación autorizada

F2-B.2: expansión de términos y jerarquía.
F2-B.3: bloques y transiciones estructurales.

Ambos incrementos en R puro, conforme a la
ratificación del mantenedor.

No se extiende esta autorización a integración
estadística, instalación nativa o publicación.

Consumo adicional de Codex durante el
desarrollo local de RC2: 0 pp.
