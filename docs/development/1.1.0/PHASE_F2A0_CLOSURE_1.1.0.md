# Cierre de F2-A0 · Preparación del constructor

**12 de diciembre de 2026 · PASS de preparación funcional y metodológica.**
El mantenedor ratificó D76–D125 sin reconsideraciones. Son 50 decisiones
nuevas y 115 adicionales acumuladas desde D11 hasta D125. Se conservan
E1–E10, C1–C9 y las decisiones anteriores.

En `feature/regression`, F1-C quedó definitivamente cerrada en R puro,
consolidada y publicada en `b4fb46ed95996f8f6bbd42851b57d78360a58c07`.
El [acta F1-C.6](PHASE_F1C_CLOSURE_1.1.0.md) conserva el estado anterior
a esa publicación, los fallos históricos, sus resoluciones y el seguimiento.
Las menciones a F1-C abierta en el material inicial de F2-A0 son históricas.

| Ámbito | Estado al entregar GIT-F2A0 |
|---|---|
| Diseño y referencias | PASS de preparación. [Decisiones](DECISIONS_1.1.0.md#ratificación-de-f2-a0) y [contrato consolidado](F2_BUILDER_CONTRACT_1.1.0.md). |
| Documentación de F2-A0 | Incorporación local sobre `b4fb46e`. Consolidación Git y publicación pendientes de autorización. |
| Viabilidad F2-A1 | Inventario tecnológico preliminar preparado. Piloto sin ejecutar. P01–P18 y la representación persistente propuesta requieren ratificación específica. |
| Constructor productivo | Sin implementar. Requiere cualificar el piloto y obtener autorización. |
| Aceptación T01–T56 | Los 56 cotejos productivos siguen pendientes. |
| Integración jamovi | Pendiente en F6/F8, incluida la aceptación manual del mantenedor. |

## Evidencia y procedencia

Fuente externa en Dropbox, `saRa_GUI_Validation/F2-A0-preparation-20261212/`.
Se verificaron 24/24 entradas de `SHA256SUMS_FINAL` y la igualdad con la
copia local de preparación. La huella SHA-256 del manifiesto es
`175e4d4ed063d08df431d2eaaa2bb78e40b262e16268e1da5f4904a1b94f132b`.
Los manifiestos original, v2 y de la adenda verifican 6/6, 12/12 y 7/7
entradas respectivamente. Hay solapamientos.

| Fuente | Incorporación |
|---|---|
| `DECISIONES_D76_D117.md` y `F2_A0_adenda/DECISIONES_D118_D125.md` | 42 + 8 textos literales en el registro de decisiones. |
| `CONTRATO_F2.md` y `F2_A0_adenda/CONTRATO_F2_ADENDA.md` | Contrato único con precedencia acotada de la adenda. |
| `MATRIZ_T01_T40.tsv` y `F2_A0_adenda/MATRIZ_T41_T56.tsv` | [Matriz completa](../../../audit/f2-a0/MATRIZ_T01_T56.tsv) de la adenda. Se conservan cabecera y 40 + 16 filas en orden. |
| `VALIDACION_LOCAL.md`, `ENTORNO_R.txt` y `CIERRE_PREPARACION_F2_A0.md` | Historia del comparador, entorno y veredicto final. El cierre recoge también la ejecución posterior a la entrega de la adenda. |

## Referencias parciales

| Batería | Escenarios con referencia parcial | Verificadas | Referencia específica pendiente |
|---|---|---:|---|
| Original v2 | T01–T13, T15–T20, T30–T37 | 27/27 | T14, T21–T29, T38–T40 |
| Adenda | T41–T44, T46–T56 | 15/15 | T45 |
| Total | 42 de 56 escenarios | 42/42 | 14 escenarios |

La cobertura preliminar es **75 %**. Cuenta escenarios con al menos una
referencia parcial. Cada fila de la matriz conserva su cotejo productivo
obligatorio, también en los 42 casos con referencia. Ninguna batería carga
saRa. Los resultados generados con funciones de R no validan por sí mismos
esas funciones, la equivalencia con jmv ni la interfaz.

La versión inicial `oraculos_F2.R` falló en T06 al comparar la matriz
de potencias con `poly(raw = TRUE)`. Se reprodujo ese FAIL histórico.
El único cambio de v2 es el comparador `close`. Comprueba tipo numérico,
dimensiones y longitud, y compara valores convertidos con `as.numeric`
sin los atributos particulares de la base. Conserva `1e-9`. Los atributos
y la parametrización exigidos por la matriz siguen sujetos a cotejo.

En R 4.6.2 se repitieron dos ejecuciones por batería vigente. Los RDS
coincidieron byte a byte entre ejecuciones y con los cuatro originales.
El expediente externo conserva v1, las matrices parciales y los binarios.
La carpeta `F2_A0_adenda/` contiene los archivos de la adenda.

| Archivo de origen | SHA-256 |
|---|---|
| `CONTRATO_F2.md` | `38c2ea47f0d6830e8bd3dcb2b422e34cd0ce3b3b108d4c6b209ce48be62f2333` |
| `DECISIONES_D76_D117.md` | `3d0786358947ebfc9d0409b98e63dcb81b0c345f21089504d0052852e9aba6b2` |
| `F2_A0_adenda/CONTRATO_F2_ADENDA.md` | `a798a7c5eb764a001f78d9967917bd68b9af911378f8c45c8059ee4ef3c6d089` |
| `F2_A0_adenda/DECISIONES_D118_D125.md` | `bf98e1f34e0f95c279a3f67f2a97be637b49017fa7daa46a2cfe546cb20d8514` |
| `F2_A0_adenda/MATRIZ_T01_T56.tsv` | `0e5e3cb4497a1a758034dcd6cf6ab666b6db8c355e8b7858fcdde8ff424ee1a3` |
| `F2_A0_adenda/MATRIZ_T41_T56.tsv` | `af3b8fdb6c3fab6ebbb6d6a6e609150f61acdc627f98f733198c7b137ed236d1` |
| `F2_A0_adenda/oraculos_adenda.R` | `73a0f52b5c95939c41e1a1cfbd045362eec9b31bc3578b515284b8eb2e707b8e` |
| `F2_A0_adenda/referencias_adenda_1.rds` | `fc9b10eeb82b557565122900639b72bb51ac013e5804b6efca67e44eedc0a1c8` |
| `F2_A0_adenda/referencias_adenda_2.rds` | `fc9b10eeb82b557565122900639b72bb51ac013e5804b6efca67e44eedc0a1c8` |
| `MATRIZ_T01_T40.tsv` | `8f699d5c93fa238794b71fdeb5b99e21cd824f58172bc7e2ae06ef3f01ed4cb0` |
| `oraculos_F2.R` | `f0d7b802f383b6b14671bef45777d8000d720f9866ffae0438f0b090d8750d81` |
| `oraculos_F2_v2.R` | `d418352e22b3b6f9b5aba565072142e035f6f043266f92f0cb7fb340248d321b` |
| `referencias_v2_1.rds` | `9a0ba5b19a41fbe2321793f61162a751b3292b3389b242067163218402b75d79` |
| `referencias_v2_2.rds` | `9a0ba5b19a41fbe2321793f61162a751b3292b3389b242067163218402b75d79` |

## Traspaso

Antes de avanzar, revisar el expediente externo
`saRa_GUI_Validation/GIT-F2A0-20261212-b4fb46e/`. El código y las diez
suites se cotejaron por identidad con `b4fb46e` sin repetir las campañas
de F1-C. Mantener F1A-01/02 para F6/F8, F1A-03 y D17 para F2/F6 y
[los demás seguimientos](PHASE_F1C_CLOSURE_1.1.0.md#límites-y-seguimiento).
El piloto necesita revisión y autorización propias. El cierre de F2 y
la revisión del calendario siguen pendientes.

[Reproducción y aceptación](VALIDATION_1.1.0.md#referencias-de-f2-a0) ·
[Tareas](TASKS_1.1.0.md#traspaso-de-f2-a0) ·
[Informe](../REPORT.md#git-f2a0--preparación-del-constructor)
