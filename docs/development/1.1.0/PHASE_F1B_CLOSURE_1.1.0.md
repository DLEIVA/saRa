# Cierre de F1-B · Preparación de datos para regresión

El 12 de diciembre de 2026 el mantenedor aceptó el **PASS técnico en R
puro** de F1-B.4 y autorizó el cierre formal y la publicación de F1-B en
`feature/regression`. La base de implementación es
`ad4824ddd381c469352d5c66457298685433ed85`. El commit que contiene este
documento consolida el código, las pruebas y el cierre. La comprobación
del SHA publicado queda en el expediente F1-B.5. F1-C requiere
autorización independiente.

## Desarrollo y aceptación

| Lote | Resultado y evidencia |
|---|---|
| F1-B.0 | Consolidó D11–D60 sobre `f29038a8715e051ec94a4cbf6c009dd254ce77a8`. Verificó las 15 huellas del expediente experimental y delimitó implementación y aceptación. D61 completó el contrato de exclusiones. |
| F1-B.1 | Implementó el núcleo puro y obtuvo 138/138 aserciones en 7/7 grupos focalizados. El mantenedor reprodujo el resultado con `testthat::test_local`. |
| F1-B.2 | Aceptación independiente de B01–B24, 24/24 PASS, 434 aserciones. B21 corregido, C01 y C02 añadieron 36 aserciones. Con las focalizadas se obtuvieron 608/608. La segunda ejecución reprodujo la matriz y los 27 archivos de comparaciones byte a byte. |
| F1-B.3 | Auditoría con PASS condicionado. A01 y A02 reprodujeron MED-01 y A03 reprodujo MED-02. Se confirmó la independencia de los oráculos en su alcance y se mantuvo INFO-01 para integración. |
| F1-B.4 | Reprodujo los defectos en la copia auditada, corrigió ambos y añadió 19 aserciones en dos grupos. Obtuvo 627/627 aserciones testthat, 36/36 grupos, B01–B24 24/24 y A01–A09 9/9. Las 608 aserciones históricas conservaron su resultado y los 27 archivos de comparaciones coincidieron byte a byte con F1-B.2. |

B21 original usa datos base aunque la nota describe los de B20.
Se mantuvo intacto. Su variante usa los datos de B20 y retira `z` de
los predictores requeridos. El oráculo independiente comprueba que
109 vuelve al ajuste y a los candidatos. MED-01 se resolvió rechazando
IDs de texto marcados como `bytes` antes de cotejar identidades. MED-02
se resolvió aplicando una validación de clase exacta de factores antes
de evaluar sus niveles o ausencias.

## Contrato definitivo

- `.saraRegressionPrepare(data, response = NULL, covariates, factors, original_id, active, original_ids = NULL, case_label = NULL, order_by = NULL)`
  recibe un `data.frame` base en orden runtime. El llamador declara la
  unión de predictores requeridos por los bloques efectivos y dependencias
  automáticas. Los nombres repetidos se deduplican dentro de cada rol.
  Los roles de respuesta, covariable y factor son excluyentes entre sí.
  Respuesta y covariables son numéricas sin clase. Se admiten factores
  base y ordenados base. Los campos auxiliares admiten texto, lógicos,
  numéricas y esos factores. Las subclases requieren normalización en
  el futuro adaptador.
- Los IDs originales son únicos, no ausentes y de texto no vacío o
  números finitos. Se rechaza la codificación `bytes` y se conserva la
  equivalencia UTF-8/Latin-1, incluida la detección de duplicados.
  `original_id` y `active` se alinean con los datos entregados. Si se
  proporciona `original_ids`, representa el universo completo en orden
  original y contiene todos los IDs del runtime. Sus filas omitidas por
  el runtime quedan como filtradas. Si falta el universo, el recuento
  original y el total filtrado quedan desconocidos y el núcleo deja como
  desconocidas las posiciones originales.
- La salida distingue `ok`, `empty_sample`, `incomplete_selection` e
  `invalid_input`. Se devuelven máscaras de universo original, actividad,
  validez de predictores, validez de respuesta, validez conjunta, ajuste y
  predicción potencial. El ajuste usa las filas activas válidas para
  predictores y respuesta. Los candidatos requieren actividad y
  predictores válidos. Ambos devuelven IDs y datos tipados en orden
  runtime. El núcleo preserva la entrada, los niveles declarados y los
  observados en el ajuste, con una observación por ID.
- El mapa conserva ID, posiciones original, runtime, analítica y
  diagnóstica, y etiquetas y orden auxiliar opcionales. Se conservan
  motivos múltiples y un resumen primario. D61 fija la precedencia
  filtrada, predictor inválido, transformación inválida reservada para
  F2, respuesta inválida y válida. Las etiquetas duplicadas o ausentes
  y la falta de orden auxiliar quedan fuera de la elegibilidad. El
  diagnóstico desempata por posición original cuando se conoce. En
  su ausencia marca la secuencia de respaldo como `runtime_only`.
- `.saraRegressionExpandRows(values, original_id, target_ids)` valida
  los dos mapas y alinea por ID un vector lógico, numérico, de texto o
  factor base u ordenado base sobre un destino explícito. Rechaza IDs
  de origen ajenos al destino. Devuelve IDs de destino y valores con
  ausencias tipadas donde no hay dato de origen.

| Decisiones | Aplicación |
|---|---|
| D26–D27 | Máscaras diferenciadas y una muestra común a todos los bloques. |
| D28–D29, D61 | Identidad, posiciones y etiqueta separadas. Motivos múltiples y precedencia excluyente. |
| D30 | Recuentos para la futura tabla opcional de Model Fit. |
| D31–D32 | Etiquetas y orden independientes del ajuste. Conservación de posiciones para diagnosticar huecos. |
| D33 | Disponibilidad de predictores para candidatos. La estimabilidad corresponde a fases posteriores. |
| D34 | B01–B24 cotejados con oráculos independientes. |
| D35 | La deduplicación de requisitos se limita a columnas originales. Los términos y el rango se resolverán en F2 y F1-C. |

## Reproducción y expedientes

F1-B.4 usó R 4.6.2, testthat 3.3.2 edición 3 y pkgload 1.5.3.
Las 627 aserciones, en 36 grupos, se distribuyen en 157
focalizadas, 434 de B01–B24 y 36 complementarias. Se registraron cero
fallos, errores, advertencias u omisiones. Los nueve casos
adversariales se ejecutaron aparte. En F1-B.5 coincidieron las huellas
del código y las pruebas con las copias aceptadas y se reutilizó esa
evidencia. La reproducción focalizada usa el comando que ejecutó
el mantenedor, desde la raíz y con el [protocolo temporal](../VALIDATION.md#temporary-test-artefacts).

```r
testthat::test_local(
  path = ".",
  filter = "^regression-design$",
  reporter = "summary",
  stop_on_failure = TRUE
)
```

| Expediente | Identificación y contenido |
|---|---|
| F1-B.0 | `saRa_expediente_20261211`, 15 huellas verificadas. SHA-256 de `SHA256SUMS`: `4ccf63151526d6db4f2815305a884b4ded3223cc697010f15cab923172e208ee`. |
| F1-B.1 | `F1-B.1-20261212-ad4824d.1dxu83`. Huellas, estados Git y log focalizado. |
| F1-B.2 | `F1-B.2-20261212-ad4824d.cdZQTM`. Fixtures intactos, oráculos, B21 corregido, ejecutor, matriz y comparaciones. |
| F1-B.3 | `F1-B.3-20261212-ad4824d.PIABBz`. Auditoría, matriz de cumplimiento, copia exacta y pruebas adversariales. |
| F1-B.4 | `F1-B.4-20261212-ad4824d.Mj620l`. Candidato aceptado, diff, resultados y ejecutor reproducible. |
| F1-B.5 | Expediente en Dropbox con prefijo `F1-B.5-20261212`. Informe, SHA del commit, estado Git, comprobación del remoto y manifiesto de integridad. |

Los expedientes F1-B.1–F1-B.5 están en `saRa_GUI_Validation` de Dropbox.
El manifiesto `candidate.sha256` de F1-B.4 identifica el código y las
pruebas aceptadas.

## Seguimiento

- INFO-01 permanece en F6/F8. El adaptador debe acreditar procedencia,
  completitud y alineación de los IDs, el universo y la actividad.
- F1A-01 y F1A-02 mantienen seguimiento obligatorio en F6/F8. La
  cualificación nativa del mapeo, Output y los pesos de jamovi queda
  pendiente, incluida la repetición obligatoria de A6.
- F1A-03 se conserva en el diseño posterior de F2/F6 junto con D17.
  El reordenamiento en una única acción requiere validar identidad de
  términos, jerarquía y orden final. [Cierre F1-A](PHASE_F1A_CLOSURE_1.1.0.md)

[Arquitectura](ARCHITECTURE_1.1.0.md#contrato-f1-b) · [Decisiones](DECISIONS_1.1.0.md) · [Validación](VALIDATION_1.1.0.md#resultado-de-f1-b4)
