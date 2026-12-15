# F2 · Contrato del constructor de modelos

## Actualización vigente · 15 de diciembre de 2026

Contrato tecnológico vigente para la declaración persistente, las referencias activas, la edición y la vigencia.

Véase el [cierre R de F2-B.1 y contrato revisado](PHASE_F2B1_R_CLOSURE_1.1.0.md).

Las decisiones tecnológicas revisadas allí documentadas
prevalecen sobre las formulaciones anteriores incompatibles.
Se conservan los requisitos metodológicos y las obligaciones
de aceptación no modificados expresamente.

Las secciones siguientes conservan la trazabilidad del
diseño anterior y deben interpretarse conforme a esta
actualización.

**Diseño funcional y metodológico ratificado el 12 de diciembre de 2026.**
Este contrato desarrolla [C2](SPECIFICATION_1.1.0.md#c2-constructor-de-modelos)
y [D76–D125](DECISIONS_1.1.0.md#ratificación-de-f2-a0). Mantiene C1–C9,
D11–D75 y los contratos aceptados de F1-B y F1-C.

## Procedencia y alcance

En `F2-A0-preparation-20261212`, `CONTRATO_F2.md` define el diseño
original. `F2_A0_adenda/CONTRATO_F2_ADENDA.md` prevalece exclusivamente
en las cuestiones resueltas por D118–D125. La tabla identifica dónde
se aplican las precisiones. Los nombres de paneles proceden del diseño
en inglés. Las propuestas de `RESULTADOS_Y_PLAN.md` y
`F2_A0_adenda/PLAN_TRASPASO.md` conservan su carácter de propuestas
en todo lo que exceda las decisiones ratificadas.

| Apartado original | Aplicación consolidada | Escenarios relacionados |
|---|---|---|
| Interfaz y presentación | D76–D93, D95, D117 y D120 | T01–T05, T38–T40, T45 y cualificación nativa |
| Representación, expansión y edición | D94–D110, D113–D115, D122 | T15–T29, T38–T40, T48–T50 |
| Transformaciones y muestra | D97–D100, D111–D113, D118–D121, D123 | T03–T14, T30–T33, T41–T47, T51–T52 |
| Predicción e interfaces | D91, D113–D115, D119, D121, D124 | T34–T37, T43–T44, T47, T53–T54 |
| Límites y viabilidad | D116–D117, D125 | T38–T40, T55–T56 y piloto F2-A1 cerrado en su alcance estructural |

## Interfaz y resultados

La cabecera mantiene Dependent Variable, Covariates y Factors. Con pesos
activos se conserva la advertencia nativa de OLS sin ponderar, sin
selector de pesos ni replicación de casos. Mantener el orden relativo
de los paneles de jamovi, el formato nativo de tablas, gráficos, notas
y referencias, y las traducciones EN/ES/CA. Usar «polinomios ordinarios»
y «polinomis ordinaris». No aplicar señalización automática por colores.

| Panel | Comportamiento previsto |
|---|---|
| Model Builder | Conservar Predictors, Blocks, flechas y Add New Block. Advanced Model Builder comienza plegado y reúne biblioteca, configuración y previsualización. Mostrar componentes y distinguir solicitudes de términos automáticos. |
| Reference Levels | Selección explícita de referencia y dummy por defecto. Simple coding sujeto a D120. |
| Assumption Checks | Agrupar por supuesto. Seleccionar orden de observaciones para dependencia, incluidos DW y ACF. F4 concreta RESET, BP/Koenker y GQ/HMC. |
| Model Fit | R y R² por defecto. Comparaciones por bloques con muestra común, rango efectivo y elegibilidad. Información muestral opcional según D26–D33 y D61. |
| Model Coefficients | Elegir covarianza clásica o HC0–HC4. Identificar codificación y método. Separar coeficiente, término, predictor y bloque para los contrastes de F3. |
| Influential Observations | Panel propio. La propuesta incluye resumen, tabla por ID y gráficos de influencia. |
| Estimated Marginal Means and Effects | Representar efectos lineales y no lineales con la base completa. Las pendientes locales siguen en estudio. |
| Predictions | Elegir modelo acumulado para observaciones existentes y perfiles nuevos. Conservar IC medio clásico o HC e intervalo individual clásico según C9. |
| Save | Seleccionar modelo para columnas guardadas. Crear columnas físicas solo mediante Output solicitado, alineado por ID, con invalidación, respeto de filtros y ausencias y sin duplicados. |

Opciones avanzadas plegadas y resultados adicionales bajo demanda.
La propuesta de presentación incluye R² ajustado, AIC/BIC/RMSE y F
opcionales, Estimate, SE, t, p, IC y estandarizados según C3. Las
maquetas no fijan convenciones inferenciales ni valores iniciales adicionales.

## Identidad y edición

Se mantiene C2 para OLS simple y múltiple. Los ordinales se tratan como
categóricos por defecto. El intercepto está activo por defecto y se puede
retirar. La selección stepwise queda fuera del alcance.

- Separar la especificación persistente (variables, IDs estables de bloque,
  solicitudes, referencias, jerarquía y parámetros solicitados) del estado
  derivado (muestra, bases ajustadas, términos efectivos, columnas y
  resultados). El formato concreto de persistencia sigue abierto.
- Registrar predictor → término conceptual → componente → columna, bloque,
  dependencias y todas las procedencias. La identidad incluye variable,
  familia, parámetros y centrado. Las etiquetas y la igualdad de valores
  en una muestra no definen identidad. La fórmula R es descriptiva.
  Conservar el mapa posicional para los contrastes de F3.
- Incorporar inicialmente los predictores como efectos principales del primer
  bloque. Respetar las estructuras personalizadas. Resolver los modelos
  acumulativos por prefijos, agregando al bloque actual las dependencias
  ausentes y conservando las procedencias de solicitudes redundantes sin
  duplicar componentes anteriores.
- Reconstruir desde las solicitudes al editar o reordenar. Previsualizar y
  confirmar los cambios de expansión antes de aplicar la reordenación en
  una sola acción con IDs estables. Una cancelación conserva el estado.
  Mantener visibles los bloques vacíos, sin F incremental ficticio.
- Al retirar una solicitud, mantener como automático lo que siga requerido.
  Ofrecer eliminación de dependientes o restricción explícita con advertencia.
  En modo restringido respetar las omisiones deliberadas y expandir completas
  las bases solicitadas. Un cambio de codificación puede cambiar el espacio.

## Marginalidad e interacciones

La jerarquía fuerte predeterminada incluye todos los subconjuntos no
vacíos de variables distintas. Incorporar las potencias ordinarias
inferiores y todos los productos requeridos. Así, X²Z con X y Z ya
presentes añade X², XZ y X²Z. Las bases ortogonales y spline se
incorporan completas, sin jerarquía artificial entre columnas spline.
Expandir los factores con todos los contrastes de su codificación.
La identidad de la interacción es independiente del orden de selección.
El orden de columnas debe ser determinista.

D122 permite interacciones de transformaciones de una misma variable.
Con idéntico centrado y unidades, sumar los exponentes de potencias
ordinarias compatibles y conservar las procedencias. En jerarquía fuerte,
los grados 2 y 3 generan x¹…x⁵ más el intercepto si corresponde. Evitar
duplicar el intercepto de base. Con centros distintos, bases ortogonales
o spline, conservar productos y advertir posibles redundancias. Compartir
parametrizaciones idénticas entre modelos. Para distintos grados ortogonales
verificar identidad real antes de compartir. Distinguir duplicidad exacta,
redundancia funcional y deficiencia numérica de rango. Las columnas
compartidas pueden representar hipótesis distintas.

## Bases y niveles

- **D118.** Ofrecer polinomios ordinarios por defecto, con centrado
  explícito opcional, y ortogonales. Construir potencias finitas incluso
  con pocos valores distintos. F1-C decide el rango sin eliminar conceptos
  por tolerancia. Un grado ortogonal imposible por falta de valores
  distintos produce un error global estructurado. No rebajar el grado ni
  excluir filas para construir la base. Registrar no finitos individuales
  según D61. El motor OLS sigue sin centrar automáticamente.
- **D119.** Conservar niveles declarados, orden y referencia. Advertir si
  falta la referencia. Con intercepto, referencia A y solo B y C observados,
  conservar 1, I(B), I(C). En ese diseño simple A no es estimable y B y C
  pueden serlo. Con un solo nivel observado conservar el factor, advertir
  y delegar el rango. Rechazar niveles desconocidos y evaluar por separado
  los declarados ausentes del ajuste.
- **D120.** Mantener dummy. Antes de habilitar simple coding, fijar el
  entorno y cotejar parametrización, intercepto, coeficientes, contrastes
  y predicción con `jmv::linReg` y una referencia independiente con la
  misma muestra y referencia. El nombre de la opción no acredita paridad.
  No equiparar automáticamente grand mean con media observada.
- **D121.** Admitir B-splines y splines cúbicos naturales, sin penalización.
  Elegir df automático o nudos manuales y derivar la dimensión sin fuentes
  contradictorias. Conservar familia, grado, intercepto de base, nudos
  internos y fronteras efectivos. Evaluar con `predict` sobre la base
  ajustada o un evaluador equivalente. Distinguir salida del rango analítico
  y cruce de fronteras. Permitir extrapolaciones finitas y estimables con
  advertencias explícitas, comprobando la disponibilidad del valor.

## Muestra común y predicción por bloque

1. **D123.** Entregar a F1-B la unión de variables originales requeridas
   por todos los términos efectivos, incluidos los automáticos. Partir de
   las filas analíticas provisionales, con sus IDs, máscaras y motivos.
   Evaluar las transformaciones requeridas y retirar simultáneamente las
   filas con invalidez individual. Conservar los motivos múltiples y la
   [precedencia D61](ARCHITECTURE_1.1.0.md#contrato-f1-b).
2. Reconstruir sobre las restantes hasta estabilidad, sin readmisión y con
   un máximo de N+1 evaluaciones. Registrar los IDs retirados por iteración
   y los parámetros finales. Ante muestra agotada o imposibilidad global
   devolver un estado estructurado, sin buscar subconjuntos convenientes.
   Al cambiar datos u opciones reiniciar desde la muestra activa.
3. Ajustar las bases compartidas exclusivamente en la muestra común
   estable. Conservar centro, recurrencia de `poly`, parámetros spline
   y codificación. Entregar a F1-C X finita por bloque, intercepto explícito
   según la especificación, respuesta e IDs en el mismo orden. Transportar
   las filas L con ese orden de columnas. F1-C decide rango, anidamiento
   efectivo, estimabilidad y disponibilidad.
4. **D124.** Evaluar cada candidato activo con los predictores y
   transformaciones de su bloque acumulado. Reconstruir su fila con los
   parámetros ajustados sin reestimarlos. La ausencia de respuesta por sí
   sola permite candidatura. La ausencia de un predictor requerido la
   impide para ese modelo. No extender la máscara final a todos los bloques.
   En T53, el ID 103 sin Z es candidato para M1 y queda fuera de M2.
   El ID 106 sin respuesta es candidato para ambos.
5. Conservar ID y orden original. Guardar residuos solo en filas de ajuste.
   Las filtradas nunca reciben Output. Prever interfaz compatible o capa
   F2 explícita que preserve el resultado histórico de F1-B para el modelo
   final, las 627 aserciones de aceptación y las pruebas vigentes.

## Recursos y transferencia

**D125.** Antes de expandir productos cartesianos o reservar matrices,
contar componentes, columnas y bytes con aritmética comprobada. Estimar
también copias, QR y covarianzas cuando proceda. Aplicar las protecciones
incluso sin GUI. Ante límites técnicos advertir y devolver estado estructurado,
sin truncar términos ni rechazar solo por `p ≥ n`. T56 calcula el coste
sin reservar la matriz y requiere ensayar un presupuesto inferior al coste.

Mantener la [transferencia de F1-C](PHASE_F1C_CLOSURE_1.1.0.md#transferencia-a-f2f8).
F3 conserva inferencia y contrastes, F4 los supuestos, F5 influencia,
efectos y predicciones, y F6/F8 integración y aceptación nativa.
Se mantienen el bloqueo de anidamientos aproximados y las decisiones
pendientes de precisión inferencial de F3, incluido `η_F3`.

## Cuestiones pendientes

- Especificar y probar orden y multiplicidades de nudos, fronteras y
  parámetros incompatibles antes de producción (T14, T46). No corregir
  entradas silenciosamente. Completar el cotejo T45 antes de simple coding.
- Medir los límites técnicos de grado, orden de interacción, columnas y
  memoria. Las maquetas y T55–T56 no establecen umbrales de producción.
- D117 exige cualificar mediante API públicas la interacción nativa,
  arrastre, edición atómica, previsualización, persistencia de IDs y
  transformaciones en OMV, traducciones, estados y avisos. F2-A1 se cerró
  con P01–P18 (18/18 PASS) y ratificación del piloto estructural Linux.
  No acredita todavía la API definitiva, las traducciones productivas ni
  la integración F6/F8. Véase [cierre F2-A1](PHASE_F2A1_CLOSURE_1.1.0.md).

[Matriz T01–T56](../../../audit/f2-a0/MATRIZ_T01_T56.tsv) ·
[Validación](VALIDATION_1.1.0.md#referencias-de-f2-a0) ·
[Cierre de preparación](PHASE_F2A0_CLOSURE_1.1.0.md)

## Condiciones tecnológicas ratificadas · 14 de diciembre de 2026

- Separar ID conceptual persistente de identidad física de columna. El
  nombre es una etiqueta, el rol una restricción. Solo mantener el enlace
  automático si se acredita continuidad física; ante identidad distinta o
  incierta conservar la referencia pendiente, bloquear el cálculo afectado
  y exigir revinculación explícita. A-02 permanece alta y obligatoria en F2-B.
- Priorizar API nativas y documentadas de jamovi. Documentar mecanismo,
  versiones, persistencia, confirmación y recuperación antes de implementar
  edición. El override protobuf experimental no se autoriza para producción.
  Cualquier alternativa no pública requiere justificación y aprobación propia.
- Mantener opciones tipadas, esquema versionado, migración, rechazo de
  versiones desconocidas, validación R, confirmación única, recuperación,
  IDs no reutilizables, dependencias, procedencias y bloques vacíos.
- Vincular cada vista previa al estado de partida. Invalidarla ante cambios
  de operandos, destino, parámetros, datos, filtros, muestra u otras opciones
  que alteren sus consecuencias. Exigir nueva vista y revalidación R antes
  de confirmar una propuesta obsoleta. Rechazo o cancelación conserva el
  estado confirmado.
- Mantener D-04/D125 para F2-C/D/E; E-01/E-02 se implementarán en F6 y
  verificarán en F8 (EN/ES/CA, entidad, causa, consecuencias y recuperación).
  Conservar A6, D18, T01–T56 y no regresión F1-B/F1-C.

Estas condiciones no autorizan iniciar F2-B.1 ni sustituyen D11–D125.
[Cierre y expediente](PHASE_F2A1_CLOSURE_1.1.0.md).
