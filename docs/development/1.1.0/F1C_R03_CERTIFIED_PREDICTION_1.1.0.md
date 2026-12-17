# F1-C-R03 · Recuperación certificada de predicciones

El mantenedor aprobó la auditoría matemática R03-A y autorizó el alcance
de predicción de R03-B. Base `cec2f88c7aafee5bec99860f26dea34e7a7aefa7`
en `feature/regression`. Esta adenda modifica la admisión del certificado
dual de [R02](F1C_R02_DUAL_FUNCTIONAL_RESOLUTION_1.1.0.md).

## Contrato de admisión

La validación de estructura del ajuste sigue siendo obligatoria.
En cada posición retenida se admite uno de estos estados:

- Disponibilidad ordinaria `ok`, motivo ausente, valor gamma finito y
  resolución coherente (`resolved` o `certified_zero`). El validador
  verifica su concordancia con las partes internas del ajuste.
- Estado, motivo y resolución `precision_insufficient`, con valor gamma
  público ausente (`NA`). La ruta excluye `NaN` y cualquier combinación
  incoherente. Otros estados o motivos de indisponibilidad quedan fuera
  de la recuperación.

La regla se aplica en el predicado compartido de preparación, vinculación
y apertura. La evaluación puntual consume el contexto validado de su
propio ajuste. Los valores gamma de trabajo sirven a la ruta ordinaria
y a la identidad del ajuste. El certificado dual no los materializa
ni los usa como coeficientes certificados.

Sea A0 el diseño de las columnas retenidas, normalizado respecto de los
factores exactos almacenados, y sea y la respuesta original. Una cota
rho de la norma de I − W A0 verifica la propuesta W de inversa izquierda.
La cota de la norma de gamma exacta es
`G ≥ ||W||_F ||y||₂ / (1 − rho)`. La norma de la solución de referencia
proyectada también queda acotada por G. La representación en el espacio
de observaciones, su discrepancia con el funcional y el redondeo del
producto con y producen el radio E de R02. La prueba no requiere la
certificación de las coordenadas gamma. La extensión aprobada se limita
al motivo `precision_insufficient` bajo el resto del dominio de R02.

## Evaluación, identidad y recursos

Se conserva D62 para el rango y D63 para la admisión geométrica. El
certificado evalúa el funcional proyectado sobre el espacio fila de
`A0′ Z0` del contrato R02, condicionado al conjunto retenido. La misma
ruta se aplica en perfiles observados y nuevos. Un valor ordinario
resuelto tiene prioridad. La recuperación exige una consulta estimable
sin coordenadas excluidas o afectadas, con motivo ordinario
`precision_insufficient`, y un contexto autorizado y verificable.

Se conservan los recintos de normalización respecto al diseño original,
el dominio Safe de binary64, `rho ≤ 0.5`, el límite estricto
`16 E / abs(punto) < 1` y las exclusiones de cero y de magnitudes fuera
del dominio. Se aplican las exclusiones previas por pérdidas aritméticas.
Las reservas, la evaluación por fila, el aislamiento de bloques y el
reintento ordinario mantienen el contrato R02.

Se conservan las versiones internas `R02-context-3` y `R02-bound-2`.
El contenido serializado, el estimando, la verificación numérica y los
campos de identidad siguen teniendo la misma interpretación. Un contexto
válido creado bajo R02 puede abrirse en R03 con el ajuste exacto que le
dio origen. Un lector anterior puede declinar abrir un contexto nuevo
de un ajuste con gamma sin resolver por su propia regla de admisión.
Las versiones incompatibles y los contextos con respuesta, columnas,
orden o identificadores distintos conservan la ruta ordinaria.

La autorización se limita a valores de predicción. Los ajustados,
residuos, RSS, sigma², coeficientes, elegibilidad inferencial y permisos
nativos se conservan. Residuo y RSS de T50 siguen abiertos.

## Referencias

- [Contrato OLS y estimabilidad de F1-C](F1C_OLS_CONTRACT_1.1.0.md)
- [Handoff técnico R03-B](../REPORT.md#f1-c-r03-b--predicción-certificada)


## Aceptación independiente de R03-B

**PASS-R/Linux — 17 de diciembre de 2026.**

La aceptación independiente reconstruyó el baseline y el candidato
a partir del commit base y del parche sellado. Se reprodujeron
11.704/11.704 aserciones del candidato, 699/699 grupos históricos
sin cambios y 487/487 aserciones nuevas de R03.

El contraste diferencial de 53 ajustes y 1.996 consultas reprodujo
las 79 recuperaciones naturales de T50, sin recuperaciones inesperadas.
El oráculo racional verificó 81/81 certificados, incluidos dos
controles sintéticos próximos al corte.

Los cuatro artefactos numéricos principales y la traza de recuperación
fueron idénticos a los de la validación técnica.

El cierre se limita a la recuperación predictiva certificada.
R03-C, residuos, RSS, sigma², cualificación nativa y cualificación
en otras plataformas siguen pendientes. T50 permanece abierto.
