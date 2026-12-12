# F1-C · Ratificación de las propuestas de F1-C.0

El 12 de diciembre de 2026 el mantenedor ratificó íntegramente P1–P4,
sin observaciones, como D62–D65. En esa fecha las tolerancias quedaron
provisionales hasta la validación productiva conforme a D60. El expediente
F1-C.0 de Dropbox conserva las propuestas originales y sus alternativas.
[Decisiones vigentes](DECISIONS_1.1.0.md) · [Contrato](F1C_OLS_CONTRACT_1.1.0.md)

| Propuesta histórica | Decisión ratificada | Aplicación |
|---|---|---|
| P1 | D62 · QR con pivoteo y criterio explícito de rango efectivo | F1-C.1 aplica DGEQP3 y prefijo relativo estricto. F1-C.3 revisa la tolerancia con SVD normalizada independiente y evidencia de sensibilidad. |
| P2 | D63 · Estimabilidad relativa y evaluación mediante proyección ortogonal | F1-C.2 usa el espacio fila efectivo de F1-C.1 y conserva la distancia relativa. |
| P3 | D64 · Diferenciación de ajuste perfecto y prácticamente perfecto | F1-C.1 registra cero residual y error relativo hacia atrás, sin truncar los resultados. |
| P4 | D65 · Anidamiento efectivo y comparación estable entre bloques | F1-C.2 comprueba la inclusión de espacios efectivos y el incremento estable. La inferencia queda en F3. |

En C11, el diseño con perturbación `1e-9` tiene rango algebraico 3 y rango efectivo esperado 2. C12 y C29 son cambios de unidades del mismo diseño y conservan rango y espacio. C30 es rango completo de filas y columnas, con inferencia residual ausente. El caso de QR/SVD discordantes de la matriz documenta un cambio de espacio efectivo entre métodos aun usando el mismo τ. C24 representa un cambio de coordenadas invertible con coeficientes distintos y estimandos transportados.

El contraste con `jmv::linReg` y la aceptación manual corresponden a las
fases de funcionalidad equivalente.

## Alcance de la ratificación final

Las propuestas P1–P4 de F1-C.4 tienen numeración propia y dieron lugar a
[D66–D75](DECISIONS_1.1.0.md#ratificación-de-la-auditoría-f1-c4). El
mantenedor ratificó el candidato 5h y los PASS de 5h-RV y 5i, aceptó
INFO-01 de 5i y autorizó [F1-C.6](PHASE_F1C_CLOSURE_1.1.0.md).
El cierre técnico conserva los criterios ensayados. La consolidación Git
y las decisiones de precisión inferencial requieren aprobación posterior.
