# Especificación funcional de saRa 1.1.0

Alcance aprobado el 11 de diciembre de 2026 para un análisis independiente de regresión lineal en jamovi. Las convenciones de detalle y su estado constan en [Decisiones](DECISIONS_1.1.0.md). La implementación debe preservar los análisis y documentos OMV de 1.0.1.

## C1. Muestra analítica

Aplicar los filtros activos y eliminación listwise a la respuesta y a la unión de predictores efectivos de todos los bloques. Usar las mismas filas para todos los ajustes y documentar las exclusiones por datos perdidos y no finitos. Conservar la identidad original de cada fila y admitir un identificador adicional como etiqueta. Una etiqueta ausente o duplicada carece de efecto sobre la selección. DW y ACF admiten ordenación opcional, con desempate por orden original. La regresión ponderada queda diferida.

## C2. Constructor de modelos

Admitir OLS simple y múltiple con covariables cuantitativas y factores. Tratar los ordinales como categóricos por defecto. Incluir intercepto por defecto con opción de retirarlo. Usar contrastes de tratamiento y permitir elegir la categoría de referencia.

Construir bloques acumulativos con efectos principales e interacciones de orden superior, y jerarquía activa por defecto. Mostrar los términos incorporados y la fórmula descriptiva de cada bloque. Admitir polinomios ordinarios y ortogonales, splines naturales y B-splines con grados, df, nudos interiores y fronteras configurables según la base. Cada transformación tiene identidad propia. Por ejemplo, añadir X, X² y X³ en bloques sucesivos y usar interacciones de cualquiera de esos términos con un factor. Una covariable puede tener varias transformaciones simultáneas. Verificar el anidamiento efectivo de los espacios de diseño antes del contraste entre bloques. La selección stepwise queda fuera del alcance.

El constructor admite varios predictores y bases con parametrización preservada
para predicción. Por defecto añade al bloque actual las dependencias de
marginalidad, las identifica en el resultado y refleja su contribución en las
comparaciones de bloques. Reordenar un bloque es una sola acción. La eliminación
controla las dependencias y el modo avanzado admite restricciones deliberadas
con advertencias. X³ × Z incorpora X, X², X³, Z, XZ, X²Z y X³Z. Dos bases de
grados a y b generan a×b productos además de los efectos principales. Las
bases multidimensionales se tratan como términos completos cuando corresponda.
F2-A0 fija la experiencia de uso y requiere aceptación previa al constructor.

## C3. Ajuste e inferencia

Presentar N, R, R², R² ajustado, RMSE residual, F global, AIC y BIC. Distinguir R² centrado con intercepto y no centrado sin él. Presentar estimación, SE, t, p e IC de coeficientes, con confianza configurable del 95 % por defecto. Incluir ΔR², F parcial, R² parcial y semiparcial y contrastes conjuntos de términos. Tratar explícitamente rango efectivo, estimabilidad, alias, diseños singulares, ajuste perfecto y muestra insuficiente.

Distinguir contrastes de coeficientes, términos, predictores y bloques.

La estandarización inicial se limita a pendientes cuantitativas lineales de interpretación inequívoca en modelos con intercepto y sin interacciones que involucren esa covariable.

## C4. Diagnósticos

Incluir RESET, Shapiro–Wilk, Lilliefors, Anderson–Darling, Breusch–Pagan, Koenker, Goldfeld–Quandt, Harrison–McCabe, Durbin–Watson, ACF, VIF, GVIF, GVIF ajustado y tolerancia. Documentar hipótesis, supuestos, límites e interpretación de cada contraste.

Breusch–Pagan y Koenker son los procedimientos generales de referencia de homoscedasticidad. Goldfeld–Quandt y Harrison–McCabe son opciones adicionales. Proponer orden por ajustados, por orden original o por predictor seleccionado y un corte configurable, inicialmente 50 %. Para Goldfeld–Quandt, separar omisión central y alternativa del contraste. Para Harrison–McCabe, prever 5.000 simulaciones configurables y semilla reproducible. Conservar inicialmente la definición histórica. F4 evaluará la calibración condicional al diseño como variante con especificación, justificación, identificación y validación propias.

## C5. Durbin–Watson y simulaciones

Remuestrear residuos centrados y reajustar sobre la misma matriz de diseño. Evaluar conjuntamente todos los retardos de cada réplica. Usar 5.000 réplicas configurables y semilla inicial 123456 configurable. Proponer cinco retardos iniciales y hasta diez cuando resulte admisible. Usar contraste bilateral con corrección de recuento +1 y Holm opcional. Preservar el RNG e informar pares, retardos efectivos y réplicas válidas. Advertir sobre ordenación, huecos y exclusiones. La aceptación exige referencias explícitas y simulaciones.

## C6. Influencia

Incluir residuos ordinarios, estandarizados y studentizados, leverage, Cook, DFFITS y DFBETAS. Ofrecer tabla completa, destacados y casos que superen umbrales, con identidad original estable y umbrales editables. Guías iniciales, con rango efectivo r, de |residuo| > 2, leverage > 2r/n y > 3r/n, Cook > 4/n, |DFFITS| > 2√(r/n) y |DFBETAS| > 2/√n.

El gráfico de influencia usa leverage en X, residuo studentizado externo en Y y área proporcional a Cook. Incluir residuos frente a ajustados, Q–Q, escala-localización y ACF. La selección de casos es diagnóstica y nunca causa eliminación automática. Calcular DFBETAS bajo demanda y evitar materializar por defecto la tabla completa caso × coeficiente.

## C7. Dependencias

Priorizar stats, splines y dependencias de 1.0.1. car, lmtest y sandwich empiezan como referencias de validación. Incorporarlos en ejecución requiere justificación metodológica, técnica y de mantenimiento y aprobación expresa. plyr y latex2exp quedan fuera. Usar exclusivamente APIs públicas de jamovi.

## C8. Funcionalidades complementarias

Inferencia clásica por defecto. Ofrecer errores estándar HC0–HC4, con HC3 preseleccionado al activar el modo robusto, y contrastes conjuntos robustos. Identificar las referencias t y F robustas como aproximaciones. Producir efectos ajustados, interacciones y curvas polinómicas y spline. Guardar predicciones, residuos e indicadores compatibles mediante APIs públicas y ofrecer traducción completa EN/ES/CA.

La interfaz sigue los flujos familiares de regresión lineal de jamovi,
con presentación sencilla por defecto y opciones avanzadas desplegables.
Tablas, gráficos, notas y formatos son nativos y se traducen con la interfaz
en EN/ES/CA. La equivalencia funcional con `jmv::linReg` exige comparación
numérica en configuraciones equivalentes.

## C9. Predicciones

Distinguir la estimación de la media condicional y su IC de la predicción de una respuesta individual y su intervalo de predicción. Ofrecer estimación puntual, IC clásico y HC0–HC4 de la media e intervalo individual clásico, con nivel configurable del 95 % por defecto. Identificar el intervalo individual como clásico incluso si se muestra junto a un IC HC.

Elegir el bloque y predecir para filas existentes, filas activas con respuesta ausente y predictores disponibles, casos nuevos introducidos por el usuario y rejillas. Admitir factores, interacciones, polinomios y splines mediante la parametrización exacta del bloque ajustado. Tratar por fila niveles nuevos, extrapolación y predicciones no estimables. Mostrar tabla con estimación y ambos pares de límites y gráficos con cualquiera de los intervalos o ambos. Guardar predicción y límites en filas existentes mediante Output cuando la API lo permita.

Los efectos iniciales son perfiles condicionales. Fijar otras covariables a sus medias de la muestra analítica y otros factores a sus referencias, con edición explícita de esos valores. Validar ambos intervalos clásicos frente a predict.lm y los IC robustos de la media con referencias independientes.
