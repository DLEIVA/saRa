# Transferencia técnica F2 a F3

Fecha: 17 de diciembre de 2026.

Base productiva examinada:

`0f8ab5caaa91aafd85da5cbc50e037a3c85d8bd1`

Estado: traspaso documental aceptado con el cierre de F2.
El inicio de F3 requiere autorización propia.

## Objetivo de F3

Desarrollar la capa de inferencia del modelo lineal:

- Ajuste y comparaciones entre modelos.
- Inferencia clásica.
- Estimación robusta de covarianzas HC0-HC4.
- Contrastes y elegibilidad inferencial.
- Metadatos de precisión y disponibilidad.

El alcance definitivo se fijará en F3.0 a partir
de los contratos previamente ratificados.

## Garantías heredadas

F3 debe consumir las matrices por bloque y la
muestra común establecida por F2.

No debe reconstruir independientemente las bases,
reordenar filas, modificar identificadores ni
alterar la muestra analítica.

Conservar:

1. Identidad original de filas.
2. Identidad y orden de columnas.
3. Rango efectivo del núcleo F1-C.
4. Estimabilidad separada de disponibilidad.
5. Resolución numérica por componente.
6. Estados explícitos de pérdidas numéricas.
7. Comparaciones geométricas D65.
8. Bloqueo inferencial de anidamientos aproximados.
9. Certificados y procedencia de R01/R02/R03.
10. Protecciones presupuestarias D125.

## Requisitos para el diseño F3.0

- Revisar D62-D75 y sus adendas ratificadas.
- Especificar eta_F3 y criterios de precisión
  adecuados para inferencia.
- Definir dominio de validez de cada magnitud.
- Diferenciar coeficientes no identificables,
  contrastes no estimables y valores no resueltos.
- Definir el tratamiento de df residuales nulos.
- Estudiar casos de RSS o sigma2 no disponibles.
- Verificar las condiciones de inferencia HC0-HC4,
  incluidas observaciones de leverage extremo.
- Diseñar comparaciones con referencias independientes.
- Mantener la compatibilidad con los consumidores
  previstos en F4, F5 y F6.

Estas tareas son propuestas de preparación.
No fijan fórmulas, tolerancias ni decisiones
metodológicas nuevas sin ratificación.

## No regresión

La línea base de referencia conserva:

- 52 archivos de pruebas permanentes.
- 722 casos.
- 12452 aserciones PASS.
- 56 escenarios contractuales PASS-R.

Toda modificación productiva de F3 deberá acreditar
la conservación de las garantías heredadas y
justificar expresamente cualquier cambio de contrato.

## Transferencias específicas

### F3

Inferencia, comparaciones, márgenes y contrastes.

### F4

Diagnósticos y simulaciones conforme al diseño
metodológico ratificado.

### F5

Influencia, gráficos, predicción y efectos ajustados.

OBS-01: estudiar la recuperación certificada de
perfiles analíticos cuando el valor ajustado está
disponible pero la evaluación funcional no lo está.

### F6/F8

Integración y aceptación nativa, A6, D18,
T38/T39/T45/T54, D117, identidad, confirmación,
Output, avisos y traducciones EN/ES/CA.

Mantener las incidencias A-02, D-01, D-02,
D-04, E-01, E-02, C-I01 y C-I02 en el
alcance todavía no cualificado.

D125 requiere cualificación adicional de límites,
memoria, configuraciones deficientes con R02 activo
y entornos nativos y multiplataforma.

### F7/F9

Compatibilidad, mantenimiento, auditoría final,
versionado y publicación previa autorización.

## Exclusiones

El cierre de F2 no autoriza por sí mismo:

- Implementación inmediata de F3.
- Activación de análisis de regresión en jamovi.
- Publicación en GitHub o en la biblioteca jamovi.
- Cambio de versión en DESCRIPTION.
- Modificaciones de las ramas de mantenimiento.
