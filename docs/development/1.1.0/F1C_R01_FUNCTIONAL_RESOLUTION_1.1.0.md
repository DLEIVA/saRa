# saRa 1.1.0 — F1-C-R01

Fecha: 2026-12-16.

## 1. Objeto

Correccion de la propagacion excesiva de la
indisponibilidad numerica de coeficientes individuales
a funciones estimables.

Incidencia detectada durante F2-D.4.

La estimabilidad geometrica de una consulta y la
disponibilidad numerica de su valor son propiedades
distintas. La precision relativa insuficiente de un
coeficiente individual no implica necesariamente
precision insuficiente de toda funcion estimable
que lo incluya.

## 2. Adenda normativa al contrato F1-C

Se mantiene el contrato original de F1-C salvo la
interpretacion del bloqueo de consultas que utilizan
coeficientes individualmente no resueltos.

Se admite evaluar la funcion completa mediante las
representaciones internas y las cotas de error
propagadas cuando concurran todas las condiciones
de la nueva ruta conservadora de .saraOlsPoint():

- Espacio fila completo y ajuste QR.
- Ausencia de las perdidas registradas de
  normalizacion, respuesta, transformacion y solve.
- Ausencia de coordenadas afectadas.
- Ausencia de fallos aritmeticos.
- Cotas positivas y finitas para los coeficientes
  requeridos que no sean ceros certificados.
- Magnitud central no nula y dentro del intervalo
  conservador de exponentes implementado.
- Cota de error propagado positiva y finita.

Se conserva el criterio de resolucion existente.
No se modifica el margen numerico de aceptacion.

La recuperacion funcional no autoriza modificar
la clasificacion de coeficientes individuales,
sustituir coeficientes no disponibles por cero,
certificar ceros inciertos ni relajar el criterio
de estimabilidad.

Fuera de la nueva ruta se mantiene el comportamiento
anterior. En particular, no se amplian las
garantias a ajustes deficientes de rango ni a
magnitudes proximas a las fronteras de binary64.

## 3. Alcance de la implementacion

Unica fuente del motor modificada:

R/regression-estimability.R

Sin cambios en:

- regression-design.R
- regression-ols.R
- regression-compare.R

El ajuste OLS, el rango, la geometria de estimabilidad
y las comparaciones de modelos permanecen intactos.

SHA256 original de regression-estimability.R:

14752f6794378376e408b4723cf27051ed16aac941c77d31715b7a0cd7941b1d

SHA256 corregido:

27706e4283cdd26190863a44bba88872b5d479684aa1dc21ddc31505031f9dab

## 4. Validacion focal

- Siete predicciones anteriormente no disponibles
  recuperadas en el experimento aislado.
- 46/46 aserciones independientes R01.
- 1682/1682 aserciones F2-C/D.
- 10615/10615 aserciones permanentes integradas.
- 633 grupos y 47 archivos.
- Cero fallos, errores, warnings y skips.
- Cuatro aserciones inicialmente fallidas de D.4
  superadas sin modificar sus expectativas.

Se conservan las protecciones de coeficientes
inciertos, tiny46, cancelacion, amplificacion,
normalizacion, cotas ausentes y fronteras.

## 5. Revalidacion historica exhaustiva

Arnes original F1-C.5h-RV del 12 de diciembre de 2026.

Dos corridas nuevas del candidato de referencia y
dos del candidato R01. Ejecutor original intacto.
Sin reutilizacion de checkpoints.

Ambos candidatos:

- 43/43 etapas PASS.
- 2139/2142 aserciones literales.
- 2142/2142 aserciones ratificadas.
- Tres adjudicaciones historicas conservadas.
- Ninguna adjudicacion nueva.
- 6427/6427 aserciones permanentes F1-C.
- 1362/1362 verificaciones D71.
- 226/226 recintos.
- 991/991 posiciones de auditoria.
- 40/40 recuperaciones anteriores.
- 149/149 referencias adicionales B.
- Campanas adversariales 5g y 5h superadas.
- 162/162 archivos deterministicos identicos
  entre las dos corridas de cada candidato.

El expediente original permanece intacto.
No se alteraron las expectativas estadisticas.

Los recuentos anteriores contienen solapamientos.

## 6. Limitaciones

La nueva ruta se limita a la resolucion funcional
con las condiciones conservadoras indicadas.

La evidencia corresponde al entorno Linux validado.
No constituye una prueba matematica universal de
todas las cotas ni una nueva aceptacion multiplataforma.

No se habilita ninguna ejecucion nativa de jamovi,
ajuste productivo ni escritura de Output.

La aceptacion integral F2 y las obligaciones
posteriores de inferencia permanecen independientes.

## 7. Veredicto

PASS tecnico local de F1-C-R01.

Correccion independiente de F2-D, aceptada
mediante validacion focal, integrada e historica
exhaustiva F1-C.5h-RV.

Pendiente de revision independiente posterior
en el contexto de la auditoria general.


## 8. Evidencias externas

- Validacion integrada: `/home/david/Software/saRa-experiments/F1-C-R01/run-20261216-160426`
- Revalidacion historica: `/home/david/Software/saRa-experiments/F1-C-R01/historical-RV-20261216-161415`
