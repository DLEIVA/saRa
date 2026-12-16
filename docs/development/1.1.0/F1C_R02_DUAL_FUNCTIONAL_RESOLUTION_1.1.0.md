# saRa 1.1.0 — F1-C-R02

Fecha: 2026-12-17.

## 1. Objeto y origen

R02 introduce una ruta subsidiaria de resolucion
numerica de funciones lineales estimables en modelos
QR deficientes de rango.

La incidencia se detecto en F2-E.3-C.1, escenario T19,
con una interaccion entre una base spline natural
y un factor categorico.

En el conjunto C0, el modelo de 36 observaciones
y 15 columnas presenta rango retenido 13.
El ajuste original era satisfactorio, pero las 36
predicciones observadas permanecian indisponibles
por precision insuficiente del funcional.

La resolucion funcional R01 se restringia a modelos
de espacio fila completo. R02 complementa R01 sin
modificar sus condiciones de aceptacion.

## 2. Adenda normativa al contrato F1-C

Se mantiene el contrato F1-C y la adenda R01 salvo
la ampliacion explicita descrita en este documento.

Una consulta previamente clasificada como estimable
por el motor puede recuperar su valor numerico
mediante R02 cuando:

- El ajuste original es valido.
- El espacio fila tiene representacion de base QR.
- Existe deficiencia de rango positiva.
- El procedimiento ordinario devuelve exactamente
  precision_insufficient.
- La consulta no utiliza coordenadas afectadas
  ni coordenadas excluidas.
- Los coeficientes del ajuste retenido presentan
  disponibilidad numerica satisfactoria.
- No concurren las perdidas aritmeticas excluidas.
- El contexto R02 es valido y corresponde al ajuste.
- Las reservas de recursos permiten su construccion
  y evaluacion.
- El valor recuperado satisface el criterio de
  resolucion numerica original.

R02 no modifica:

- La seleccion del rango.
- El orden de pivotes.
- Las decisiones de estimabilidad.
- Los coeficientes individuales del ajuste.
- Los valores ajustados y residuos originales.
- La geometria ni las comparaciones de modelos.
- Los estados numericos ordinarios satisfactorios.
- Los estados de indisponibilidad distintos de
  precision_insufficient.
- La certificacion de ceros.
- Las autorizaciones de ajuste y escritura de Output.

La ausencia de un contexto R02 valido conserva
el comportamiento ordinario.

## 3. Objetivo matematico

Se utilizan las siguientes convenciones:

X: matriz original n por p.

D: matriz diagonal de escalas positivas almacenadas
por el ajuste, producto de los factores max_abs y l2.

Z0 = X D^(-1): diseno normalizado exacto respecto
a esos factores almacenados.

J: indices ordenados de las columnas retenidas.

A0 = Z0[:,J]: diseno retenido n por r.

l: consulta en las coordenadas originales.

q0 = D^(-1) l: consulta normalizada exacta.

y: respuesta original almacenada.

Las variables Z y q del codigo representan
aproximaciones calculadas de Z0 y q0.

El objetivo es el funcional q0' beta*, condicionado
a la seleccion de rango retenida por el ajuste.

Sea gamma0 = A0^+ y.

Sea g el vector p-dimensional que incorpora gamma0
en las posiciones J y ceros en las restantes.

Sea M = A0' Z0 y P_M la proyeccion ortogonal
sobre el espacio fila de M.

Se define beta* = P_M g.

Si la deficiencia de rango es exacta y A0 representa
el espacio columna completo de Z0, esta construccion
coincide con la solucion de norma minima en las
coordenadas normalizadas.

En casos de rango numerico, el objetivo sigue
condicionado a la geometria retenida. R02 no
certifica independientemente la seleccion de rango
ni la pseudoinversa del diseno sin truncamiento.

## 4. Certificacion a posteriori de la inversa izquierda

Se reutilizan los factores Q y R del ajuste original,
en su orden retenido.

W = backsolve(R, t(Q))

W se considera una matriz calculada de numeros
representables. No se presupone que sea una inversa
exacta ni se requiere una cota hacia delante de cada
entrada de W.

Se construye una cota componente a componente de

    abs(I - W A0)

incluyendo:

- Residuo calculado I - W A.
- Redondeo del producto W A.
- Incertidumbre de normalizacion de A.
- Redondeo de la resta.

La norma de Frobenius de esta envolvente produce
una cota rho para la norma espectral del residuo.

Se requiere 0 <= rho <= 0.5.

Por el lema de Banach y la serie de Neumann,
W A0 es invertible y

    B = (W A0)^(-1) W

es una inversa izquierda de A0.

Se tiene

    ||A0^+||_2 <= ||B||_2
                <= ||W||_2 / (1-rho)
                <= ||W||_F / (1-rho).

En consecuencia,

    ||gamma0||_2 <= G,

donde

    G = ||W||_F ||y||_2 / (1-rho).

Como P_M es una proyeccion ortogonal,

    ||beta*||_2 <= ||g||_2
                 = ||gamma0||_2 <= G.

El codigo construye gamma_bound como una envolvente
superior de G, utilizando normas infladas y una
cota inferior positiva del denominador.

## 5. Representacion dual

Se calculan

    v = forwardsolve(t(R), q[J])
    t = backsolve(R, v)
    w = Q v.

Los vectores calculados v, t y w se consideran
vectores de numeros representables.

Se define matematicamente

    w* = A0 t.

No es necesario asumir que las sustituciones
triangulares hayan producido soluciones exactas.

La discrepancia entre w y w* se evalua
a posteriori.

Puesto que w* pertenece al espacio columna de A0,

    w*' y = w*' A0 gamma0
          = (Z0' w*)' g.

Ademas, Z0' w* pertenece al espacio fila de M.

Por tanto,

    w*' y = (Z0' w*)' beta*.

Sea

    d = q0 - Z0' w*.

Entonces

    abs(q0' beta* - w*' y)
      <= ||d||_2 ||beta*||_2
      <= ||d||_2 G.

Esta desigualdad justifica evaluar el funcional
sin reconstruir previamente cada coeficiente
individual con precision suficiente.

## 6. Cota de error del funcional

Sea fhat = fl(w' y).

Por la desigualdad triangular,

    abs(fhat - q0' beta*)
      <= ||d||_2 G
       + sum_i abs(w_i - w*_i) abs(y_i)
       + E_dot.

Se construye una envolvente componente a componente
weight_error de abs(w - A0 t) a partir de:

- abs(w - fl(A t)).
- Error del producto A t.
- Incertidumbre de normalizacion de A.
- Error de la resta.

Se construye una envolvente relation_error de

    abs(q0 - Z0' w*)

a partir de:

- abs(q - fl(Z' w)).
- Incertidumbre de normalizacion de q.
- Error del producto Z' w.
- Incertidumbre de normalizacion de Z.
- Propagacion de weight_error mediante
  una envolvente de abs(Z0).
- Error de la resta.

Por ultimo:

    representation_bound >= ||d||_2 G

    weight_value_bound >=
        sum_i abs(w_i - w*_i) abs(y_i)

    dot_bound >= abs(fl(w' y) - w' y).

La suma no negativa inflada de estos tres terminos
produce E.

La derivacion algebraica es exacta, condicionada
a que las envolventes numericas sean validas.

## 7. Modelo aritmetico y guardas

La realizacion de las envolventes se fundamenta
en el modelo usual de redondeo al mas cercano,
aritmetica binary64 y operaciones que satisfacen
las correspondientes cotas de error.

u = 2^(-53).

gamma_k = k*u / (1-k*u).

Se rechaza el calculo de gamma_k si k*u >= 0.01.

Para los operandos no nulos sometidos a Safe:

    2^(-400) <= abs(x) <= 2^400.

El producto exacto de dos operandos de este dominio
se encuentra entre 2^(-800) y 2^800 en magnitud.

Las dos etapas de normalizacion de Z y q se
comprueban separadamente y se excluye cualquier
perdida no nula a cero.

Bajo el modelo de redondeo, la normalizacion de dos
divisiones normales queda cubierta por la envolvente
inflada de 8*u*abs(valor calculado).

Los productos matriciales y escalares utilizan
cotas gamma_(2*k+8), donde k es la longitud del
producto, junto con envolventes de los productos
de los valores absolutos.

Los auxiliares para operaciones no negativas
inflan sus resultados mediante

    U_k(x) = (x + 2^(-900))
             * (1 + 2*gamma_(k+4)).

Las sumas, productos y normas emplean indices k
adaptados al numero de operaciones previsto.

El margen multiplicativo protege frente al
redondeo de las propias envolventes, condicionado
a que la secuencia efectiva de operaciones quede
cubierta por el modelo de error empleado.

El termino absoluto 2^(-900) aporta un margen
adicional para contribuciones extremadamente
pequenas. No sustituye una certificacion general
de aritmetica subnormal o de cualquier posible
algoritmo de acumulacion.

La norma se calcula mediante escalado por la
magnitud maxima, evitando productos cuadrados
directos de magnitudes extremas.

Para rho <= 0.5 se utiliza la cota inferior

    d_minus =
      max(0, ((1-rho)-8*u)*(1-8*u)).

La separacion del denominador respecto a cero
y el margen aritmetico protegen la division bajo
las hipotesis de calculo establecidas.

Cualquier cota no finita o no positiva que impida
una certificacion conservadora provoca el rechazo
de la recuperacion.

La funcion ArithmeticSupported comprueba
condiciones necesarias de binary64, redondeo
y soporte de subnormales.

Estas comprobaciones no certifican el comportamiento
de una biblioteca BLAS concreta ni sustituyen la
cualificacion de plataformas.

Las envolventes se han contrastado experimentalmente
con aritmetica racional exacta. La evidencia no
constituye una demostracion universal de todas
las implementaciones de las operaciones numericas.

## 8. Criterio de resolucion

Se conserva el margen de seguridad 16.

Se requiere una envolvente superior de

    16 E / abs(fhat)

estrictamente inferior a 1.

Se excluyen valores nulos, no finitos y valores
fuera del intervalo abierto de magnitudes

    (2^(-400), 2^400).

Si la cota E es valida, el valor exacto objetivo
tiene el mismo signo que el calculado.

Ademas,

    abs(fhat - f) / abs(f) < 1/15.

Esta es una consecuencia maxima condicionada
del criterio de resolucion, no una descripcion
del error observado habitual.

R02 no certifica ceros y no modifica las
clasificaciones de los coeficientes individuales.

## 9. Dominio de aplicacion

Se requiere:

- Ajuste QR valido con espacio fila de tipo basis.
- 1 <= r < p.
- r <= n.
- n <= 10000.
- p <= 256.
- Disponibilidad de los gamma retenidos.
- Ausencia de perdidas registradas de normalizacion,
  respuesta, transformacion y solve.
- Ausencia de errores triangulares.
- Ausencia de perdidas geometricas o bloqueos
  de consultas por normalizacion.
- Respuesta no identicamente nula.
- Operandos y normalizaciones dentro del dominio
  conservador establecido.
- Certificado de inversa izquierda satisfactorio.
- Contexto integro y presupuesto suficiente.
- Criterio de resolucion satisfactorio.

Fuera de este dominio se conserva la evaluacion
ordinaria.

## 10. Integridad y recursos

El contexto numerico utiliza la version
R02-context-3.

La vinculacion serializada utiliza R02-bound-2.

Se conservan los bytes de referencia del contexto
y se contrasta la identidad del ajuste de origen,
incluyendo geometria, respuesta, escalas, pivotes,
identificadores y componentes numericos.

La igualdad de los bytes y la identidad interna
permiten detectar modificaciones accidentales
y contextos obsoletos.

No constituyen autenticacion criptografica ni
proteccion frente a modificaciones coordinadas
de todos los componentes de un objeto R.

El presupuesto adicional se limita a 32 MiB,
con reservas provisionales de matrices, vectores,
metadatos y serializacion.

Las reservas no equivalen a una medicion del
consumo maximo real de memoria del proceso.

El constructor activa R02 por defecto.

El motor OLS de bajo nivel mantiene presupuesto
R02 predeterminado igual a cero.

El pipeline integrado conserva la posibilidad
de desactivar explicitamente R02.

Cuando un pipeline con R02 devuelve resource_limit,
se descarta el resultado y se realiza un unico
reintento ordinario con los mismos argumentos.

No se reutilizan resultados parciales ni se
modifican las autorizaciones.

El reintento no constituye una garantia frente
a la terminacion del proceso por el sistema
operativo debido a agotamiento real de memoria.

## 11. Alcance de las modificaciones

Fuentes productivas:

- R/regression-functional-dual.R
- R/regression-ols.R
- R/regression-estimability.R
- R/regression-builder-prediction-context.R
- R/regression-builder-prediction-evaluate.R
- R/regression-builder-prediction-pipeline.R

Pruebas permanentes nuevas:

- tests/testthat/test-regression-functional-dual.R

No se modifican las expectativas de las pruebas
permanentes anteriores ni de los criterios
estadisticos historicos.

No se modifican los contratos de inferencia,
comparaciones, ejecucion nativa o Output.

## 12. Validacion tecnica

Resultados de la campana numerica:

- 56723 productos y 500 sumas contrastados
  con referencias racionales exactas.
- 30 disenos y 1260 consultas en la campana
  diferencial de integracion.
- 106 recuperaciones verificadas racionalmente.
- 1154 consultas restantes conservadas.
- 6780/6780 controles diferenciales superados.
- Cero recuperaciones no estimables admitidas
  en la campana examinada.

T19:

- C0: rango 13 de 15 columnas.
- 36/36 predicciones observadas recuperadas.
- 59 consultas funcionales recuperadas en
  la campana focal ampliada.
- Conservacion de los valores ordinarios A0.
- 509/509 controles contractuales T15-T20.

Integridad y presupuesto:

- 20/20 controles de vinculacion reforzada.
- 88/88 controles presupuestarios monobloque.
- 76 presupuestos adicionales examinados.
- 158/158 controles multibloque y reintento.
- 72/72 predicciones recuperadas en el
  escenario acumulativo de dos bloques.
- Cinco escenarios controlados de reintento.
- Ninguna regresion presupuestaria observada.
- Ningun rescate efectivo real observado en
  las exploraciones presupuestarias.

Pruebas permanentes:

- 169/169 aserciones nuevas R02, nueve grupos.
- 11217/11217 aserciones de regresion.
- 699 grupos y 48 archivos de regresion.
- 14977/14980 aserciones globales superadas.
- 918 grupos y 93 archivos globales.
- Tres skips conocidos de jmvcore 28.3.
- Cero fallos, errores y warnings.
- Dos ejecuciones independientes con registros
  deterministas identicos.
- 12/12 controles de activacion predeterminada.

Los recuentos contienen solapamientos y no deben
sumarse como pruebas estadisticamente independientes.

## 13. No regresion historica

Validadores F2 sobre el candidato completo:

- Historicas: 6427/6427.
- Nucleo: 202/202.
- Arquitectura: 1604/1604.
- Cero fallos, errores, warnings o skips.

Campana F1-C.5h-RV:

- 43/43 etapas PASS.
- Dos corridas nuevas sin checkpoints reutilizados.
- 2139/2142 aserciones literales.
- 2142/2142 aserciones ratificadas.
- Tres adjudicaciones estadisticas historicas
  conservadas, ninguna nueva.
- 6427/6427 aserciones permanentes historicas.
- 1362/1362 verificaciones D71.
- 226/226 recintos.
- 991/991 posiciones de auditoria.
- 40/40 recuperaciones anteriores.
- 149/149 referencias adicionales B.
- Campanas adversariales 5g y 5h superadas.
- 162/162 archivos identicos entre corridas.
- 314/324 comparaciones R01/R02 identicas.
- Diez logs negativos adicionales equivalentes
  tras normalizar exclusivamente rutas.
- 324/324 comparaciones equivalentes.

La campana historica F1-C incorpora las tres
fuentes del motor R02 al paquete historico R01.
Conserva las pruebas y referencias anteriores.

Solo se actualizan las identidades de fuentes
y el numero de archivos esperado por el ejecutor.

Esta campana comprueba principalmente el
comportamiento ordinario del motor.

La cualificacion de la nueva ruta activa procede
de las campanas especificas de R02 y de la
integracion sobre el constructor completo.

## 14. Entorno cualificado

Ubuntu 22.04.5 LTS, x86_64.
R 4.6.2.
BLAS y LAPACK 3.10.0.
jmvcore 28.3.
testthat 3.3.2.

ArithmeticSupported: TRUE.

La aceptacion es tecnica y local, bajo las
hipotesis aritmeticas documentadas.

## 15. Limitaciones y obligaciones posteriores

No se establece una certificacion independiente
de la seleccion del rango matematico exacto.

No se establece una certificacion universal
de las cotas para cualquier BLAS, compilador
o plataforma.

La cualificacion Windows y jamovi nativo
permanece pendiente.

La medicion efectiva de memoria maxima
permanece pendiente.

La vinculacion interna no protege frente
a modificaciones coordinadas de objetos R.

El reintento global se ha probado mediante
escenarios controlados; no se ha observado
un rescate efectivo real en la exploracion.

La prueba permanente focal presupone la
reproduccion de la indisponibilidad ordinaria
T19 en el entorno cualificado. Su portabilidad
debe comprobarse.

No se habilita ajuste nativo ni Output.

La aceptacion integral F2-E, su revision
independiente F2-F y las fases de inferencia
continuan siendo obligaciones separadas.

## 16. Veredicto

PASS tecnico local condicionado de R02
en el dominio y entorno documentados.

Derivacion algebraica justificada.

Realizacion aritmetica condicionada al modelo
de error indicado y cualificada experimentalmente.

No regresion permanente, diferencial,
contractual e historica superada.

Pendiente de revision independiente posterior
en el contexto de la auditoria general.


## 17. Evidencias externas

Directorio base local:
`~/Software/saRa-experiments/F1-C-R02/`

| Evidencia | Expediente | SHA256 del manifiesto |
|---|---|---|
| Diagnostico T19 | `R02-1-20261216-231725` | `75bf5d4256872942c17339ddf357ef9334433930747b731561ca4db17ce2ef91` |
| Oracle racional | `R02-4B2B-20261216-234139` | `7fe837117ec8ee5daf2f4f2f8d11575554691422e533766d488c53cfeca0cab3` |
| Vinculacion | `R02-4B2C-20261216-234359` | `80b0c8c3ec5d5200d9bf9d5c2b54001b6393eec18991547ef996fd6221306d03` |
| Integridad reforzada | `R02-4B3B2-20261216-235250` | `cc70c1d503a278163425ae40b261c071ea918c6d12bb3b1e22e6134b7cab3527` |
| Reaceptacion contractual | `R02-4B3C3-20261217-000300` | `0e493f42d1c59f108e36a1e784c77e4cb83aa6a6e3962208a83bef237cec378a` |
| Aritmetica positiva | `R02-4C1-20261216-235649` | `6c9c3df011821ff3d41fe2677c5c30dc5996d32ce04cab27433f8463568f37b3` |
| Cotas reforzadas | `R02-4C2-20261216-235754` | `750a2854a52ac03410eabb6c172d55a580f414227daf411fdec3143f5b021ceb` |
| Pruebas permanentes | `R02-4D3-20261217-001411` | `ae93b9c12a8503e0d0514854d1f60622a6ac9398a7d87fe5bc7b27235b16c71c` |
| Guardas aritmeticas finales | `R02-4E2-20261217-001709` | `a3c9fbf33af44168393469ac10b96483de562e514e4eb10fce6f03a4c7927067` |
| Proteccion presupuestaria | `R02-4E3-20261217-001956` | `b08865d4234bbf1ccb693dda5c1de1dcfee89f34ba1a9902ed912583cb3a852a` |
| Fronteras presupuestarias | `R02-4E4-R3-20261217-002450` | `b08b60c57f6a3f8fb771e477c36c9527fa1a47900a24a68c8fa6e4a6a8b4671e` |
| Multibloque y reintento | `R02-4E5-20261217-002707` | `d911dd91b1226785d7d1adf17626754b2b02a5cc4b8143610031370b88237c9d` |
| Activacion predeterminada | `R02-4F-20261217-002939` | `17b66a7571212885ca1df61783efe0817824104e8bcf6f8d2e27e4d21be5a0d6` |
| Consolidacion | `R02-4G1-20261217-003244` | `539873175e717a6a4af8158535519be768810263306fca80d3804bef49d43a21` |
| No regresion F2 | `R02-4G2B-20261217-003940` | `d181b5287a9ca16f27541d1ff279f5d62ca76b53fea4912429ead561db88641c` |
| No regresion F1-C | `R02-4G2C-20261217-004153` | `e2975fc108cc1c2666702844ecc57208ba2ad5e6931aa9ab62b381d04a8a35af` |
| Adjudicacion historica | `R02-4G2D-20261217-004641` | `a3b101e167c39ec7dd762298a072b39384de70c2bb422705eb4459f03d6713c1` |
| Revision de fuentes | `R02-4H1-20261217-005012` | `9b4574d23889c064ed19074845f8f59c25d5ee227b83e638b9895f9936a55653` |
