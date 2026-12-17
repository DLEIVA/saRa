# F1-C-R03-C.2 · Isolated residual energy and variance certificates

C.2 uses the accepted [C.1 residual certificate](F1C_R03_RESIDUAL_CERTIFICATE_1.1.0.md)
to certify two positive scalars in the same retained observation space.
The baseline is `0942015991f44803beb8d3783102688f6707f303`. The kernel
is internal and has no production caller.

## Estimand and amplitude certificate

The original retained raw columns and their exact normalization have the
same column space. For its orthogonal projector $P$ and original response
$y$, let $r=(I-P)y$. The estimands are $R=\|r\|_2^2$ and
$V=R/(n-\operatorname{rank})$ for positive residual degrees of freedom.
The binary64 work residual $\hat{s}$ and its bound $E\ge\|r-\hat{s}\|_2$
come from the checked C.1 computation. The energy route uses the complete
work vector before any ordinary priority or row resolution decision.

Let $H=\|\hat{s}\|_2$. With certified $H_{\rm lo}\le H\le H_{\rm hi}$,
the reverse triangle inequality gives

$$
\max(0,H_{\rm lo}-E)\le\|r\|_2\le H_{\rm hi}+E .
$$

Compute an outward lower endpoint $L$ and upper endpoint $U$ for that
interval. Require $32E<H_{\rm lo}$, an outward decision ratio for
$32E/H_{\rm lo}$ strictly less than one, and $L>0$. This applies the
F1-C amplitude threshold to a lower bound for the work norm. The
positive interval separates the amplitude from zero. It does not depend
on the point decisions for individual residuals.

The RSS interval is an outward enclosure of $[L^2,U^2]$. Divide the
RSS endpoints by $n-\operatorname{rank}$ with their own outward rounding
to obtain a variance interval. This uses the RSS enclosure before any
RSS center, range decision or ordinary precedence.

For either scalar with outward interval $[a,b]$, compute a binary64
midpoint $c$ using $a+(b-a)/2$ and an outward radius for
$\max(|c-a|,|b-c|)$. The radius bounds the error of the actual
returned center including midpoint arithmetic, because the two
endpoint distances use that rounded center. Require a positive normal
enclosure with an outward point decision ratio $16B/c$ strictly below
one, where $B$ is the radius. The amplitude criterion and the
center check are both required. The latter is a conservative test of
the precision of the chosen scalar, using the existing F1-C point
margin. This procedure certifies an enclosure and precision for a
specific center. It does not claim correctly rounded exact RSS or
variance.

## Arithmetic and representability

The kernel inherits C.1's binary64 round-to-nearest and supported
operation model, loss exclusions and arithmetic window. Let $u=2^{-53}$.
Every nonzero component of $\hat{s}$ lies in $[2^{-200},2^{200}]$.
Its exact square is in $[2^{-400},2^{400}]$. The nonnegative sum of
at most 10,000 squares is either exactly zero or safely within the
normal range. No normalization or rescaling of the work vector is
needed for energy. All stages here operate in original response units.

1. Compute $S_c=\operatorname{fl}(\sum_i\operatorname{fl}(\hat{s}_i^2))$.
   The relative accumulation bound $\gamma_{2n+2}$ covers one product
   and summation for each term. Choose $p=8(n+2)u$. For the admitted
   $n$, $\gamma_{2n+2}\le p/2$, and $1\pm p$ are exactly representable.
   With one multiplication rounding, $S_c(1-p)$ and $S_c(1+p)$ as
   computed enclose the exact $H^2$. For example, their lower and upper
   factors are bounded by $(1-p)(1+u)\le1/(1+\gamma_{2n+2})$ and
   $(1+p)(1-u)\ge1/(1-\gamma_{2n+2})$.
2. Take the square roots of these signed-side bounds on $H^2$ and
   multiply by $1-8u$ and $1+8u$, respectively. These factors cover
   the square-root rounding and the inflation multiplication. The
   same per-operation factors are used after subtraction for $L$,
   addition for $U$, each endpoint square and each variance division.
   The lower amplitude is clamped at zero. Zero square roots and
   exact zero differences remain zero.
3. The factor 32 scales a finite bound by a power of two. It is exact
   within this range. Check the strict comparison with $H_{\rm lo}$
   directly, and inflate the reported division ratio using the R02
   outward helper. Reject an amplitude interval with a nonfinite
   upper endpoint. Under a passing amplitude certificate, the lower
   norm stays above $2^{-201}$ and the upper amplitude below
   $2^{209}$, so both squared and variance endpoints are far from
   either binary64 boundary. Positive variance df is validated with
   the fit and is at most 10,000.
4. Calculate each midpoint in original squared units. Use the actual
   midpoint for the endpoint distances, padding their maximum by
   $1+8u$ and rounding the decision ratio outwards. A passing energy
   interval has comparable endpoints. Its nonzero endpoint distances
   therefore remain normal. There is no final descaling step. The
   rounded stored midpoint is the proposed output, with its own
   checked range and error radius. Any nonfinite, zero-overlapping or
   boundary enclosure is outside the materialization rule.

The amplitude gate and the square/ratio inequalities were checked
independently on exact rational inputs, including cases immediately
inside and outside the amplitude cut. The displayed square roots and
relative errors of the diagnostic work norm are high-precision decimal
displays. The oracle checks their enclosures through exact comparisons
of squared endpoints.

The initial domain deliberately declines subnormal, overflow and
rounding-boundary cases at the common C.1 work gate. In particular,
a case with overflowing RSS and representable variance, and a case
with representable RSS and variance underflow, both retain their
different ordinary outcomes. The kernel declines those cases because
the work residual is outside its qualified domain. Within the
qualified domain, an ordinary RSS range status or an unsuccessful
RSS candidate does not veto an eligible variance candidate. The same
rule applies in the other direction. A broader implementation for
distinct quantity boundaries will need scaled interval endpoints and
a proof of the particular rounding cell of each quantity. This stage
leaves the F1-C structural and exact-zero routes and the ordinary
no-residual-df rule in force. Zero work norm or positive energy that
would round to zero does not create a zero candidate.

## Shared computation and later use

`.saraOlsResidualWork` contains the accepted C.1 fit schema,
retained design and pivot, original response and row ID checks,
recorded-loss checks and preflight. It is invoked on the original
arguments of each one-shot interface. `.saraOlsResidualRows` implements
the same ordinary precedence, point arithmetic and result fields
as the accepted C.1 entry point. C.1 therefore retains its original
public-to-the-engine interface and omits the private work vector
from its returned object.

`.saraOlsResidualEnergyCertificate(fit, retained_design, y, original_id, b,
byte_budget)` obtains verified work once and returns the amplitude,
RSS and variance diagnostics plus the unchanged C.1 residual result for
the same call. It accepts neither a persisted work certificate nor
a proposed external center and radius. A malformed or mismatched
fit/input fails at the shared checks. A successful bounded computation
can leave any or all quantities without a numeric candidate. An
ordinary `ok` quantity retains priority, and only an ordinary
`precision_insufficient` scalar may acquire a candidate from this
route. The complete work vector and its normalization and inverse
matrices do not leave the private computation. A caller that needs
both row and energy decisions can make the combined call once.

The QR and inverse envelopes are no longer live when the energy
calculation squares the work vector. At that stage the additional
vector workspace is one length-$n$ square temporary, plus small
scalar bounds. Row masking follows in the combined call. This fits
the existing preflight's vector allowance and keeps its strict
reservation boundary and 32 MiB cap. No observation-square projector
is constructed. Allocation observations record R allocation traffic
and the largest single R allocation. They are separate from peak
simultaneous or native-process memory.

An approved C.3 adapter can invoke this combined interface with the
frozen model and trusted fit, keep ordinary precedence per result,
and transfer only certified values with their provenance and bounds.
Changing the fit's scaled energy representation, comparison or
inference states, and publishing native results remain separately
authorized decisions. No positive energy in this kernel grants
inference, resolves an individual residual, or alters the accepted
prediction route. T50 acceptance remains open.


## Aceptación independiente de R03-C.2

**PASS-R/Linux — 17 de diciembre de 2026.**

La aceptación independiente reprodujo 11.925/11.925
aserciones, 709/709 grupos históricos sin cambios
y 136/136 nuevas aserciones C.2.

Se verificaron 34 sistemas racionales retenidos,
309 referencias residuales, 213 intervalos residuales,
19 intervalos de amplitud y 26 intervalos de energía
o varianza.

La compatibilidad observable de C.1 fue 39/39.
Los 312 archivos de escenarios y cuatro tablas
históricas C.1 fueron idénticos.
Los nueve artefactos numéricos principales de C.2
reprodujeron exactamente las evidencias selladas.

T50-A0: candidatos certificados para RSS y sigma²,
con error relativo aproximado de 1,40e-11.
T50-C0: prioridad ordinaria conservada.
Los 57 certificados residuales y los 79 resultados
predictivos anteriores permanecieron sin cambios.

Los 13 controles de paridad productiva y recursos
pasaron. El incremento observado del tráfico de
asignaciones R de la ruta conjunta fue de 216, 336
y 4144 bytes en los tres escenarios perfilados.
Esto no representa una medida del pico de memoria.

Ambos núcleos permanecen aislados del ajuste OLS.
No se autoriza todavía la integración productiva,
la modificación inferencial ni el cierre de T50.
La cualificación se limita al entorno R/Linux
y al dominio aritmético documentado.
