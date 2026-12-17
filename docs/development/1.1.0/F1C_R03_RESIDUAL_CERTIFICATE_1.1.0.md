# F1-C-R03-C.1 · Isolated residual certificate

C.1 implements the residual part of the approved R03-A proof. It is an
internal, one-shot calculation with no callers in the production fit,
prediction, comparison or inference paths. The audited baseline is
`2c6e1de360395dc9e29ad5eab1623c01a605f5c7`.

## Exact target and error bound

Let $J$ be the ordered retained QR pivot indices. Let $A_{\rm raw}=X[:,J]$
be the original retained design. Define $A_0$ by dividing its columns
by both positive stored scale factors in exact arithmetic. The factors
need not be exact norms of the real columns. They are treated as exact
stored values and rescale the columns without changing their span.
Use the exact stored original response $y$. With $P=A_0 A_0^+$,
the target is $r=(I-P)y$. The discarded columns are outside this
estimand, even when the binary64 inputs give the complete design higher
algebraic rank.

For any finite proposal $b$ in original coefficient units and pivot
order, set $s=y-A_{\rm raw}b$. Then $r=(I-P)s$. Let $\hat{s}$ be the
computed work residual. A bound on its formation gives
$\delta\ge\|s-\hat{s}\|_2$. Compute a candidate left inverse $W$
from the retained QR and verify $\rho\ge\|I-WA_0\|_2$. Require
$\rho\le1/2$. This verifies independence of the retained columns
without reconsidering D62. The exact matrix $B=(WA_0)^{-1}W$ is a left
inverse. Because $A_0^+=BP$, an outward bound for
$\|W\|_F/(1-\rho)$ gives $K\ge\|A_0^+\|_2$.

Since $P=(A_0^+)^T A_0^T$, an independently enclosed cross-product
gives $\eta\ge K\|A_0^T\hat{s}\|_2\ge\|P\hat{s}\|_2$. Therefore

$$
r-\hat{s}=(I-P)(s-\hat{s})-P\hat{s},\qquad
\|r-\hat{s}\|_2\le\delta+\eta.
$$

The implementation inflates the sum to a common radius $E$, which also
bounds every absolute component error. A component passes only when an
outward value of $16E/|\hat{s}_i|$ is strictly below one. This proves
its sign and implies relative error to the exact component below
$1/15$. An exact residual zero or a rounded work zero cannot pass.
A near-zero nonzero value is eligible only when it clears the same bound.

The working vector can come from the approximate internal gamma in the
original coefficient units or from another finite proposal. It is used
only in $s$. Neither its error against the true coefficient vector nor
availability of the individual coefficients enters this proof. In
particular, the ordinary `qr_effects_available` flag can reflect
unresolved gamma precision. The kernel uses the QR geometry to propose W
and uses the untransformed response in the verified computations.

## Floating-point premises and operations

The kernel requires binary64 round-to-nearest with gradual underflow,
as screened by the existing R02 platform check. The error model for the
matrix products is standard rounded-product/accumulation arithmetic with
no more than the modeled operations per dot product. The qualification
uses the installed R and BLAS/LAPACK. The platform predicate alone
does not qualify a different BLAS, floating-point mode or build.
`qr.qy` and triangular substitution only propose $W$. Their results are
screened for finite supported values. The proof does not take their
orthogonality or solve error on trust.

- **Arithmetic window.** Screen nonzero entries of the raw retained
  design, response, $b$, retained scale factors, both normalization
  stages, $Q$, $R$, $W$, provisional fitted vector and work residual in the
  closed interval $[2^{-200},2^{200}]$. The two divisions must not erase
  a nonzero entry. Primary dot-product terms from screened operands lie
  between $2^{-400}$ and $2^{400}$ in magnitude. A dot product of at
  most 10,000 such terms stays far from overflow. The common binary
  lattice of these finite normal inputs also keeps nonzero intermediate
  primary sums far above the subnormal range. Centers used for recovery
  must be strictly inside the window.
- **Normalization.** Both divisions are normal after screening. With
  $u=2^{-53}$, the two rounding factors give
  $|A_0-A| \le 8u |A|$ entrywise. Multiplication by $8u=2^{-50}$
  is exact here. Structural zeros remain zeros and receive zero
  normalization error.
- **Inverse defect.** Enclose $I-\operatorname{fl}(WA)$,
  adding $\gamma_{2n+8}|W||A|$ for the matrix product,
  $|W|A_{\rm error}$ for normalization, and
  $\gamma_4(|I|+|\operatorname{fl}(WA)|)$ for subtraction. Outward
  positive products and the inflated sum account for their own rounding.
  Use an outward Frobenius norm for $\rho$ and the existing R02 positive
  lower bound on $1-\rho$ before inflating the quotient defining $K$.
- **Formation.** Form $h=\operatorname{fl}(A_{\rm raw}b)$ and
  $\hat{s}=\operatorname{fl}(y-h)$. An outward componentwise envelope
  is $\gamma_{2r+8}|A_{\rm raw}||b|+\gamma_4(|y|+|h|)$.
  An outward Euclidean norm gives $\delta$. This allowance is charged once
  by nonexpansion of $I-P$.
- **Projection.** For $c=\operatorname{fl}(A^T\hat{s})$, enclose the
  error by $\gamma_{2n+8}|A|^T|\hat{s}|+A_{\rm error}^T|\hat{s}|$.
  Take the outward norm of the component bounds for
  $|A_0^T\hat{s}|$, then multiply outward by $K$. This check tolerates
  cancellation in the signed cross-product because its roundoff uses
  absolute products. A poor proposal can make eta dominate the center
  and prevent all recoveries.
- **Outward elementary operations.** R02 uses
  $\gamma_k=ku/(1-ku)$. With the bounded dimensions, $ku$ and its
  subtraction from one are exact binary64 and the division has at
  most one relative rounding error. The R02 positive helpers inflate
  sums, signed-defect envelopes, products, square roots, divisions and
  norms with the appropriate length allowances and an absolute term
  $2^{-900}$. The relative inflation covers the local operations in
  each envelope, including rounding of the computed gamma factors.
  For a nonzero stable norm the largest scaled entry is one, so
  sum-of-squares underflow in much smaller entries affects a sum with
  magnitude at least one. The largest work norm has at most
  $10000×256$ entries before the budget check. The norm helper's
  rounding index of four times the length plus 16 keeps its product
  with $u$ below $1.2×10^{-9}$. The small absolute rounding errors
  of scaled entries or their squares are covered by the inflation. On this domain the nonzero normalization-error
  entries used in dot products are themselves normal, at least
  $2^{-250}$. The additive term also covers small secondary rounding
  contributions and keeps a zero bound from certifying cancellation.
  Nonfinite bounds fail closed.
- **Restoration.** The stored center is calculated directly in the
  original response units. The reported value is that same binary64
  number. No descaling, energy square or boundary rounding is performed.
  Rounding the subtractive center is already covered by $\delta$.
  Positivity, representability and zero remain independent decisions.

## Internal interface and precedence

`.saraOlsResidualCertificate(fit, retained_design, y, original_id, b,
byte_budget)` validates the supplied fit as a comparison fit and also
checks its ordinary residual states. The raw retained matrix must agree
bit for bit with its comparison design and have the retained column
names in pivot order. The original response and row IDs must match the
stored fit. A changed input matrix, response, ID vector or retained
order therefore cannot reuse that fit. This one-shot interface accepts
no persisted numerical context. The caller must supply a trusted fit
from the same model and sample. This is a consistency check without
authentication of a coherently rewritten fit. The residual proof uses
only the retained design. A future host adapter should still bind the
whole model, including its discarded columns, before calling the
kernel.

Admit successful, loss-free `qr` fits with $1\le r<n$ and
$r\le p$, including full column rank. Reject reported normalization,
response scaling, response transform or solve scaling loss, triangular
solve errors, geometry loss and blocked coordinates. The zero-rank,
saturated, exact-projection and disjoint-support paths keep their
ordinary treatment.

Preflight checks $n\le10000$, $p\le256$, a valid integer budget
and the 32 MiB cap. The provisional reserve in bytes is
`8*(16*n*p + 16*n*r + 16*r*r + 64*(n+p+r)) + 65536` and must be
strictly below the effective budget. It covers fit validation, retained
work matrices, envelopes and output. The largest algorithmic matrix
shapes are $n\times p$ during existing validation, $n\times r$
for retained work and $r\times r$ for the inverse check. No
$n\times n$ projector is formed. This is an allocation preflight,
with no guarantee about native workspace or the process's total
memory footprint.

The result is `status = "unavailable"` plus a reason on context,
identity, resource, loss or arithmetic failure. Otherwise the result
is `evaluated` with row IDs, decisions, common radius, scalar
diagnostics and a masked numeric vector. The numeric vector exposes a
center only where the ordinary state is `precision_insufficient`
and the new bound passes. Other ordinary states keep priority. A row
can pass the bound as a diagnostic while having `NA` in the candidate
vector because the ordinary value already exists. The result grants
no fit, inference or Output permission.

A later integration can consume successful rows by ID and re-establish
fit-level availability and provenance at the applicable entry point
after separate approval. This kernel has no integration hooks. C.2
must independently certify residual amplitude and energy, handle tiny
or unrepresentable RSS and sigma² and restore each result in its own
binary64 lattice. Summing rounded recovered residuals does not provide
that certificate. C.3 must review downstream comparison, inference and
native eligibility before consumption. T50 acceptance remains open.


## Aceptación independiente de R03-C.1

**PASS-R/Linux — 17 de diciembre de 2026.**

La aceptación independiente reprodujo 11.789/11.789
aserciones, 704/704 grupos históricos sin cambios
y 85/85 nuevas aserciones C.1.

Se verificaron 240 referencias residuales racionales,
165 intervalos y 93 puntos diagnósticos certificados
en los escenarios evaluados, incluidos los controles
repetidos de presupuesto.

T50: 57/57 residuos certificados; 11 candidatos
de recuperación A0 y prioridad conservada de los
46 residuos ordinarios.

Los 72 archivos R existentes permanecieron idénticos.
El nuevo núcleo carece de llamadas productivas.
Los 13 controles de paridad y recursos pasaron.

La reserva de memoria sigue siendo provisional.
La cualificación se limita al entorno R/Linux y
a las hipótesis aritméticas documentadas.

RSS, sigma², integración productiva e inferencia
requieren autorización y validación separadas.
T50 permanece abierto.
