# R02: bounded recovery of estimable functionals
# in rank-deficient, loss-free QR models.
#
# This module does not select rank, identify
# coefficients or modify the original OLS fit.

.saraOlsR02Roundoff <- function(k) {
  u <- .Machine$double.eps / 2
  if (!is.finite(k) || k < 0 || k*u >= 0.01)
    return(Inf)
  k*u/(1-k*u)
}

.saraOlsR02Upper <- function(x, k=16) {
  (x+2^-900) *
    (1+2*.saraOlsR02Roundoff(k+4))
}

.saraOlsR02Safe <- function(x) {
  is.numeric(x) &&
    all(is.finite(x)) &&
    all(x==0 |
          (abs(x)>=2^-400 &
           abs(x)<=2^400))
}

.saraOlsR02Norm <- function(x) {

  if (!length(x) || !all(is.finite(x)))
    return(Inf)

  m <- max(abs(x))

  if (m==0)
    return(2^-900)

  .saraOlsR02Upper(
    m*sqrt(sum((x/m)^2)),
    4*length(x)+16
  )
}

.saraOlsR02Resource <- function(
    n,p,r,byte_budget=32*1024^2) {

  valid <- function(x) {
    length(x)==1L &&
      is.numeric(x) &&
      is.finite(x) &&
      x>=1 &&
      x==floor(x)
  }

  if (!all(vapply(
    list(n,p,r,byte_budget),
    valid,FALSE
  )))
    return(NULL)

  if (n>10000 || p>256 ||
      r>n || r>=p)
    return(NULL)

  n <- as.double(n)
  p <- as.double(p)
  r <- as.double(r)

  # Conservative provisional allowance.
  # Includes temporary matrices, vectors
  # and R object metadata.
  bytes <- 8*(
    16*n*p +
    16*n*r +
    16*r*r +
    64*(n+p+r)
  ) + 65536

  if (!is.finite(bytes) ||
      bytes>=byte_budget)
    return(NULL)

  list(
    estimated_bytes=bytes,
    byte_budget=byte_budget,
    estimation="provisional_R02_allowance"
  )
}

.saraOlsR02Eligible <- function(fit) {

  if (!.saraOlsR02ArithmeticSupported() ||
      !.saraOlsIsFit(fit,comparison=TRUE))
    return(FALSE)

  if (!identical(fit$status,"ok") ||
      !identical(fit$row_space,"basis") ||
      !identical(fit$resolution$method,"qr"))
    return(FALSE)

  J <- fit$retained
  d <- fit$diagnostics
  s <- fit$resolution

  # R03 uses the fit schema to validate each status, reason and value.
  # The dual bound needs a norm bound from geometry and y, so a retained
  # coefficient with insufficient point precision may stay unavailable.
  length(J)>0L &&
    all(fit$availability$gamma$status[J] %in%
          c("ok","precision_insufficient")) &&
    !any(is.nan(fit$gamma[J])) &&
    !any(d$normalization_loss) &&
    !length(d$response_scaling_loss) &&
    !length(d$response_transform_loss) &&
    !length(d$solve_scaling_loss) &&
    is.null(d$triangular_solve_error) &&
    !isTRUE(s$normalization_geometry_loss) &&
    !length(s$normalization_query_loss) &&
    !length(s$unavailable_query_block) &&
    !isTRUE(s$zero_response) &&
    .saraOlsR02Safe(fit$y) &&
    .saraOlsR02Safe(fit$scales$max_abs) &&
    .saraOlsR02Safe(fit$scales$l2)
}

.saraOlsR02Prepare <- function(
    fit,X,byte_budget=32*1024^2) {

  # Ineligible or unsupported context:
  # preserve the original numerical route.

  if (!.saraOlsR02Eligible(fit))
    return(NULL)

  n <- fit$n
  p <- fit$p
  r <- fit$rank
  J <- fit$retained

  resources <- .saraOlsR02Resource(
    n,p,r,byte_budget
  )

  if (is.null(resources))
    return(NULL)

  if (!is.matrix(X) ||
      !identical(dim(X),c(n,p)) ||
      !.saraOlsR02Safe(X) ||
      !identical(colnames(X),fit$column_names))
    return(NULL)

  if (!identical(
    unname(X[,J,drop=FALSE]),
    fit$comparison_basis$design
  ))
    return(NULL)

  upper <- .saraOlsR02Upper
  roundoff <- .saraOlsR02Roundoff

  Z_stage <- sweep(
    X,2,fit$scales$max_abs,"/"
  )

  if (!.saraOlsR02Safe(Z_stage) ||
      any(X!=0 & Z_stage==0))
    return(NULL)

  Z <- sweep(
    Z_stage,2,fit$scales$l2,"/"
  )

  rm(Z_stage)

  if (!.saraOlsR02Safe(Z) ||
      any(X!=0 & Z==0))
    return(NULL)

  A <- Z[,J,drop=FALSE]

  # Reuse the production QR in its
  # original retained pivot order.

  Q <- qr.Q(fit$qr,complete=FALSE)[
    ,seq_len(r),drop=FALSE
  ]

  R <- fit$triangular

  W <- backsolve(R,t(Q))

  if (!all(vapply(
    list(Q,R,W),
    .saraOlsR02Safe,FALSE
  )))
    return(NULL)

  u <- .Machine$double.eps/2

  Z_error <- upper(
    8*u*abs(Z),8
  )

  A_error <- Z_error[,J,drop=FALSE]

  WA <- W %*% A

  WA_roundoff <- upper(
    roundoff(2*n+8)*
      .saraOlsR02PositiveMatmul(
        abs(W),abs(A)
      ),
    2*n+8
  )

  WA_normalization <- upper(
    .saraOlsR02PositiveMatmul(
      abs(W),A_error
    ),
    2*n+8
  )

  inverse_residual <- upper(
    abs(diag(r)-WA) +
      WA_roundoff +
      WA_normalization +
      roundoff(4)*(diag(r)+abs(WA)),
    4*r+8
  )

  rho <- .saraOlsR02Norm(
    inverse_residual
  )

  # Restrict the inverse certificate to a
  # conservative, well-separated denominator.
  if (!is.finite(rho) || rho>0.5)
    return(NULL)

  denominator <- .saraOlsR02LowerOneMinus(rho)

  if (!is.finite(denominator) ||
      denominator<=0)
    return(NULL)

  gamma_bound <- upper(
    .saraOlsR02PositiveProduct(
      .saraOlsR02Norm(W),
      .saraOlsR02Norm(fit$y)
    ) / denominator,
    16
  )

  if (!is.finite(gamma_bound) ||
      gamma_bound<=0)
    return(NULL)

  list(
    version="R02-context-3",
    n=n,p=p,r=r,
    retained=J,
    scales=fit$scales,
    original_id=fit$original_id,
    column_names=fit$column_names,
    y=fit$y,
    Z=Z,
    Z_error=Z_error,
    Q=Q,
    R=R,
    rho=rho,
    gamma_bound=gamma_bound,
    resources=resources
  )
}

.saraOlsR02Evaluate <- function(
    context,query) {

  if (is.null(context) ||
      !identical(
        context$version,"R02-context-3"
      ))
    return(NULL)

  n <- context$n
  p <- context$p
  r <- context$r
  J <- context$retained

  if (!.saraOlsVector(query,p) ||
      !.saraOlsR02Safe(query) ||
      !any(query!=0))
    return(NULL)

  upper <- .saraOlsR02Upper
  roundoff <- .saraOlsR02Roundoff

  u <- .Machine$double.eps/2

  q_stage <- query /
    context$scales$max_abs

  if (!.saraOlsR02Safe(q_stage) ||
      any(query!=0 & q_stage==0))
    return(NULL)

  q <- q_stage / context$scales$l2

  if (!.saraOlsR02Safe(q) ||
      any(query!=0 & q==0))
    return(NULL)

  A <- context$Z[,J,drop=FALSE]

  A_error <- context$Z_error[
    ,J,drop=FALSE
  ]

  Q <- context$Q
  R <- context$R

  v <- forwardsolve(t(R),q[J])
  t <- backsolve(R,v)

  w <- drop(Q%*%v)
  At <- drop(A%*%t)

  if (!all(vapply(
    list(v,t,w,At),
    .saraOlsR02Safe,FALSE
  )))
    return(NULL)

  weight_error <- upper(
    abs(w-At) +
      roundoff(2*r+8)*
        drop(.saraOlsR02PositiveMatmul(
          abs(A),abs(t)
        )) +
      drop(.saraOlsR02PositiveMatmul(
        A_error,abs(t)
      )) +
      roundoff(4)*(abs(w)+abs(At)),
    4*r+16
  )

  Z <- context$Z
  Z_error <- context$Z_error

  represented <- drop(
    crossprod(Z,w)
  )

  query_error <- upper(
    8*u*abs(q),8
  )

  cross_error <- upper(
    roundoff(2*n+8)*
      drop(.saraOlsR02PositiveCrossprod(
        abs(Z),abs(w)
      )),
    2*n+8
  )

  normalization_error <- upper(
    drop(.saraOlsR02PositiveCrossprod(
      Z_error,abs(w)
    )),
    2*n+8
  )

  weight_relation_error <- upper(
    drop(.saraOlsR02PositiveCrossprod(
      upper(abs(Z)+Z_error,16),
      weight_error
    )),
    2*n+8
  )

  if (!all(is.finite(c(
    represented,
    query_error,
    cross_error,
    normalization_error,
    weight_relation_error
  ))))
    return(NULL)

  relation_error <- upper(
    abs(q-represented) +
      query_error +
      cross_error +
      normalization_error +
      weight_relation_error +
      roundoff(4)*(abs(q)+abs(represented)),
    4*p+16
  )

  y <- context$y

  point <- sum(w*y)

  representation_bound <- upper(
    .saraOlsR02PositiveProduct(
      .saraOlsR02Norm(relation_error),
      context$gamma_bound
    ),
    16
  )

  dot_bound <- upper(
    roundoff(2*n+8)*
      .saraOlsR02PositiveSum(
        .saraOlsR02PositiveProduct(
          abs(w),abs(y)
        )
      ),
    4*n+16
  )

  weight_value_bound <- upper(
    .saraOlsR02PositiveSum(
      .saraOlsR02PositiveProduct(
        weight_error,abs(y)
      )
    ),
    4*n+16
  )

  E <- upper(
    .saraOlsR02PositiveSum(c(
      representation_bound,
      dot_bound,
      weight_value_bound
    )),
    16
  )

  if (!is.finite(point) ||
      point==0 ||
      !is.finite(E) ||
      E<=0 ||
      abs(point)<=2^-400 ||
      abs(point)>=2^400)
    return(NULL)

  ratio <- upper(
    16*E/abs(point),16
  )

  if (!is.finite(ratio) || ratio>=1)
    return(NULL)

  list(
    value=point,
    error_bound=E,
    decision_ratio=ratio,
    method="dual_qr_R02"
  )
}

# Internal binding to the originating fit.
# Not an authentication or cryptographic mechanism.

.saraOlsR02Identity <- function(fit) {

  fields <- c(
    "status","n","p","rank",
    "original_id","column_names",
    "y","tolerance",
    "pivot","retained","discarded",
    "row_space","row_basis",
    "qr","triangular","retained_rows",
    "scales","diagnostics",
    "gamma","availability",
    "resolution","scaled",
    "comparison_basis"
  )

  fit[fields]
}

.saraOlsR02Bind <- function(
    fit,X,byte_budget=32*1024^2) {

  if (!.saraOlsR02Eligible(fit))
    return(NULL)

  # Account for the additional serialized
  # identity and context before construction.

  resources <- .saraOlsR02Resource(
    fit$n,fit$p,fit$rank,byte_budget
  )

  if (is.null(resources))
    return(NULL)

  identity <- .saraOlsR02Identity(fit)

  reserve <- resources$estimated_bytes +
    4*as.double(utils::object.size(identity))

  if (!is.finite(reserve) ||
      reserve>=byte_budget)
    return(NULL)

  context <- .saraOlsR02Prepare(
    fit,X,byte_budget
  )

  if (is.null(context))
    return(NULL)

  payload <- list(
    identity=identity,
    context=context
  )

  final_reserve <- reserve +
    4*as.double(utils::object.size(payload))

  if (!is.finite(final_reserve) ||
      final_reserve>=byte_budget)
    return(NULL)

  snapshot <- serialize(
    payload,NULL,version=3
  )

  # Account for the reference bytes separately,
  # even if R initially shares their storage.
  final_reserve <- final_reserve +
    2*as.double(utils::object.size(snapshot)) +
    4096

  if (!is.finite(final_reserve) ||
      final_reserve>=byte_budget)
    return(NULL)

  list(
    version="R02-bound-2",
    snapshot=snapshot,
    reference_bytes=snapshot,
    authorized_budget=byte_budget,
    estimated_bytes=final_reserve
  )
}

.saraOlsR02Open <- function(
    fit,bound,byte_budget=32*1024^2) {

  if (!.saraOlsR02Eligible(fit))
    return(NULL)

  if (!is.list(bound) ||
      !identical(
        bound[["version"]],"R02-bound-2"
      ) ||
      !is.raw(bound[["snapshot"]]) ||
      !is.raw(bound[["reference_bytes"]]) ||
      !length(bound$snapshot) ||
      !identical(
        bound$snapshot,bound$reference_bytes
      ))
    return(NULL)

  valid_budget <- function(x) {
    is.numeric(x) &&
      length(x)==1L &&
      is.finite(x) &&
      x>=1 &&
      x==floor(x)
  }

  if (!valid_budget(byte_budget) ||
      !valid_budget(bound$authorized_budget) ||
      !valid_budget(bound$estimated_bytes) ||
      bound$estimated_bytes>=
        bound$authorized_budget)
    return(NULL)

  byte_budget <- min(
    byte_budget,
    bound$authorized_budget,
    32*1024^2
  )

  if (bound$estimated_bytes>=byte_budget)
    return(NULL)

  resources <- .saraOlsR02Resource(
    fit$n,fit$p,fit$rank,byte_budget
  )

  if (is.null(resources))
    return(NULL)

  reserve <- resources$estimated_bytes +
    6*as.double(length(bound$snapshot)) +
    4096

  if (!is.finite(reserve) ||
      reserve>=byte_budget)
    return(NULL)

  saved <- tryCatch(
    unserialize(bound$snapshot),
    error=function(e) NULL
  )

  if (!is.list(saved) ||
      !identical(
        names(saved),
        c("identity","context")
      ) ||
      !identical(
        saved$identity,
        .saraOlsR02Identity(fit),
        num.eq=FALSE
      ))
    return(NULL)

  context <- saved$context

  if (!is.list(context) ||
      !identical(
        context$version,"R02-context-3"
      ) ||
      !identical(context$n,fit$n) ||
      !identical(context$p,fit$p) ||
      !identical(context$r,fit$rank) ||
      !identical(context$retained,fit$retained) ||
      !identical(context$scales,fit$scales) ||
      !identical(context$y,fit$y) ||
      !identical(
        context$original_id,fit$original_id
      ) ||
      !identical(
        context$column_names,fit$column_names
      ) ||
      !identical(context$R,fit$triangular))
    return(NULL)

  if (!.saraOlsMatrix(
        context$Z,fit$n,fit$p
      ) ||
      !.saraOlsMatrix(
        context$Z_error,fit$n,fit$p
      ) ||
      !.saraOlsMatrix(
        context$Q,fit$n,fit$rank
      ) ||
      any(context$Z_error<0) ||
      !.saraOlsVector(context$rho,1L) ||
      context$rho<0 ||
      context$rho>0.5 ||
      !.saraOlsVector(
        context$gamma_bound,1L
      ) ||
      context$gamma_bound<=0)
    return(NULL)

  # Check the retained design against the
  # original fit, in its exact pivot order.

  J <- fit$retained

  retained <- sweep(
    sweep(
      fit$comparison_basis$design,
      2,fit$scales$max_abs[J],"/"
    ),
    2,fit$scales$l2[J],"/"
  )

  if (!identical(
    unname(context$Z[,J,drop=FALSE]),
    unname(retained),
    num.eq=FALSE
  ))
    return(NULL)

  context
}


# Nonnegative arithmetic for conservative R02
# error envelopes under binary64 arithmetic.
#
# Overflow or unsupported operands propagate
# an infinite bound, preventing recovery.

.saraOlsR02Positive <- function(x) {
  is.numeric(x) &&
    all(is.finite(x)) &&
    all(x>=0)
}

.saraOlsR02PositiveSum <- function(x) {

  if (!.saraOlsR02Positive(x))
    return(Inf)

  .saraOlsR02Upper(
    sum(x),
    4*length(x)+16
  )
}

.saraOlsR02PositiveProduct <- function(x,y) {

  if (!.saraOlsR02Positive(x) ||
      !.saraOlsR02Positive(y))
    return(Inf)

  .saraOlsR02Upper(x*y,16)
}

.saraOlsR02PositiveMatmul <- function(A,B) {

  if (!.saraOlsR02Positive(A) ||
      !.saraOlsR02Positive(B))
    return(Inf)

  k <- ncol(A)

  .saraOlsR02Upper(
    A %*% B,
    4*k+16
  )
}

.saraOlsR02PositiveCrossprod <- function(A,B) {

  if (!.saraOlsR02Positive(A) ||
      !.saraOlsR02Positive(B))
    return(Inf)

  .saraOlsR02Upper(
    crossprod(A,B),
    4*nrow(A)+16
  )
}

.saraOlsR02LowerOneMinus <- function(rho) {

  if (!is.numeric(rho) ||
      length(rho)!=1L ||
      !is.finite(rho) ||
      rho<0 ||
      rho>=1)
    return(0)

  u <- .Machine$double.eps/2

  # Absolute allowance for subtraction and
  # multiplication rounding.
  max(
    0,
    ((1-rho)-8*u)*(1-8*u)
  )
}


# Necessary arithmetic conditions, not a BLAS
# implementation certificate.
.saraOlsR02ArithmeticSupported <- function() {

  identical(.Machine$double.base,2L) &&
    identical(.Machine$double.digits,53L) &&
    .Machine$double.rounding %in% c(2L,5L) &&
    .Machine$double.eps==2^-52 &&
    .Machine$double.xmin==2^-1022 &&
    2^-1074>0 &&
    2^-1074/2==0
}
