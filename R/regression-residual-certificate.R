# R03-C.1: standalone certification in the retained observation space.
# No fit fields are assigned by this kernel.

.saraOlsResidualCertificate <- function(fit, retained_design, y, original_id, b,
                                         byte_budget = 32 * 1024^2) {
  work <- .saraOlsResidualWork(fit, retained_design, y, original_id, b, byte_budget)
  if (!identical(work$status, "evaluated"))
    return(work)
  .saraOlsResidualRows(fit, work)
}

.saraOlsResidualWork <- function(fit, retained_design, y, original_id, b, byte_budget) {
  unavailable <- function(reason) list(status = "unavailable", reason = reason)

  if (missing(fit) || missing(retained_design) || missing(y) ||
      missing(original_id) || missing(b) || !is.list(fit) ||
      !identical(fit[["status"]], "ok") ||
      !all(vapply(fit[c("n", "p", "rank")], .saraOlsSize, FALSE)))
    return(unavailable("invalid_context"))

  n <- fit$n
  p <- fit$p
  r <- fit$rank
  if (r == 0L || r == n)
    return(unavailable("unsupported_geometry"))
  if (r > min(n, p))
    return(unavailable("invalid_context"))

  # Reserve room for fit validation, the retained QR proposal, envelope
  # temporaries, and the residual and energy results before allocating work matrices.
  reserve <- 8 * (16 * n * p + 16 * n * r + 16 * r * r +
                    64 * (n + p + r)) + 65536
  if (!.saraOlsSize(byte_budget) || n > 10000L || p > 256L ||
      reserve >= min(byte_budget, 32 * 1024^2))
    return(unavailable("resource_limit"))

  valid <- tryCatch(.saraOlsIsFit(fit, comparison = TRUE), error = function(e) FALSE)
  if (!valid)
    return(unavailable("invalid_context"))

  ordinary <- fit$availability[["residuals"]]
  if (!.saraOlsAvailability(fit$residuals, ordinary, n) ||
      !.saraOlsResolution(fit$resolution[["residuals"]], fit$residuals, ordinary) ||
      any(is.nan(fit$residuals)))
    return(unavailable("invalid_context"))

  J <- fit$retained
  if (!.saraOlsMatrix(retained_design, n, r, finite = FALSE) ||
      !identical(colnames(retained_design), fit$column_names[J]) ||
      !identical(unname(retained_design), fit$comparison_basis$design, num.eq = FALSE) ||
      !identical(y, fit$y, num.eq = FALSE) ||
      !identical(original_id, fit$original_id, num.eq = FALSE))
    return(unavailable("input_mismatch"))

  diagnostics <- fit$diagnostics
  resolution <- fit$resolution
  if (any(diagnostics$normalization_loss) ||
      length(diagnostics$response_scaling_loss) ||
      length(diagnostics$response_transform_loss) ||
      length(diagnostics$solve_scaling_loss) ||
      !is.null(diagnostics[["triangular_solve_error"]]) ||
      resolution$normalization_geometry_loss ||
      length(resolution$normalization_query_loss) ||
      length(resolution$unavailable_query_block))
    return(unavailable("recorded_loss"))

  # Geometry is used as a proposal. Response effects and gamma are not
  # used to certify the norm of the retained inverse or the residual.
  if (!identical(resolution$method, "qr"))
    return(unavailable("unsupported_geometry"))
  if (!.saraOlsR02ArithmeticSupported())
    return(unavailable("unsupported_arithmetic"))

  # This window keeps primary dot-product terms far from either binary64
  # boundary. The nonnegative R02 helpers enclose the subsequent bounds.
  lower <- 2^-200
  upper_limit <- 2^200
  interior <- function(x) {
    all(is.finite(x)) && all(x == 0 | (abs(x) >= lower & abs(x) <= upper_limit))
  }
  max_abs <- fit$scales$max_abs[J]
  l2 <- fit$scales$l2[J]
  if (!.saraOlsVector(b, r) ||
      !all(vapply(list(retained_design, y, b, max_abs, l2), interior, FALSE)))
    return(unavailable("outside_arithmetic_domain"))

  A <- sweep(retained_design, 2L, max_abs, "/")
  if (!interior(A) || any(retained_design != 0 & A == 0))
    return(unavailable("outside_arithmetic_domain"))
  A <- sweep(A, 2L, l2, "/")
  if (!interior(A) || any(retained_design != 0 & A == 0))
    return(unavailable("outside_arithmetic_domain"))

  # Two normal divisions. The power-of-two factor is exact on this domain.
  A_error <- (4 * .Machine$double.eps) * abs(A)
  upper <- .saraOlsR02Upper
  roundoff <- .saraOlsR02Roundoff
  norm <- .saraOlsR02Norm

  axes <- matrix(0, n, r)
  diag(axes) <- 1
  R <- fit$triangular
  Q <- tryCatch(qr.qy(fit$qr, axes), error = function(e) NULL)
  if (is.null(Q) || !interior(R) || !interior(Q))
    return(unavailable("inverse_uncertified"))
  W <- tryCatch(backsolve(R, t(Q)), error = function(e) NULL)
  if (is.null(W) || !interior(W))
    return(unavailable("inverse_uncertified"))
  rm(axes, Q)

  I <- diag(r)
  WA <- W %*% A
  inverse_error <- upper(
    abs(I - WA) +
      roundoff(2 * n + 8) * .saraOlsR02PositiveMatmul(abs(W), abs(A)) +
      .saraOlsR02PositiveMatmul(abs(W), A_error) +
      roundoff(4) * (I + abs(WA)), 4 * r + 16
  )
  rho <- norm(inverse_error)
  if (!is.finite(rho) || rho > 0.5)
    return(unavailable("inverse_uncertified"))
  K <- upper(norm(W) / .saraOlsR02LowerOneMinus(rho))
  if (!is.finite(K) || K <= 0)
    return(unavailable("inverse_uncertified"))

  xb <- drop(retained_design %*% b)
  center <- y - xb
  if (!interior(xb) || !interior(center))
    return(unavailable("outside_arithmetic_domain"))
  formation_error <- upper(
    roundoff(2 * r + 8) * drop(.saraOlsR02PositiveMatmul(abs(retained_design), abs(b))) +
      roundoff(4) * (abs(y) + abs(xb)), 4 * r + 16
  )
  delta <- norm(formation_error)

  cross <- drop(crossprod(A, center))
  cross_error <- upper(
    roundoff(2 * n + 8) * drop(.saraOlsR02PositiveCrossprod(abs(A), abs(center))) +
      drop(.saraOlsR02PositiveCrossprod(A_error, abs(center))), 4 * n + 16
  )
  eta <- .saraOlsR02PositiveProduct(K, norm(upper(abs(cross) + cross_error)))
  E <- .saraOlsR02PositiveSum(c(delta, eta))
  if (!is.finite(E) || E <= 0)
    return(unavailable("nonfinite_bound"))

  list(status = "evaluated", original_id = original_id, center = center,
       error_bound = E, delta = delta, eta = eta,
       inverse_residual_bound = rho, inverse_norm_bound = K,
       estimated_bytes = reserve)
}

.saraOlsResidualRows <- function(fit, work) {
  center <- work$center
  E <- work$error_bound
  ordinary <- fit$availability$residuals
  n <- fit$n

  # The center already uses the original response units. No restoration
  # or rounding cell at a representability boundary is needed here.
  testable <- abs(center) > 2^-200 & abs(center) < 2^200
  ratio <- rep(Inf, n)
  ratio[testable] <- .saraOlsR02Upper(16 * E / abs(center[testable]))
  certified <- is.finite(ratio) & ratio < 1
  recover <- certified & ordinary$status == "precision_insufficient"
  status <- rep("not_available", n)
  status[ordinary$status == "ok"] <- "ordinary"
  status[ordinary$status == "precision_insufficient"] <- "precision_insufficient"
  status[recover] <- "ok"
  value <- rep(NA_real_, n)
  value[recover] <- center[recover]

  list(status = "evaluated", original_id = work$original_id,
       value = value, value_status = status, certified = certified,
       decision_ratio = ratio, error_bound = E, delta = work$delta, eta = work$eta,
       inverse_residual_bound = work$inverse_residual_bound,
       inverse_norm_bound = work$inverse_norm_bound,
       estimated_bytes = work$estimated_bytes)
}
