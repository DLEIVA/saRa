# Exact recovery on the retained space for small, signed dyadic axes.
# Column and response units stay in the exponents. The QR still determines
# the effective columns and whether queries on those columns are admissible.
.saraInferenceOrthogonal <- function(fit, byte_budget, geometry = NULL) {
  n <- fit$n
  r <- fit$rank
  if (fit$row_space != "full" || r == 0L || r > 8L || n > 256L ||
      !.saraOlsR02ArithmeticSupported() ||
      any(fit$diagnostics$normalization_loss) ||
      fit$resolution$normalization_geometry_loss)
    return(NULL)

  # Reserve expansion work for one pass, including residuals and their
  # squared terms. Use only the caller's remaining workspace.
  bytes <- 65536 + n * (4096 + 1024 * r)
  if (byte_budget < bytes)
    return(NULL)

  y <- .saraOlsParts(fit$y, 0)
  active <- y$mantissa != 0
  # Bound the number of terms in each residual and its square. At this
  # span all inputs to the expansion can be aligned on a normal lattice.
  if (any(active) && diff(range(y$exponent[active])) > 128)
    return(NULL)

  A <- fit$comparison_basis$design
  signs <- sign(A)
  powers <- numeric(r)
  counts <- colSums(signs != 0)
  count_parts <- .saraOlsParts(counts, 0)
  if (any(count_parts$mantissa != 1))
    return(NULL)

  for (j in seq_len(r)) {
    peak <- max(abs(A[, j]))
    part <- .saraOlsParts(peak, 0)
    if (part$mantissa != 1 || any(A[, j] != signs[, j] * peak))
      return(NULL)
    powers[j] <- part$exponent
    # Each signed dot is an exact integer sum on this bounded domain.
    for (i in seq_len(j - 1L)) {
      if (sum(signs[, i] * signs[, j]) != 0)
        return(NULL)
    }
  }

  if (is.null(geometry))
    geometry <- .saraCovarianceGeometry(fit)
  # With these axes a changed sign or support is separated from the
  # normalized column by at least 1/sqrt(n). Require reconstruction at
  # the scale of QR arithmetic before using the exact discrete identity.
  if (!is.null(geometry$reason) || is.null(geometry$discrepancy) ||
      geometry$discrepancy > 8 * geometry$roundoff * (r + 1)^2)
    return(NULL)

  coefficients <- lapply(seq_len(r), function(j) {
    .saraOlsCompactExpansion(y$mantissa * signs[, j],
                              y$exponent - count_parts$exponent[j])
  })
  list(signs = signs, powers = powers, response = y,
       coefficients = coefficients, bytes = bytes)
}

.saraInferenceOrthogonalResiduals <- function(projection) {
  signs <- projection$signs
  coefficients <- .saraOlsJoinTerms(projection$coefficients)
  indices <- rep(seq_len(ncol(signs)), lengths(lapply(projection$coefficients, `[[`, "mantissa")))
  y <- projection$response
  lapply(seq_len(nrow(signs)), function(i) {
    .saraOlsCompactExpansion(c(y$mantissa[i], -signs[i, indices] * coefficients$mantissa),
                              c(y$exponent[i], coefficients$exponent))
  })
}

.saraInferenceOrthogonalEnergy <- function(fit, byte_budget) {
  projection <- .saraInferenceOrthogonal(fit, byte_budget)
  if (is.null(projection))
    return(NULL)
  residuals <- .saraInferenceOrthogonalResiduals(projection)
  squares <- .saraOlsJoinTerms(lapply(residuals, function(terms)
    .saraOlsMultiplyExpansions(terms, terms)))
  energy <- .saraOlsCompactExpansion(squares$mantissa, squares$exponent)
  list(interval = .saraRobustExpansionBounds(energy),
       exact = energy, bytes = projection$bytes)
}

.saraInferenceNarrowEnergy <- function(fit, previous, byte_budget) {
  recovered <- .saraInferenceOrthogonalEnergy(fit, byte_budget)
  if (!is.null(recovered) && recovered$interval$lower$mantissa > 0 &&
      !.saraRobustLess(recovered$interval$lower, previous$lower) &&
      !.saraRobustLess(previous$upper, recovered$interval$upper))
    recovered
}

.saraInferenceOrthogonalPoint <- function(fit, contrast, null, byte_budget, geometry) {
  projection <- .saraInferenceOrthogonal(fit, byte_budget, geometry)
  if (is.null(projection))
    return(NULL)
  query <- .saraOlsParts(contrast[fit$retained], -projection$powers)
  terms <- .saraOlsJoinTerms(lapply(seq_along(projection$coefficients), function(j)
    .saraOlsMultiplyExpansions(projection$coefficients[[j]], lapply(query, `[`, j))))
  estimate <- .saraOlsCompactExpansion(terms$mantissa, terms$exponent)
  difference <- .saraOlsComparisonSum(estimate, .saraOlsParts(null, 0), -1, expansion = TRUE)
  report <- function(terms) {
    result <- .saraInferenceReport(.saraRobustExpansionBounds(terms))
    result$source <- "exact_orthogonal_projection"
    result
  }
  list(estimate = report(estimate), difference = report(difference))
}

# Compare exact expansion terms to the stored endpoints without changing
# their binary64 rounding cells or materializing an energy.
.saraInferenceContainsTerms <- function(interval, terms) {
  !is.null(interval) &&
    .saraOlsComparisonSum(terms, interval$lower, -1)$mantissa >= 0 &&
    .saraOlsComparisonSum(interval$upper, terms, -1)$mantissa >= 0
}
