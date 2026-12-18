.saraRegressionCompare <- function(
    reduced, full, exact_nesting_budget = 0) {
  if (missing(reduced) || !.saraOlsIsFit(reduced, comparison = TRUE))
    return(.saraRegressionInvalid("invalid_fit", "reduced"))
  if (missing(full) || !.saraOlsIsFit(full, comparison = TRUE))
    return(.saraRegressionInvalid("invalid_fit", "full"))
  ineligible <- list(nested = NA, delta_rss = NA_real_, delta_status = "not_available",
                     hierarchical_numerator_eligible = FALSE, hierarchical_eligible = FALSE)
  if (reduced$status != "ok" || full$status != "ok")
    return(c(list(status = "no_fit", code = "no_fit"), ineligible))
  if (reduced$n != full$n ||
      is.character(reduced$original_id) != is.character(full$original_id) ||
      !identical(match(reduced$original_id, full$original_id), seq_len(full$n)))
    return(c(list(status = "incompatible", code = "sample_mismatch"), ineligible))
  if (!identical(reduced$y, full$y))
    return(c(list(status = "incompatible", code = "response_mismatch"), ineligible))

  # D65 uses the ordinary energy and its existing scaled representation.
  reduced <- .saraOlsOrdinaryEnergy(reduced)
  full <- .saraOlsOrdinaryEnergy(full)

  residual_basis <- full$inference_basis
  residual_status <- if (full$df_residual == 0L) "no_residual_df" else
    if (isTRUE(residual_basis$residual_zero)) "perfect_fit" else residual_basis$status
  comparison <- list(rank_reduced = reduced$rank, rank_full = full$rank,
                     df_incremental = full$rank - reduced$rank,
                     df_residual = full$df_residual, residual_status = residual_status,
                     full_inference_basis = residual_basis,
                     rss = c(reduced = reduced$rss, full = full$rss),
                     rss_difference_raw = reduced$rss - full$rss,
                     nesting_tolerance = full$tolerance,
                     relative_rss_budget = 64 * .Machine$double.eps * max(1L, full$n, full$rank))
  response_energy <- .saraOlsSquareParts(.saraOlsSumSquares(full$y), 0)
  rr <- .saraOlsFitRssParts(reduced)
  rf <- .saraOlsFitRssParts(full)
  raw <- .saraOlsSumBinary(c(rr$mantissa, -rf$mantissa), c(rr$exponent, rf$exponent))
  comparison$rss_difference_scaled <- raw
  comparison$rss_raw_negative <- comparison$rss_difference_raw < 0
  comparison$rss_scaled_negative <- raw$mantissa < 0

  comparison$hierarchical_eligible <- FALSE
  comparison$hierarchical_numerator_eligible <- FALSE
  comparison$residual_denominator_available <- full$df_residual > 0L &&
    full$availability$sigma2$status == "ok" && full$sigma2 > 0
  comparison$rss_resolution <- c(reduced = reduced$resolution$rss, full = full$resolution$rss)
  comparison$rss_availability <- list(reduced = reduced$availability$rss, full = full$availability$rss)
  comparison$residual_variance_availability <- full$availability$sigma2
  loss_fields <- c("response_scaling_loss", "response_transform_loss", "solve_scaling_loss",
                   "normalization_loss")
  comparison$fit_losses <- list(reduced = reduced$diagnostics[loss_fields],
                                full = full$diagnostics[loss_fields])
  comparison$delta_rss <- NA_real_
  comparison$delta_status <- "not_available"

  if (reduced$resolution$normalization_geometry_loss || full$resolution$normalization_geometry_loss)
    return(c(list(status = "not_available", code = "precision_insufficient", nested = NA,
                  delta_reason = "normalization_geometry_loss"), comparison))

  geometry <- tryCatch(.saraOlsNesting(reduced, full), error = identity)
  if (inherits(geometry, "error"))
    return(c(list(status = "numerical_failure", code = "nesting_failure",
                  nested = NA, detail = conditionMessage(geometry)), comparison))

  comparison$nesting_distance <- geometry$distance
  comparison$nesting_margin <- full$tolerance - geometry$distance
  comparison$nested <- comparison$df_incremental >= 0L && comparison$nesting_margin >= 0
  if (!comparison$nested) {
    code <- if (comparison$df_incremental < 0L) "negative_rank_increment" else "not_nested"
    return(c(list(status = "not_nested", code = code, delta_reason = code), comparison))
  }

  certified <- tryCatch(.saraOlsComparisonGeometry(
    reduced, full, geometry, response_energy,
    exact_nesting_budget=exact_nesting_budget),
                        error = identity)
  if (inherits(certified, "error"))
    return(c(list(status = "numerical_failure", code = "increment_failure",
                  detail = conditionMessage(certified)), comparison))

  gain <- .saraOlsGain(certified$amplitude, certified$error, certified$energy, certified$terms,
                       certified$ratios)
  correction <- certified$correction
  effective <- .saraOlsAddCorrection(gain, correction)
  comparison$comparison_method <- certified$method
  comparison$nesting_status <- certified$nesting

  if (!is.null(certified$exact_nesting_certificate))
    comparison$exact_nesting_certificate <-
      certified$exact_nesting_certificate
  comparison$geometry_amplitude <- list(value = certified$amplitude, error = certified$error)
  comparison$geometry_bounds <- gain$bounds
  comparison$geometry_resolution <- gain$resolution
  comparison$geometry_status <- gain$result$status
  comparison$geometry_reason <- gain$result$reason
  comparison$geometry_rss <- gain$result$value
  comparison$rss_increment_geometry <- gain$energy
  comparison$rss_correction_bounds <- correction$bounds
  comparison$rss_correction_parts <- correction$center
  comparison$rss_correction <- correction$result$value
  comparison$rss_correction_status <- correction$result$status
  comparison$rss_correction_reason <- correction$result$reason
  comparison$rss_difference_effective_bounds <- effective$bounds
  comparison$rss_difference_effective_parts <- effective$center
  comparison$rss_difference_effective <- effective$result$value
  comparison$rss_difference_effective_status <- effective$result$status
  comparison$rss_difference_effective_reason <- effective$result$reason
  comparison$correction_relevance <- .saraOlsCorrectionRelevance(gain, correction, effective)

  # The old RSS budget still checks arithmetic. An uncertain fit supplies
  # diagnostic parts only, and an established geometric displacement belongs
  # in the effective interval before it is compared with the raw difference.
  trusted_rss <- c("resolved", "certified_zero")
  losses <- c(reduced$diagnostics$response_transform_loss, full$diagnostics$response_transform_loss,
              reduced$diagnostics$response_scaling_loss, full$diagnostics$response_scaling_loss)
  raw_available <- all(comparison$rss_resolution %in% trusted_rss) && !length(losses)
  gap <- .saraOlsComparisonSum(raw, effective$center, -1)
  comparison$rss_relative_discrepancy <- .saraOlsRelative(abs(gap$mantissa), gap$exponent,
                                                          response_energy)
  distance <- .saraOlsIntervalDistance(raw, effective$bounds)
  relative_distance <- .saraOlsRelative(distance$mantissa, distance$exponent, response_energy)
  comparison$rss_relative_interval_distance <- relative_distance
  arithmetic_failure <- raw_available && relative_distance > comparison$relative_rss_budget
  comparison$rss_arithmetic_status <- if (!raw_available) "diagnostic_only" else
    if (arithmetic_failure) "outside_budget" else "compatible_with_budget"
  comparison$rss_negative_roundoff <- raw_available && raw$mantissa < 0 &&
    !arithmetic_failure && certified$nesting == "exact" && gain$resolution != "precision_insufficient"

  if (arithmetic_failure) {
    code <- if (raw$mantissa < 0) "rss_increase" else "rss_discrepancy"
    return(c(list(status = "numerical_failure", code = code, delta_reason = code), comparison))
  }
  if (certified$nesting != "exact")
    return(c(list(status = "not_available", code = "approximate_nesting",
                  delta_reason = comparison$correction_relevance), comparison))

  comparison$delta_rss <- gain$result$value
  comparison$delta_status <- gain$result$status
  comparison$delta_reason <- gain$result$reason
  comparison$hierarchical_numerator_eligible <- comparison$df_incremental > 0L &&
    identical(gain$result$status, "ok")
  comparison$hierarchical_eligible <- comparison$hierarchical_numerator_eligible &&
    comparison$residual_denominator_available
  if (gain$resolution == "precision_insufficient" ||
      identical(gain$result$reason, "representation_uncertain"))
    return(c(list(status = "not_available", code = gain$result$reason), comparison))
  code <- if (comparison$df_incremental == 0L) "zero_rank_increment" else
    if (comparison$rss_negative_roundoff) "rss_roundoff" else "ok"
  c(list(status = "ok", code = code), comparison)
}

.saraOlsFitRssParts <- function(fit) {
  if (!is.null(fit$scaled$rss_parts))
    return(fit$scaled$rss_parts)
  .saraOlsSquareParts(list(scale = fit$scaled$rss_scale, sum = fit$scaled$rss_sumsq),
                      fit$scaled$response_exponent)
}

.saraOlsSquareParts <- function(sumsq, exponent) {
  scale <- .saraOlsBinary(sumsq$scale)
  .saraOlsParts(scale$mantissa^2 * sumsq$sum, 2 * (scale$exponent + exponent))
}

.saraOlsNesting <- function(reduced, full) {
  if (reduced$rank == 0L)
    return(list(distance = 0, overlap = NULL))
  if (full$rank == 0L)
    return(list(distance = 1, overlap = NULL))

  q_reduced <- qr.qy(reduced$qr, .saraOlsAxes(reduced$n, seq_len(reduced$rank)))
  coordinates <- qr.qty(full$qr, q_reduced)
  keep <- seq_len(full$rank)
  # Singular values here give an operator norm only. Both numerical ranks
  # and the spaces are those already selected by the two effective QRs.
  distance <- if (full$rank == full$n) 0 else
    svd(coordinates[-keep, , drop = FALSE], nu = 0L, nv = 0L)$d[1L]
  list(distance = distance, overlap = coordinates[keep, , drop = FALSE])
}

.saraOlsAxes <- function(n, coordinates) {
  axes <- matrix(0, n, length(coordinates))
  axes[cbind(coordinates, seq_along(coordinates))] <- 1
  axes
}


.saraOlsComparisonGeometry <- function(
    reduced, full, geometry, energy,
    exact_nesting_budget = 0) {

  recovery <- new.env(parent=emptyenv())

  result <- .saraOlsComparisonGeometryCore(
    reduced, full, geometry, energy,
    exact_nesting_budget=exact_nesting_budget,
    recovery=recovery
  )

  if (!is.null(recovery$certificate))
    result$exact_nesting_certificate <-
      recovery$certificate

  result
}

.saraOlsComparisonGeometryCore <- function(
    reduced, full, geometry, energy,
    exact_nesting_budget = 0,
    recovery = NULL) {
  A <- reduced$comparison_basis$design
  C <- full$comparison_basis$design
  full_rows <- rowSums(C != 0) > 0L
  reduced_rows <- rowSums(A != 0) > 0L
  if (full$rank == full$n)
    full_rows[] <- TRUE
  coordinate_full <- sum(full_rows) == full$rank
  exact <- coordinate_full && !any(reduced_rows & !full_rows)
  shared <- integer()
  if (!exact) {
    shared <- .saraOlsSharedColumns(A, C)
    exact <- length(shared) == ncol(A)
  }
  # Recovery is optional and cannot relax QR admission.
  if (!exact && !coordinate_full &&
      exact_nesting_budget > 0) {

    algebraic <- .saraD65BoundedNesting(
      reduced, full,
      byte_budget = exact_nesting_budget
    )

    if (!is.null(recovery))
      recovery$certificate <- algebraic

    if (isTRUE(algebraic$exact))
      exact <- TRUE
  }

  nesting <- if (exact) "exact" else if (coordinate_full) "approximate" else "unverified"
  zero <- .saraOlsParts(0, 0)
  correction <- .saraOlsSignedQuantity(zero, zero)
  if (energy$mantissa == 0 || (exact && ncol(A) == ncol(C)))
    return(list(amplitude = zero, error = zero, energy = zero, correction = correction,
                nesting = nesting, method = "identity"))

  y <- .saraOlsParts(full$y, 0)
  if (coordinate_full && exact && sum(reduced_rows) == reduced$rank) {
    energy <- .saraOlsCoordinateEnergy(full_rows & !reduced_rows, y)
    return(c(.saraOlsCollectGain(list(energy)),
             list(correction = correction, nesting = nesting, method = "coordinate_expansion")))
  }
  if (coordinate_full && all(rowSums(A[full_rows, , drop = FALSE] != 0) <= 1L)) {
    result <- .saraOlsCoordinateIncrement(A, full_rows, y, exact)
    if (!is.null(result)) {
      if (is.null(result$correction)) {
        verified <- .saraOlsVerifyIncrement(reduced, full, geometry, energy, exact)
        result$correction <- .saraOlsSignedQuantity(zero,
          .saraOlsParts(verified$distance_bound * energy$mantissa, energy$exponent))
      }
      return(c(result, list(nesting = nesting, method = "coordinate_expansion")))
    }
  }

  if (exact && (ncol(A) == 0L || length(shared) == ncol(A))) {
    increment <- C[, setdiff(seq_len(ncol(C)), shared), drop = FALSE]
    orthogonal <- .saraOlsOrthogonalIncrement(A, increment, y)
    if (!is.null(orthogonal))
      return(c(orthogonal, list(correction = correction, nesting = nesting,
                                method = "orthogonal_expansion")))
  }

  certificate <- full$scaled$beta_certificate
  if (exact && !is.null(certificate) && length(shared) == ncol(A)) {
    active <- which(certificate$mantissa[full$retained] != 0)
    if (all(active %in% shared))
      return(list(amplitude = zero, error = zero, energy = zero, correction = correction,
                  nesting = nesting, method = "exact_projection"))
  }

  verified <- .saraOlsVerifyIncrement(reduced, full, geometry, energy, exact)
  if (exact && ncol(A) == 1L && ncol(C) == 2L && length(shared) == 1L &&
      max(abs(full$y)) < .Machine$double.xmin && .saraOlsZeroIncrement(A, C[, -shared], y))
    return(list(amplitude = zero, error = zero, energy = zero, correction = correction,
                nesting = nesting, method = "orthogonal_expansion"))
  if (!exact) {
    if (ncol(A) == 1L && ncol(C) == 1L) {
      r <- .saraOlsDirectionTerms(.saraOlsParts(A[, 1L], 0), y)
      f <- .saraOlsDirectionTerms(.saraOlsParts(C[, 1L], 0), y)
      numerator <- .saraOlsComparisonSum(
        .saraOlsMultiplyExpansions(f$square, r$norm),
        .saraOlsMultiplyExpansions(r$square, f$norm), -1, expansion = TRUE)
      b <- .saraOlsEnergyTerm(numerator, .saraOlsMultiplyExpansions(f$norm, r$norm))
      correction <- .saraOlsCollectCorrection(list(b))
      nesting <- "approximate"
    } else {
      correction <- .saraOlsSignedQuantity(zero,
        .saraOlsParts(verified$distance_bound * energy$mantissa, energy$exponent))
    }
  }
  c(verified[c("amplitude", "error")], list(correction = correction, nesting = nesting,
                                           method = "verified_qr"))
}

# A rounded QR dot product cannot prove zero for a subnormal response.
# With one shared axis a, test y'[(a'a)x - (a'x)a] without division.
.saraOlsZeroIncrement <- function(A, increment, y) {
  a <- .saraOlsParts(as.double(A), 0)
  x <- .saraOlsParts(increment, 0)
  left <- .saraOlsMultiplyExpansions(.saraOlsProductExpansion(a, a),
                                     .saraOlsProductExpansion(x, y))
  right <- .saraOlsMultiplyExpansions(.saraOlsProductExpansion(a, x),
                                      .saraOlsProductExpansion(a, y))
  !length(.saraOlsComparisonSum(left, right, -1, expansion = TRUE)$mantissa)
}

.saraOlsSharedColumns <- function(A, C) {
  matches <- integer(ncol(A))
  for (j in seq_len(ncol(A))) {
    a <- A[, j]
    for (k in setdiff(seq_len(ncol(C)), matches)) {
      c <- C[, k]
      if (all(a == c) || all(a == -c)) {
        matches[j] <- k
        break
      }
      rows <- which(a != 0)
      if (length(rows) == 0L || any((a != 0) != (c != 0)))
        next
      x <- .saraOlsParts(a[rows], 0)
      y <- .saraOlsParts(c[rows], 0)
      # Proportionality is certified by equal exact cross products.
      left <- .saraOlsProductTerms(x, lapply(y, "[", 1L))
      right <- .saraOlsProductTerms(y, lapply(x, "[", 1L))
      if (identical(.saraOlsParts(left$mantissa, left$exponent),
                    .saraOlsParts(right$mantissa, right$exponent))) {
        matches[j] <- k
        break
      }
    }
    if (matches[j] == 0L)
      return(integer())
  }
  matches
}

.saraOlsOrthogonalIncrement <- function(reduced, increment, y) {
  design <- cbind(reduced, increment)
  # A cheap screen avoids expanding products for ordinary correlated designs.
  # Only the exact dot products below can certify orthogonality.
  scale <- apply(abs(design), 2L, max)
  ordinary <- crossprod(sweep(design, 2L, scale, "/"),
                        sweep(increment, 2L, tail(scale, ncol(increment)), "/"))
  ordinary[cbind(ncol(reduced) + seq_len(ncol(increment)), seq_len(ncol(increment)))] <- 0
  if (any(abs(ordinary) > .saraOlsRoundoff(4 * nrow(design) + 12) * nrow(design)))
    return(NULL)

  columns <- lapply(seq_len(ncol(increment)), function(j) .saraOlsParts(increment[, j], 0))
  previous <- lapply(seq_len(ncol(reduced)), function(j) .saraOlsParts(reduced[, j], 0))
  terms <- vector("list", length(columns))
  for (j in seq_along(columns)) {
    x <- columns[[j]]
    for (column in previous) {
      if (length(.saraOlsProductExpansion(x, column)$mantissa))
        return(NULL)
    }
    previous[[length(previous) + 1L]] <- x
    direction <- .saraOlsDirectionTerms(x, y)
    terms[[j]] <- .saraOlsEnergyTerm(direction$square, direction$norm)
  }
  .saraOlsCollectGain(terms)
}

.saraOlsCoordinateIncrement <- function(A, inside, y, exact) {
  # For a coordinate full space, projecting a reduced column just selects rows.
  # Disjoint supports make these restrictions orthogonal without a computed QR.
  terms <- list()
  corrections <- list()
  outside <- !inside
  resolve_correction <- !exact && all(rowSums(A[outside, , drop = FALSE] != 0) <= 1L)
  for (j in seq_len(ncol(A))) {
    rows <- inside & A[, j] != 0
    if (!any(rows))
      return(NULL)
    x <- .saraOlsParts(A[rows, j], 0)
    yi <- lapply(y, "[", rows)
    d <- .saraOlsDirectionTerms(x, yi)
    if (sum(rows) > 1L) {
      denominator <- .saraOlsMultiplyExpansions(d$norm, d$norm)
      for (i in seq_along(yi$mantissa)) {
        left <- .saraOlsProductExpansion(d$norm, lapply(yi, "[", i))
        right <- .saraOlsProductExpansion(d$dot, lapply(x, "[", i))
        e <- .saraOlsComparisonSum(left, right, -1, expansion = TRUE)
        terms[[length(terms) + 1L]] <- .saraOlsEnergyTerm(
          .saraOlsMultiplyExpansions(e, e), denominator)
      }
    }
    if (resolve_correction) {
      o <- .saraOlsDirectionTerms(.saraOlsParts(A[outside, j], 0), lapply(y, "[", outside))
      # b = S_i²/D_i - (S_i+S_o)²/(D_i+D_o).
      # Form the numerator without subtracting nearly equal energies.
      cross <- .saraOlsMultiplyExpansions(d$dot, o$dot)
      cross$exponent <- cross$exponent + 1
      numerator <- .saraOlsComparisonSum(
        .saraOlsMultiplyExpansions(d$square, o$norm),
        .saraOlsMultiplyExpansions(d$norm, .saraOlsComparisonSum(cross, o$square, expansion = TRUE)),
        -1, expansion = TRUE)
      denominator <- .saraOlsMultiplyExpansions(d$norm,
        .saraOlsComparisonSum(d$norm, o$norm, expansion = TRUE))
      corrections[[j]] <- .saraOlsEnergyTerm(numerator, denominator)
    }
  }
  free <- inside & rowSums(A != 0) == 0L
  terms[[length(terms) + 1L]] <- .saraOlsCoordinateEnergy(free, y)
  correction <- if (exact || resolve_correction) .saraOlsCollectCorrection(corrections) else NULL
  c(.saraOlsCollectGain(terms), list(correction = correction))
}

.saraOlsCoordinateEnergy <- function(rows, y) {
  value <- lapply(y, "[", rows & y$mantissa != 0)
  .saraOlsEnergyTerm(.saraOlsProductExpansion(value, value))
}

.saraOlsDirectionTerms <- function(x, y) {
  dot <- .saraOlsProductExpansion(x, y)
  list(dot = dot, square = .saraOlsMultiplyExpansions(dot, dot),
       norm = .saraOlsProductExpansion(x, x))
}

.saraOlsEnergyTerm <- function(numerator, divisor = .saraOlsParts(1, 0)) {
  rounded <- .saraOlsTermTotal(numerator)
  denominator <- .saraOlsTermTotal(divisor)
  exact <- NULL
  if (!length(numerator$mantissa) || (length(divisor$mantissa) == 1L && divisor$mantissa == 1)) {
    exact <- numerator
    exact$exponent <- exact$exponent - denominator$exponent
  }
  list(center = .saraOlsParts(rounded$mantissa / denominator$mantissa,
                               rounded$exponent - denominator$exponent), exact = exact,
       top = numerator, bottom = divisor)
}

.saraOlsCollectGain <- function(terms) {
  centers <- .saraOlsJoinTerms(lapply(terms, "[[", "center"))
  energy <- .saraOlsTermTotal(centers)
  exact <- NULL
  if (all(!vapply(lapply(terms, "[[", "exact"), is.null, logical(1L))))
    exact <- .saraOlsJoinTerms(lapply(terms, "[[", "exact"))
  half <- floor(energy$exponent / 2)
  amplitude <- .saraOlsParts(sqrt(energy$mantissa * 2^(energy$exponent - 2*half)), half)
  list(amplitude = amplitude, error = .saraOlsParts(16 * .Machine$double.eps * amplitude$mantissa,
                                                    amplitude$exponent),
       energy = energy, terms = exact, ratios = terms)
}

.saraOlsCollectCorrection <- function(terms) {
  if (!length(terms)) {
    zero <- .saraOlsParts(0, 0)
    return(.saraOlsSignedQuantity(zero, zero))
  }
  centers <- .saraOlsJoinTerms(lapply(terms, "[[", "center"))
  signed <- .saraOlsTermTotal(centers)
  magnitude <- .saraOlsTermTotal(list(mantissa = abs(centers$mantissa), exponent = centers$exponent))
  .saraOlsSignedQuantity(signed,
    .saraOlsParts(32 * .Machine$double.eps * magnitude$mantissa, magnitude$exponent),
    ratios = terms)
}

.saraOlsVerifyIncrement <- function(reduced, full, geometry, energy, exact) {
  n <- full$n
  r <- full$rank
  s <- reduced$rank
  roundoff <- .saraOlsRoundoff(8 * max(n, r) + 32)
  # Floor for subnormal operations on the original-scale bases. For y the
  # equivalent floor is in the common binary scale chosen below.
  floor_error <- 8 * n * max(1L, r) * .Machine$double.xmin
  C <- qr.qy(full$qr, .saraOlsAxes(n, seq_len(r)))
  A <- if (s > 0L) qr.qy(reduced$qr, .saraOlsAxes(n, seq_len(s))) else matrix(0, n, 0)
  c_error <- if (r == n) 0 else full$comparison_basis$projector_bound
  a_error <- reduced$comparison_basis$projector_bound
  c_norm <- .saraOlsNorm(C)
  a_norm <- .saraOlsNorm(A)
  distance <- 0
  if (!exact) {
    outside <- A - C %*% crossprod(C, A)
    # ||(I-Pc)Pr|| <= ||(I-Pc) A|| ||A|| + ||Pr-AA'||.
    distance <- min(1, (1 + roundoff) * (.saraOlsNorm(outside) +
      (c_error + roundoff * (1 + c_norm^2)) * a_norm + floor_error) * a_norm + a_error)
  }
  zero <- .saraOlsParts(0, 0)
  if (s == r && distance < 1)
    return(list(amplitude = zero, error = zero, distance_bound = distance))

  response <- .saraOlsParts(full$y, 0)
  active <- response$mantissa != 0
  power <- max(response$exponent[active])
  # Zero has a placeholder exponent. Its scale factor could overflow
  # when every active entry is subnormal. Only scale active mantissas.
  v <- numeric(n)
  v[active] <- response$mantissa[active] * 2^(response$exponent[active] - power)
  if (any(!is.finite(v)) || max(abs(v)) < 1 || max(abs(v)) >= 2 ||
      any(sign(v[v != 0]) != sign(full$y[v != 0])))
    return(list(amplitude = zero, error = .saraOlsParts(n, power + 1),
                distance_bound = distance))
  v_norm <- .saraOlsNorm(v)
  broad <- list(amplitude = zero, error = .saraOlsParts((1 + roundoff)*v_norm + floor_error, power),
                distance_bound = distance)
  if (distance >= 1)
    return(broad)

  increment <- seq.int(s + 1L, r)
  axes <- .saraOlsAxes(r, increment)
  if (s > 0L)
    axes <- qr.qy(qr(geometry$overlap, LAPACK = TRUE), axes)
  W <- C %*% axes
  w_norm <- .saraOlsNorm(W)
  orthogonal <- .saraOlsNorm(crossprod(W) - diag(length(increment))) +
    roundoff * (w_norm^2 + 1) + floor_error
  if (orthogonal >= 1)
    return(broad)

  # Verify that W lies in C and is orthogonal to the projected A. If V is
  # the normalized projection of A, ||P_V W|| is bounded by the leakage
  # into A plus the leakage out of C, divided by cos(theta_max).
  c_leak <- if (r == n) 0 else .saraOlsNorm(W - C %*% crossprod(C, W)) +
    (c_error + roundoff * (1 + c_norm^2)) * w_norm + floor_error
  a_leak <- if (s == 0L) 0 else
    (.saraOlsNorm(crossprod(A, W)) + roundoff * a_norm * w_norm) * a_norm +
      a_error * w_norm + floor_error
  projected_leak <- if (s == 0L) 0 else
    if (exact) a_leak else (a_leak + c_leak) / sqrt(1 - distance^2)
  # Polar normalization changes W by at most orthogonal; aligning the
  # resulting basis to the target costs at most sqrt(2) sin(theta_max).
  alignment <- orthogonal + sqrt(2) * (c_leak + projected_leak) / sqrt(1 - orthogonal)
  z <- drop(crossprod(W, v))
  amplitude <- .saraOlsNorm(z)
  error <- (1 + roundoff) * (alignment * v_norm +
    roundoff * (w_norm * v_norm + amplitude) + floor_error)
  if (!is.finite(error))
    return(broad)
  list(amplitude = .saraOlsParts(amplitude, power), error = .saraOlsParts(error, power),
       distance_bound = distance)
}

.saraOlsComparisonSum <- function(a, b, sign = 1, expansion = FALSE) {
  mantissa <- c(a$mantissa, sign * b$mantissa)
  exponent <- c(a$exponent, b$exponent)
  if (expansion) .saraOlsCompactExpansion(mantissa, exponent) else .saraOlsSumBinary(mantissa, exponent)
}

.saraOlsRelative <- function(mantissa, exponent, denominator) {
  if (mantissa == 0) 0 else if (denominator$mantissa == 0) Inf else
    abs(mantissa / denominator$mantissa) * 2^(exponent - denominator$exponent)
}

.saraOlsComparisonSquare <- function(part) {
  .saraOlsParts(part$mantissa^2, 2 * part$exponent)
}

.saraOlsComparisonEndpoint <- function(a, b, direction) {
  values <- list(mantissa = c(a$mantissa, b$mantissa), exponent = c(a$exponent, b$exponent))
  guard <- .saraOlsTermTotal(list(mantissa = abs(values$mantissa), exponent = values$exponent))
  guard$mantissa <- direction * 16 * .Machine$double.eps * guard$mantissa
  .saraOlsComparisonSum(values, guard)
}

.saraOlsGain <- function(amplitude, error, energy, terms, ratios = NULL) {
  zero <- .saraOlsParts(0, 0)
  exact_zero <- amplitude$mantissa == 0 && error$mantissa == 0
  resolution <- if (exact_zero) "certified_zero" else
    if (amplitude$mantissa > 0 && .saraOlsRelative(error$mantissa, error$exponent, amplitude) < 1/32)
      "resolved" else "precision_insufficient"
  lower <- .saraOlsComparisonEndpoint(amplitude, list(mantissa = -error$mantissa,
                                                       exponent = error$exponent), -1)
  upper <- .saraOlsComparisonEndpoint(amplitude, error, 1)
  bounds <- list(lower = if (lower$mantissa > 0) .saraOlsComparisonSquare(lower) else zero,
                 upper = .saraOlsComparisonSquare(upper))
  if (is.null(energy))
    energy <- .saraOlsComparisonSquare(amplitude)
  result <- if (resolution == "precision_insufficient") .saraOlsComparisonUnavailable() else
    .saraOlsRepresentInterval(energy, bounds, terms, ratios)
  list(resolution = resolution, bounds = bounds, result = result, energy = energy,
       ratios = if (exact_zero) list() else ratios)
}

.saraOlsComparisonUnavailable <- function(reason = "precision_insufficient") {
  list(value = NA_real_, status = "not_available", reason = reason)
}

# Only build a common denominator when a subnormal cell needs proof.
# Each divisor is a positive squared norm or a product of such norms.
.saraOlsComparisonCell <- function(ratios) {
  top <- .saraOlsParts(0, 0)
  bottom <- .saraOlsParts(1, 0)
  for (term in ratios) {
    if (!length(term$top$mantissa))
      next
    if (identical(bottom, term$bottom)) {
      top <- .saraOlsComparisonSum(top, term$top, expansion = TRUE)
    } else {
      top <- .saraOlsComparisonSum(.saraOlsMultiplyExpansions(top, term$bottom),
                                   .saraOlsMultiplyExpansions(term$top, bottom), expansion = TRUE)
      bottom <- .saraOlsMultiplyExpansions(bottom, term$bottom)
    }
  }
  # The RSS boundary routine compares positive magnitudes to midpoints
  # by exact cross products. Restore the sign only after rounding.
  direction <- sign(.saraOlsTermTotal(top)$mantissa)
  top$mantissa <- direction * top$mantissa
  result <- .saraOlsBoundary(list(top = top, bottom = bottom), 1, NULL, NULL, NULL)
  result$value <- direction * result$value
  result
}

.saraOlsRepresentInterval <- function(center, bounds, exact = NULL, ratios = NULL) {
  if (!is.null(exact))
    return(.saraOlsRestoreTerms(exact))
  result <- .saraOlsRestoreTerms(center)
  left <- .saraOlsRestoreTerms(bounds$lower)
  right <- .saraOlsRestoreTerms(bounds$upper)
  fields <- c("status", "reason")
  if (!identical(left[fields], right[fields]) || !identical(left[fields], result[fields]))
    return(.saraOlsComparisonUnavailable("representation_uncertain"))
  # Two distinct subnormals have the same status and reason. A resolved
  # amplitude alone does not distinguish them, even at the normal boundary.
  if (result$status == "ok" && min(abs(c(left$value, right$value, result$value))) < .Machine$double.xmin &&
      (left$value != right$value || left$value != result$value)) {
    if (length(ratios))
      return(.saraOlsComparisonCell(ratios))
    return(.saraOlsComparisonUnavailable("representation_uncertain"))
  }
  result
}

.saraOlsSignedQuantity <- function(center, error, bounds = NULL, ratios = NULL) {
  if (is.null(bounds)) {
    if (error$mantissa == 0) {
      bounds <- list(lower = center, upper = center)
    } else {
      bounds <- list(lower = .saraOlsComparisonEndpoint(center,
                       list(mantissa = -error$mantissa, exponent = error$exponent), -1),
                     upper = .saraOlsComparisonEndpoint(center, error, 1))
    }
  }
  radius <- .saraOlsIntervalRadius(center, bounds)
  resolved <- (center$mantissa == 0 && radius$mantissa == 0) ||
    (center$mantissa != 0 && .saraOlsRelative(radius$mantissa, radius$exponent, center) < 1/16)
  list(center = center, bounds = bounds, ratios = ratios, result = if (resolved)
    .saraOlsRepresentInterval(center, bounds, ratios = ratios) else .saraOlsComparisonUnavailable())
}

.saraOlsAddCorrection <- function(gain, correction) {
  if (all(c(correction$bounds$lower$mantissa, correction$bounds$upper$mantissa) == 0))
    return(list(center = gain$energy, bounds = gain$bounds, result = gain$result))
  center <- .saraOlsComparisonSum(gain$energy, correction$center)
  bounds <- list(lower = .saraOlsComparisonEndpoint(gain$bounds$lower, correction$bounds$lower, -1),
                 upper = .saraOlsComparisonEndpoint(gain$bounds$upper, correction$bounds$upper, 1))
  # Never add rounded cells or treat a missing QR certificate as zero.
  ratios <- if (!is.null(gain$ratios) && !is.null(correction$ratios))
    c(gain$ratios, correction$ratios)
  .saraOlsSignedQuantity(center, NULL, bounds, ratios)
}

.saraOlsIntervalDistance <- function(point, bounds) {
  below <- .saraOlsComparisonSum(bounds$lower, point, -1)
  above <- .saraOlsComparisonSum(point, bounds$upper, -1)
  if (below$mantissa > 0) below else if (above$mantissa > 0) above else .saraOlsParts(0, 0)
}

.saraOlsIntervalRadius <- function(center, bounds) {
  left <- .saraOlsComparisonSum(center, bounds$lower, -1)
  right <- .saraOlsComparisonSum(bounds$upper, center, -1)
  if (.saraOlsComparisonSum(left, right, -1)$mantissa > 0) left else right
}

.saraOlsCorrectionRelevance <- function(gain, correction, effective) {
  bounds <- correction$bounds
  if (bounds$lower$mantissa == 0 && bounds$upper$mantissa == 0)
    return("certified_zero")
  if (gain$bounds$lower$mantissa > 0 && effective$bounds$upper$mantissa < 0)
    return("sign_reversal")
  nearest <- .saraOlsIntervalDistance(.saraOlsParts(0, 0), bounds)
  if (nearest$mantissa > 0 && .saraOlsComparisonSum(nearest, gain$bounds$upper, -1)$mantissa >= 0)
    return("dominates_gain")
  magnitude <- .saraOlsIntervalRadius(.saraOlsParts(0, 0), bounds)
  uncertainty <- .saraOlsIntervalRadius(gain$energy, gain$bounds)
  if (gain$resolution == "resolved" &&
      .saraOlsComparisonSum(magnitude, uncertainty, -1)$mantissa <= 0)
    return("within_gain_uncertainty")
  if (nearest$mantissa > 0) "nonzero" else "undetermined"
}
