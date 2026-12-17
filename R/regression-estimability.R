.saraOlsRowProjection <- function(direction, geometry) {
  switch(geometry$row_space,
         zero = numeric(length(direction)),
         full = direction,
         basis = drop(geometry$row_basis %*% crossprod(geometry$row_basis, direction)))
}

.saraOlsIdentify <- function(geometry, p, tolerance) {
  if (geometry$row_space == "full")
    return(rep(TRUE, p))
  identifiable <- rep(FALSE, p)
  if (geometry$row_space == "zero")
    return(identifiable)

  # A single component of the residual is a lower bound for its norm.
  # Evaluate the full residual only for unit vectors that can pass.
  possible <- which(abs(1 - rowSums(geometry$row_basis^2)) <= tolerance)
  for (j in possible) {
    direction <- numeric(p)
    direction[j] <- 1
    identifiable[j] <- .saraOlsNorm(direction - .saraOlsRowProjection(direction, geometry)) <=
      tolerance
  }
  identifiable
}

.saraRegressionEstimability <- function(fit, L) {
  if (missing(fit) || !.saraOlsIsFit(fit))
    return(.saraRegressionInvalid("invalid_fit", "fit"))
  if (missing(L))
    return(.saraRegressionInvalid("invalid_query", "L"))
  if (.saraRegressionVector(L, c("integer", "double")))
    L <- matrix(L, nrow = 1L)
  if (!is.matrix(L) || !identical(class(L), c("matrix", "array")) ||
      !typeof(L) %in% c("integer", "double"))
    return(.saraRegressionInvalid("invalid_query", "L"))
  if (ncol(L) != fit$p)
    return(.saraRegressionInvalid("dimension_mismatch", "L"))

  divisors <- if (fit$status == "ok" && fit$row_space == "basis" && nrow(L) > 0L)
    .saraOlsQueryDivisors(fit)
  rows <- lapply(seq_len(nrow(L)), function(i) {
    query <- L[i, ]
    if (any(!is.finite(query)))
      return(.saraOlsQueryResult("invalid_input"))
    if (fit$status != "ok")
      return(.saraOlsQueryResult("no_fit"))
    .saraOlsQueryRow(fit, query, divisors)
  })
  list(status = "ok", code = "ok", rows = rows)
}

.saraOlsValidQr <- function(fit, n, p, r) {
  q <- fit[["qr"]]
  if (!r)
    return(is.null(q))
  # LAPACK stores min(n,p) reflectors even when D62 retains fewer
  # columns. The native Q operations consume the packed representation.
  k <- min(n, p)
  if (typeof(q) != "list" || !identical(class(q), "qr") ||
      !identical(attr(q, "useLAPACK", exact = TRUE), TRUE) ||
      !identical(names(q), c("qr", "rank", "qraux", "pivot")) ||
      !identical(q$rank, k) || !identical(q$pivot, fit$pivot) ||
      !is.double(q$qr) || is.object(q$qr) || !.saraOlsMatrix(q$qr, n, p) ||
      !is.double(q$qraux) || !.saraOlsVector(q$qraux, k) ||
      any(q$qraux != 0 & (q$qraux < 1 | q$qraux > 2)) ||
      !.saraOlsMatrix(fit[["retained_rows"]], r, p))
    return(FALSE)
  rows <- q$qr[seq_len(r), , drop = FALSE]
  rows[lower.tri(rows)] <- 0
  # A zero LAPACK reflector has no stored tail. Other tails are
  # divided by a quantity at least as large as their Euclidean norm.
  for (j in seq_len(k)) {
    tail <- q$qr[seq_len(n) > j, j]
    if (any(abs(tail) > 1) || (q$qraux[j] == 0 && any(tail != 0)) ||
        (j == n && q$qraux[j] != 0))
      return(FALSE)
  }
  all(rows == fit$retained_rows) && all(rows[, seq_len(r), drop = FALSE] == fit$triangular)
}

.saraOlsIsFit <- function(fit, comparison = FALSE) {
  if (!is.list(fit) || length(fit[["status"]]) != 1L ||
      !fit[["status"]] %in% c("ok", "empty_sample", "numerical_failure") ||
      !.saraOlsSize(fit[["p"]]) || !.saraOlsSize(fit[["n"]]))
    return(FALSE)
  if (fit$status != "ok")
    return(TRUE)
  p <- fit$p
  n <- fit$n
  r <- fit[["rank"]]
  if (n == 0L || !.saraOlsSize(r) || r > min(n, p) || !.saraOlsSize(fit[["df_residual"]]) ||
      fit$df_residual != n - r || !.saraOlsVector(fit[["tolerance"]], 1L) ||
      fit$tolerance <= 0 || !.saraOlsIndices(fit[["pivot"]], p) ||
      !identical(sort.int(fit[["pivot"]], na.last = TRUE), seq_len(p)) ||
      !identical(fit[["retained"]], fit$pivot[seq_len(r)]) ||
      !identical(fit[["discarded"]], fit$pivot[seq_len(p) > r]))
    return(FALSE)

  scales <- fit[["scales"]]
  row_space <- if (r == 0L) "zero" else if (r == p) "full" else "basis"
  if (!is.list(scales) || !.saraOlsVector(scales[["max_abs"]], p) ||
      !.saraOlsVector(scales[["l2"]], p) ||
      any(scales$max_abs <= 0 | scales$l2 <= 0) ||
      !identical(fit[["row_space"]], row_space) ||
      (row_space == "basis" && !.saraOlsMatrix(fit[["row_basis"]], p, r)) ||
      !.saraOlsMatrix(fit[["triangular"]], r, r) ||
      (r > 0L && any(diag(fit$triangular) == 0)) ||
      !.saraOlsValidQr(fit, n, p, r))
    return(FALSE)

  available <- fit[["availability"]]
  resolution <- fit[["resolution"]]
  scaled <- fit[["scaled"]]
  if (!is.list(available) || !is.list(resolution) || !is.list(scaled) ||
      !.saraOlsAvailability(fit[["gamma"]], available[["gamma"]], p) ||
      !.saraOlsAvailability(fit[["beta_reference"]], available[["beta_reference"]], p) ||
      !.saraOlsResolution(resolution[["gamma"]], fit$gamma, available$gamma) ||
      !.saraOlsResolution(resolution[["beta_reference"]], fit$beta_reference,
                           available$beta_reference) ||
      !.saraOlsVector(scaled[["gamma"]], p, finite = FALSE) ||
      !.saraOlsVector(scaled[["gamma_exponent"]], 1L) ||
      !.saraOlsVector(scaled[["response_exponent"]], 1L) ||
      !.saraOlsVector(scaled[["effects"]], if (r == 0L) 0L else n) ||
      !.saraOlsIndices(resolution[["dual_effects"]], r) ||
      !.saraOlsIndices(resolution[["normalization_query_loss"]], p) ||
      !.saraOlsIndices(resolution[["unavailable_query_block"]], p) ||
      !.saraOlsFlag(resolution[["zero_response"]]) ||
      !.saraOlsIndices(resolution[["zero_query_block"]], p) ||
      !.saraOlsValidParts(resolution[["gamma_error"]], p) ||
      any(resolution$gamma_error$mantissa < 0) ||
      !.saraOlsVector(resolution[["row_projection_bound"]], 1L, finite = FALSE) ||
      is.na(resolution$row_projection_bound) || resolution$row_projection_bound < 0)
    return(FALSE)

  materialized <- available$gamma$status == "ok"
  parts <- scaled[["gamma_parts"]]
  if (!is.null(parts) && !.saraOlsValidParts(parts, p))
    return(FALSE)
  g <- if (!is.null(parts))
    .saraOlsRestore(parts$mantissa[materialized], parts$exponent[materialized]) else
      .saraOlsRestore(scaled$gamma[materialized], scaled$gamma_exponent)
  if (!identical(unname(g$value), unname(fit$gamma[materialized])))
    return(FALSE)
  certificate <- scaled[["beta_certificate"]]
  if (!is.null(certificate)) {
    if (!.saraOlsValidParts(certificate, p) || any(certificate$mantissa[fit$discarded] != 0))
      return(FALSE)
    d <- certificate[["denominator"]]
    if (!.saraOlsSize(d) || d < 1 || d > 1023 || d %% 2 != 1)
      return(FALSE)
    certified <- .saraOlsRestore(certificate$mantissa / d, certificate$exponent)
    if (!identical(unname(certified$value), unname(fit$beta_reference)) ||
        !identical(certified[c("status", "reason")], available$beta_reference))
      return(FALSE)
  }
  if (!is.null(scaled[["alias_column"]]) &&
      (p != r + 1L || r == 0L || r > 4L || !.saraOlsVector(scaled$alias_column, n) ||
       !.saraOlsVector(fit[["y"]], n) || !is.list(fit[["comparison_basis"]]) ||
       !.saraOlsMatrix(fit[["retained_rows"]], r, p) ||
       !.saraOlsMatrix(fit[["comparison_basis"]][["design"]], n, r)))
    return(FALSE)
  if (!comparison)
    return(TRUE)

  provenance <- fit[["residual_certificate"]]
  provenance_fields <- names(provenance)
  if (!is.null(provenance) &&
      (!is.list(provenance) || length(provenance_fields) != length(provenance) ||
       anyDuplicated(provenance_fields) ||
       !all(provenance_fields %in% c("residuals", "rss", "sigma2"))))
    return(FALSE)

  # D65 restores these ordinary states before using the scaled energy.
  for (field in intersect(c("rss", "sigma2"), provenance_fields)) {
    previous <- provenance[[field]]
    if (!is.list(previous) || length(previous) != 3L ||
        !identical(previous[["status"]], "precision_insufficient") ||
        !identical(previous[["reason"]], "precision_insufficient") ||
        !.saraOlsVector(previous[["error_bound"]], 1L) || previous$error_bound < 0 ||
        !.saraOlsVector(fit[[field]], 1L) || fit[[field]] <= 0 ||
        !identical(resolution[[field]], "resolved") || fit$df_residual == 0L)
      return(FALSE)
  }

  basis <- fit[["inference_basis"]]
  column <- fit[["comparison_basis"]]
  diagnostics <- fit[["diagnostics"]]
  is.list(column) && .saraOlsMatrix(column[["design"]], n, r) &&
    .saraOlsVector(column[["projector_bound"]], 1L, finite = FALSE) &&
    !is.na(column$projector_bound) && column$projector_bound >= 0 &&
    is.list(basis) && .saraOlsAvailability(fit[["rss"]], available[["rss"]], 1L) &&
    .saraOlsAvailability(fit[["sigma2"]], available[["sigma2"]], 1L) &&
    .saraOlsResolution(resolution[["rss"]], fit$rss, available$rss) &&
    .saraOlsResolution(resolution[["sigma2"]], fit$sigma2, available$sigma2) &&
    identical(basis[["df_residual"]], fit$df_residual) &&
    identical(basis[["sigma2"]], if ("sigma2" %in% provenance_fields) NA_real_ else fit$sigma2) &&
    length(basis[["status"]]) == 1L && basis$status %in% c("available", "near_perfect",
      "zero_residual_variance", "no_residual_df", "variance_out_of_range", "precision_loss") &&
    is.logical(basis[["residual_zero"]]) && length(basis$residual_zero) == 1L &&
    .saraOlsVector(fit[["y"]], n) &&
    length(fit[["original_id"]]) == n && .saraRegressionIds(fit$original_id) &&
    .saraOlsFlag(resolution[["qr_effects_available"]]) &&
    .saraOlsFlag(resolution[["normalization_geometry_loss"]]) &&
    is.list(diagnostics) &&
    .saraOlsIndices(diagnostics[["response_scaling_loss"]], n) &&
    .saraOlsIndices(diagnostics[["response_transform_loss"]], n) &&
    .saraOlsIndices(diagnostics[["solve_scaling_loss"]], p) &&
    .saraOlsVector(diagnostics[["normalization_loss"]], p) &&
    all(diagnostics$normalization_loss >= 0) &&
    .saraOlsVector(scaled[["rss_scale"]], 1L) && scaled$rss_scale >= 0 &&
    .saraOlsVector(scaled[["rss_sumsq"]], 1L) && scaled$rss_sumsq >= 0 &&
    (is.null(scaled[["rss_parts"]]) || .saraOlsValidParts(scaled$rss_parts, 1L))
}

.saraOlsVector <- function(x, length_required, finite = TRUE) {
  .saraRegressionVector(x, c("integer", "double")) &&
    length(x) == length_required && (!finite || all(is.finite(x)))
}

.saraOlsSize <- function(x) {
  .saraOlsVector(x, 1L) && x >= 0 && x <= .Machine$integer.max && x == floor(x)
}

.saraOlsFlag <- function(x) identical(x, TRUE) || identical(x, FALSE)

.saraOlsMatrix <- function(x, rows, columns, finite = TRUE) {
  is.matrix(x) && is.numeric(x) && all(dim(x) == c(rows, columns)) &&
    (!finite || all(is.finite(x)))
}

.saraOlsIndices <- function(x, upper) {
  is.integer(x) && all(!is.na(x) & x >= 1L & x <= upper) && !anyDuplicated(x)
}

.saraOlsValidParts <- function(parts, n) {
  is.list(parts) && .saraOlsVector(parts[["mantissa"]], n) &&
    .saraOlsVector(parts[["exponent"]], n) && all(abs(parts$mantissa) < 2) &&
    all(parts$exponent == floor(parts$exponent))
}

.saraOlsAvailability <- function(value, states, n) {
  .saraOlsVector(value, n, finite = FALSE) && is.list(states) &&
    is.character(states[["status"]]) && length(states$status) == n &&
    is.character(states[["reason"]]) && length(states$reason) == n &&
    all(states$status %in% c("ok", "out_of_range", "not_available", "precision_insufficient")) &&
    all((states$status == "ok") == is.na(states$reason)) &&
    all(states$status != "out_of_range" |
          states$reason %in% c("overflow", "underflow", "arithmetic_failure")) &&
    all(states$status != "precision_insufficient" | states$reason %in% "precision_insufficient") &&
    all(states$status != "not_available" |
          states$reason %in% c("response_scaling_loss", "response_transform_loss",
                                "solve_scaling_loss", "no_residual_df")) &&
    all(ifelse(states$status == "ok", is.finite(value), is.na(value)))
}

.saraOlsResolution <- function(state, value, available) {
  is.character(state) && length(state) == length(value) &&
    all(state %in% c("resolved", "certified_zero", "precision_insufficient", "not_applicable")) &&
    all(state != "certified_zero" | (available$status == "ok" & value == 0)) &&
    all(available$status != "precision_insufficient" | state == "precision_insufficient") &&
    all(available$status != "ok" | state %in% c("resolved", "certified_zero"))
}

.saraOlsQueryResult <- function(status, estimable = NA, distance = NA_real_,
                               margin = NA_real_, coordinates = NULL) {
  list(status = status, estimable = estimable, distance = distance,
       margin = margin, coordinates = coordinates)
}

.saraOlsQueryRow <- function(fit, query, divisors) {
  raw <- .saraOlsBinary(query)
  scale <- .saraOlsBinary(fit$scales$max_abs)
  normalized <- .saraOlsParts(raw$mantissa / scale$mantissa / fit$scales$l2,
                              raw$exponent - scale$exponent)
  nonzero <- query != 0
  direction <- numeric(fit$p)
  magnitude <- .saraOlsParts(0, 0)
  distance <- 0
  if (any(nonzero)) {
    exponent <- max(normalized$exponent[nonzero])
    working <- numeric(fit$p)
    working[nonzero] <- normalized$mantissa[nonzero] *
      2^(normalized$exponent[nonzero] - exponent)
    norm <- .saraOlsNorm(working)
    magnitude <- .saraOlsParts(norm, exponent)
    direction <- working / norm
    distance <- if (fit$row_space == "zero") 1 else
      .saraOlsNorm(direction - .saraOlsRowProjection(direction, fit))
  }
  margin <- fit$tolerance - distance
  if (margin < 0)
    return(.saraOlsQueryResult("not_estimable", FALSE, distance, margin))

  projected <- normalized
  terms <- NULL
  scale_error <- .saraOlsParts(0, 0)
  affected <- fit$resolution$normalization_query_loss
  uses_affected <- any(nonzero[affected])
  blocked <- fit$resolution$unavailable_query_block
  excluded <- union(if (!uses_affected) affected,
                     if (!any(nonzero[blocked])) blocked)
  if (any(nonzero) && fit$row_space == "basis") {
    scaled <- lapply(seq_len(fit$p), function(j)
      .saraOlsDivideTerms(lapply(raw, "[", j), divisors[[j]]))
    normalized_terms <- lapply(scaled, "[[", "terms")
    scale_error <- .saraOlsTermTotal(.saraOlsJoinTerms(lapply(scaled, "[[", "error")))
    V <- fit$row_basis
    coordinates <- .saraOlsProjectedTerms(normalized_terms, V)
    terms <- .saraOlsProjectedTerms(coordinates, t(V))
    if (length(excluded)) {
      # The original support partitions those components into a separate
      # block. Reflector roundoff must not reconnect an independent query.
      terms[excluded] <- rep(list(.saraOlsParts(0, 0)), length(excluded))
    }
    projected <- lapply(terms, .saraOlsTermTotal)
    projected <- .saraOlsJoinTerms(projected)
    terms <- terms[fit$retained]
  }
  retained <- lapply(projected, function(x) x[fit$retained])
  .saraOlsQueryResult("ok", TRUE, distance, margin,
                     list(direction = direction, magnitude = magnitude,
                          projected = projected, retained = retained,
                          retained_terms = terms, scale_error = scale_error,
                          query = query, uses_affected = uses_affected, excluded = excluded))
}

.saraRegressionEvaluate <- function(fit, L) {
  if (missing(fit) || missing(L))
    return(.saraRegressionEstimability(fit, L))
  result <- .saraRegressionEstimability(fit, L)
  if (result$status != "ok")
    return(result)

  # R02 context is opened only if required.
  r02_attempted <- FALSE
  r02_context <- NULL

  result$rows <- lapply(result$rows, function(row) {
    point <- list(value = NA_real_, status = "not_available", reason = row$status)
    if (isTRUE(row$estimable))
      point <- .saraOlsPoint(fit, row$coordinates)

    # Preserve the original estimability decision,
    # resolved values and other failure states.
    if (isTRUE(row$estimable) &&
        identical(point$status, "precision_insufficient") &&
        !is.null(fit[["r02_bound"]]) &&
        identical(fit$row_space, "basis") &&
        !isTRUE(row$coordinates$uses_affected) &&
        !length(row$coordinates$excluded)) {

      if (!r02_attempted) {

        r02_attempted <<- TRUE

        r02_context <<- tryCatch(
          .saraOlsR02Open(
            fit, fit[["r02_bound"]]
          ),
          error = function(e) NULL
        )
      }

      if (!is.null(r02_context)) {

        recovered <- tryCatch(
          .saraOlsR02Evaluate(
            r02_context,
            row$coordinates$query
          ),
          error = function(e) NULL
        )

        if (!is.null(recovered)) {
          point <- list(
            value = recovered$value,
            status = "ok",
            reason = NA_character_,
            exact_zero = FALSE
          )
        }
      }
    }
    resolution <- if (point$status == "ok" && point$value == 0) {
      if (isTRUE(point$exact_zero)) "certified_zero" else "computed_zero"
    } else if (point$status == "ok" || point$reason %in% c("underflow", "overflow")) {
      "resolved"
    } else if (point$status == "precision_insufficient") {
      "precision_insufficient"
    } else "not_available"
    c(row, list(value = point$value, value_status = point$status, value_reason = point$reason,
                value_resolution = resolution))
  })
  result
}

.saraOlsPoint <- function(fit, coordinates) {
  insufficient <- list(value = NA_real_, status = "precision_insufficient",
                       reason = "precision_insufficient")
  if (coordinates$uses_affected && !fit$resolution$zero_response)
    return(insufficient)
  certificate <- fit$scaled$beta_certificate
  if (fit$row_space == "full" && !is.null(certificate)) {
    terms <- .saraOlsProductExpansion(certificate, .saraOlsParts(coordinates$query, 0))
    if (certificate$denominator != 1) {
      terms <- .saraOlsQuotientTerms(terms, .saraOlsParts(certificate$denominator, 0))
      if (is.null(terms))
        return(insufficient)
    }
    return(c(.saraOlsRestoreTerms(terms), list(exact_zero = !length(terms$mantissa))))
  }
  relevant <- if (fit$row_space == "basis") setdiff(fit$retained, coordinates$excluded)
  if (fit$row_space == "basis" &&
      (all(fit$resolution$gamma[relevant] == "certified_zero") ||
       all(which(coordinates$query != 0) %in% fit$resolution$zero_query_block)))
    return(c(.saraOlsRestore(0, 0), list(exact_zero = TRUE)))
  retained <- coordinates$retained
  used <- which(retained$mantissa != 0)
  if (!length(used)) {
    if (any(coordinates$query != 0) && !all(fit$resolution$gamma == "certified_zero"))
      return(insufficient)
    return(c(.saraOlsRestore(0, 0), list(exact_zero = TRUE)))
  }

  positions <- fit$retained[used]
  reasons <- fit$availability$gamma$reason[positions]
  lost <- which(reasons %in% c("response_scaling_loss", "response_transform_loss"))
  if (length(lost))
    return(list(value = NA_real_, status = "not_available", reason = reasons[lost[1L]]))
  if (fit$row_space == "basis" && any(fit$resolution$gamma[relevant] == "precision_insufficient"))
    return(.saraOlsAliasPoint(fit, coordinates$query, insufficient))
  # R01: individual relative uncertainty need not
  # prevent resolution of an entire functional.
  # Only admit the loss-free full-rank QR route.
  if (any(reasons %in% "arithmetic_failure"))
    return(insufficient)

  recover_query <- any(reasons %in% "precision_insufficient")
  if (recover_query) {
    required_bounds <- positions[
      fit$resolution$gamma[positions] != "certified_zero"]
    bounds <- fit$resolution$gamma_error
    if (!identical(fit$row_space, "full") ||
        !identical(fit$resolution$method, "qr") ||
        coordinates$uses_affected ||
        any(fit$diagnostics$normalization_loss) ||
        length(fit$diagnostics$response_scaling_loss) ||
        length(fit$diagnostics$response_transform_loss) ||
        length(fit$diagnostics$solve_scaling_loss) ||
        !length(required_bounds) ||
        any(!is.finite(bounds$mantissa[required_bounds])) ||
        any(bounds$mantissa[required_bounds] <= 0) ||
        any(!is.finite(bounds$exponent[required_bounds])))
      return(insufficient)
  }

  gamma <- fit$scaled$gamma_parts
  if (is.null(gamma))
    gamma <- .saraOlsBinary(fit$scaled$gamma)
  if (is.null(fit$scaled$gamma_parts))
    gamma$exponent <- gamma$exponent + fit$scaled$gamma_exponent
  all_gamma <- gamma
  gamma <- lapply(all_gamma, "[", positions)
  coefficient_error <- lapply(fit$resolution$gamma_error, "[", positions)
  needs_dual <- which(reasons %in% "solve_scaling_loss")
  if (length(needs_dual)) {
    dual <- .saraOlsDualCoordinates(fit, used[needs_dual])
    if (is.null(dual))
      return(insufficient)
    gamma$mantissa[needs_dual] <- dual$mantissa
    gamma$exponent[needs_dual] <- dual$exponent
    coefficient_error$mantissa[needs_dual] <- 0
  }
  if (!all(is.finite(gamma$mantissa)))
    return(insufficient)

  if (fit$row_space == "full") {
    estimate <- .saraOlsScaledPoint(fit, coordinates$query, positions, gamma)
  } else {
    terms <- coordinates$retained_terms[used]
    summands <- lapply(seq_along(used), function(j)
      .saraOlsProductTerms(terms[[j]], lapply(gamma, "[", j)))
    estimate <- list(terms = .saraOlsJoinTerms(summands), error = .saraOlsParts(0, 0))
  }

  if (fit$row_space == "basis") {
    # The error of V V' acts on the entire relevant solution, even when
    # every coefficient hit by a stored nonzero coordinate is exactly zero.
    bound <- fit$resolution$row_projection_bound
    errors <- fit$resolution$gamma_error
    if (!is.finite(bound))
      return(insufficient)
    if (any(!is.finite(all_gamma$mantissa[relevant])))
      return(insufficient)
    size <- .saraOlsSumBinary(c(abs(all_gamma$mantissa[relevant]), errors$mantissa[relevant]),
                              c(all_gamma$exponent[relevant], errors$exponent[relevant]))
    magnitude <- coordinates$magnitude
    row_error <- .saraOlsParts(bound * magnitude$mantissa, magnitude$exponent)
    total <- .saraOlsTermTotal(.saraOlsJoinTerms(list(row_error, coordinates$scale_error)))
    estimate$error <- .saraOlsParts(2 * total$mantissa * size$mantissa,
                                    total$exponent + size$exponent)
  }

  active_coordinates <- lapply(retained, "[", used)
  local_error <- .saraOlsSumBinary(
    2 * abs(active_coordinates$mantissa) * coefficient_error$mantissa,
    active_coordinates$exponent + coefficient_error$exponent)
  estimate$error <- .saraOlsTermTotal(.saraOlsJoinTerms(list(estimate$error, local_error)))
  if (estimate$error$mantissa != 0) {
    point <- .saraOlsTermTotal(estimate$terms)
    error <- .saraOlsParts(16 * estimate$error$mantissa, estimate$error$exponent)
    if (point$mantissa == 0 || error$exponent > point$exponent ||
        (error$exponent == point$exponent && error$mantissa >= abs(point$mantissa))) {
      return(.saraOlsAliasPoint(fit, coordinates$query, insufficient))
    }
  }
  # The new recovery route does not certify uncertain
  # zeros or magnitudes near binary64 boundaries.
  if (recover_query) {
    center <- .saraOlsTermTotal(estimate$terms)
    if (!is.finite(center$mantissa) ||
        center$mantissa == 0 ||
        center$exponent <= -1022 ||
        center$exponent >= 1023 ||
        !is.finite(estimate$error$mantissa) ||
        estimate$error$mantissa <= 0)
      return(insufficient)
  }
  result <- .saraOlsRestoreTerms(estimate$terms)
  result$exact_zero <- fit$row_space == "full" &&
    all(fit$resolution$gamma[positions] == "certified_zero")
  result
}

# A bounded refinement for one alias. Signed maximal minors give a null
# vector without dividing by a small pivot. Limit the factorial expansion
# to small systems, and verify the proposed relation on every original row.
.saraOlsMinor <- function(A) {
  if (nrow(A) == 1L)
    return(.saraOlsParts(A[1, 1], 0))
  terms <- lapply(which(A[1, ] != 0), function(j) {
    minor <- .saraOlsMinor(A[-1, -j, drop = FALSE])
    .saraOlsProductTerms(minor, .saraOlsParts((-1)^(j+1) * A[1, j], 0))
  })
  total <- .saraOlsJoinTerms(terms)
  .saraOlsCompactExpansion(total$mantissa, total$exponent)
}

.saraOlsNullVector <- function(A) {
  lapply(seq_len(ncol(A)), function(j) {
    minor <- .saraOlsMinor(A[, -j, drop = FALSE])
    minor$mantissa <- (-1)^j * minor$mantissa
    minor
  })
}

# If w is null in original units, D w is null in normalized units.
# With beta = b/d the projected point is
# [ (L'b) (w'D²w) - (L'w) (b'D²w) ] / [ d (w'D²w) ].
.saraOlsNullPoint <- function(w, L, b, d, squares = NULL, scale = NULL) {
  multiply <- .saraOlsMultiplyExpansions
  dot <- function(x, y) {
    terms <- .saraOlsJoinTerms(Map(multiply, x, y))
    .saraOlsCompactExpansion(terms$mantissa, terms$exponent)
  }
  if (is.null(scale)) {
    weighted <- Map(multiply, w, squares)
    norm <- dot(w, weighted)
    query <- dot(L, w)
  } else {
    # Here w is already normalized. Clear the denominators of L/D
    # only on its support, once, in both the numerator and divisor.
    weighted <- Map(multiply, w, scale)
    active <- which(vapply(L, function(x) x$mantissa != 0, logical(1L)))
    common <- Reduce(multiply, scale[active], init = .saraOlsParts(1, 0))
    norm <- multiply(dot(w, w), common)
    scaled <- lapply(active, function(j)
      Reduce(multiply, scale[active[active != j]], init = L[[j]]))
    query <- dot(scaled, w[active])
  }
  lhs <- multiply(dot(L, b), norm)
  rhs <- multiply(query, dot(b, weighted))
  list(numerator = .saraOlsComparisonSum(lhs, rhs, -1, expansion = TRUE),
       divisor = multiply(norm, d))
}

.saraOlsAliasPoint <- function(fit, query, insufficient) {
  if (is.null(fit$scaled$alias_column))
    return(insufficient)
  X <- cbind(fit$comparison_basis$design, fit$scaled$alias_column)
  rows <- which(rowSums(X != 0) > 0L)
  if (length(rows) < fit$rank)
    return(insufficient)
  seed <- X[rows[seq_len(fit$rank)], , drop = FALSE]
  w <- .saraOlsNullVector(seed)
  if (.saraOlsTermTotal(w[[fit$p]])$mantissa == 0)
    return(insufficient)
  relation <- .saraOlsProjectedTerms(w, t(X))
  if (any(lengths(lapply(relation, "[[", "mantissa")) != 0L))
    return(insufficient)

  indices <- seq_len(fit$p)
  certificate <- fit$scaled$beta_certificate
  if (is.null(certificate)) {
    # Saturation on the support gives X_J b = d y there. A null vector
    # of [X_J, -y] certifies this identity without using uncertain gamma.
    if (length(rows) != fit$rank)
      return(insufficient)
    seed[, fit$p] <- -fit$y[rows]
    b <- .saraOlsNullVector(seed)
    d <- b[[fit$p]]
    b[[fit$p]] <- .saraOlsParts(0, 0)
  } else {
    b <- lapply(fit$pivot, function(j) lapply(certificate[c("mantissa", "exponent")], "[", j))
    d <- .saraOlsParts(certificate$denominator, 0)
  }
  L <- lapply(query[fit$pivot], .saraOlsParts, exponent = 0)
  squares <- lapply(indices, function(j) {
    x <- .saraOlsParts(X[, j], 0)
    .saraOlsProductExpansion(x, x)
  })
  # Null columns use unit scale.
  squares[colSums(X != 0) == 0L] <- list(.saraOlsParts(1, 0))
  original <- .saraOlsNullPoint(w, L, b, d, squares = squares)

  # Independently evaluate the retained binary64 rows B.
  scale <- .saraOlsQueryDivisors(fit)[fit$pivot]
  v <- .saraOlsNullVector(fit$retained_rows)
  retained <- .saraOlsNullPoint(v, L, b, d, scale = scale)
  if (!length(original$divisor$mantissa) || !length(retained$divisor$mantissa))
    return(insufficient)
  if (!length(original$numerator$mantissa) && !length(retained$numerator$mantissa))
    return(c(.saraOlsRestore(0, 0), list(exact_zero = TRUE)))

  # Cross-multiply to check the actual returned double against both
  # references. A zero in just one representation cannot pass this test.
  quotient <- .saraOlsQuotientTerms(retained$numerator, retained$divisor)
  if (is.null(quotient))
    return(insufficient)
  point <- .saraOlsRestoreTerms(quotient)
  if (point$status != "ok" || point$value == 0)
    return(insufficient)
  for (target in list(original, retained)) {
    center <- .saraOlsProductExpansion(target$divisor, .saraOlsParts(point$value, 0))
    difference <- .saraOlsComparisonSum(center, target$numerator, -1, expansion = TRUE)
    error <- .saraOlsTermTotal(difference)
    if (.saraOlsRelative(error$mantissa, error$exponent, .saraOlsTermTotal(center)) >= 1/32)
      return(insufficient)
  }
  point
}

.saraOlsDualCoordinates <- function(fit, indices) {
  # An isolated retained axis gives T_jj = ±1 and a signed copy of the
  # original response in Q'y. This dual term needs no uncertain solve.
  # Other paths through T could mix effects whose local error is unknown.
  if (!all(indices %in% fit$resolution$dual_effects))
    return(NULL)
  parts <- .saraOlsBinary(fit$scaled$effects[indices] * diag(fit$triangular)[indices])
  parts$exponent <- parts$exponent + fit$scaled$response_exponent
  parts
}

.saraOlsQueryDivisors <- function(fit) {
  a <- .saraOlsBinary(fit$scales$max_abs)
  b <- .saraOlsBinary(fit$scales$l2)
  lapply(seq_len(fit$p), function(j)
    .saraOlsProductExpansion(lapply(a, "[", j), lapply(b, "[", j)))
}

.saraOlsProjectedTerms <- function(terms, map) {
  packed <- .saraOlsJoinTerms(terms)
  owners <- rep(seq_along(terms), times = lengths(lapply(terms, "[[", "mantissa")))
  lapply(seq_len(ncol(map)), function(j)
    .saraOlsProductExpansion(packed, .saraOlsBinary(map[owners, j])))
}

.saraOlsScaledPoint <- function(fit, query, positions, gamma) {
  a <- .saraOlsBinary(fit$scales$max_abs[positions])
  b <- .saraOlsBinary(fit$scales$l2[positions])
  c <- .saraOlsBinary(query[positions])
  c$exponent <- c$exponent - a$exponent - b$exponent
  if (all(a$mantissa == 1 & b$mantissa == 1))
    return(list(terms = .saraOlsProductTerms(c, gamma), error = .saraOlsParts(0, 0)))

  # Products with a common denominator cancel before division. This preserves
  # a small independent group even if other groups contain enormous terms.
  groups <- split(seq_along(positions), paste(sprintf("%a", a$mantissa),
                                             sprintf("%a", b$mantissa)))
  operands <- lapply(groups, function(j) {
    numerator <- .saraOlsProductTerms(lapply(c, "[", j), lapply(gamma, "[", j))
    divisor <- .saraOlsProductExpansion(
      list(mantissa = a$mantissa[j[1L]], exponent = 0),
      list(mantissa = b$mantissa[j[1L]], exponent = 0))
    list(numerator = numerator, divisor = divisor)
  })
  preliminary <- .saraOlsJoinTerms(lapply(operands, function(group) {
    numerator <- .saraOlsTermTotal(group$numerator)
    divisor <- .saraOlsTermTotal(group$divisor)
    .saraOlsParts(numerator$mantissa / divisor$mantissa,
                  numerator$exponent - divisor$exponent)
  }))
  magnitude <- .saraOlsTermTotal(preliminary)
  size <- .saraOlsSumBinary(abs(preliminary$mantissa), preliminary$exponent)
  rounding <- .saraOlsParts(8 * .Machine$double.eps * size$mantissa, size$exponent)
  # The numerator already includes both parts of each product. A rounded
  # group quotient suffices when its accumulated error is negligible.
  # Near cancellation or double limits, keep the quotient corrections.
  if (magnitude$mantissa != 0 && magnitude$exponent > -1022 && magnitude$exponent < 1023 &&
      rounding$mantissa * 2^(rounding$exponent - magnitude$exponent) <
        1e-12 * abs(magnitude$mantissa))
    return(list(terms = preliminary, error = rounding))
  results <- lapply(operands, function(group) {
    .saraOlsDivideTerms(group$numerator, group$divisor)
  })
  list(terms = .saraOlsJoinTerms(lapply(results, "[[", "terms")),
       error = .saraOlsTermTotal(.saraOlsJoinTerms(lapply(results, "[[", "error"))))
}


# Base-two parts represent values independently of double's exponent range.
.saraOlsParts <- function(mantissa, exponent) {
  result <- .saraOlsBinary(mantissa)
  result$exponent <- result$exponent + exponent
  # log2 can round up immediately below a power of two.
  low <- mantissa != 0 & abs(result$mantissa) < 1
  result$mantissa[low] <- 2 * result$mantissa[low]
  result$exponent[low] <- result$exponent[low] - 1
  result$exponent[mantissa == 0] <- 0
  result
}

.saraOlsBinaryProducts <- function(parts, matrix) {
  mantissa <- exponent <- numeric(ncol(matrix))
  for (j in seq_len(ncol(matrix))) {
    product <- .saraOlsBinaryDot(parts, matrix[, j])
    mantissa[j] <- product$mantissa
    exponent[j] <- product$exponent
  }
  list(mantissa = mantissa, exponent = exponent)
}

.saraOlsBinaryDot <- function(parts, values) {
  other <- .saraOlsBinary(values)
  .saraOlsSumBinary(parts$mantissa * other$mantissa, parts$exponent + other$exponent)
}

.saraOlsJoinTerms <- function(terms) {
  list(mantissa = unlist(lapply(terms, "[[", "mantissa"), use.names = FALSE),
       exponent = unlist(lapply(terms, "[[", "exponent"), use.names = FALSE))
}

.saraOlsMultiplyExpansions <- function(a, b) {
  products <- lapply(seq_along(b$mantissa), function(j)
    .saraOlsProductTerms(a, lapply(b, "[", j)))
  terms <- .saraOlsJoinTerms(products)
  .saraOlsCompactExpansion(terms$mantissa, terms$exponent)
}

.saraOlsTermTotal <- function(terms) {
  .saraOlsTotalExpansion(.saraOlsCompactExpansion(terms$mantissa, terms$exponent))
}

.saraOlsDivideTerms <- function(numerator, divisor) {
  numerator <- .saraOlsCompactExpansion(numerator$mantissa, numerator$exponent)
  if (length(divisor$mantissa) == 1L && abs(divisor$mantissa) == 1) {
    numerator$exponent <- numerator$exponent - divisor$exponent
    numerator$mantissa <- numerator$mantissa * divisor$mantissa
    return(list(terms = numerator, error = .saraOlsParts(0, 0)))
  }
  denominator <- .saraOlsTermTotal(divisor)
  remaining <- numerator
  quotient <- list(mantissa = numeric(), exponent = numeric())
  for (i in seq_len(2L)) {
    leading <- .saraOlsTermTotal(remaining)
    if (leading$mantissa == 0)
      break
    q <- .saraOlsParts(leading$mantissa / denominator$mantissa,
                       leading$exponent - denominator$exponent)
    product <- .saraOlsProductTerms(divisor, list(mantissa = -q$mantissa, exponent = q$exponent))
    remaining <- .saraOlsJoinTerms(list(remaining, product))
    quotient <- .saraOlsJoinTerms(list(quotient, q))
  }
  remaining <- .saraOlsCompactExpansion(remaining$mantissa, remaining$exponent)
  bound <- .saraOlsSumBinary(abs(remaining$mantissa), remaining$exponent)
  # Widen the quotient of the sum of magnitudes and the rounded divisor.
  error <- .saraOlsParts(2 * bound$mantissa / abs(denominator$mantissa),
                         bound$exponent - denominator$exponent)
  list(terms = quotient, error = error)
}

.saraOlsRestoreTerms <- function(terms) {
  value <- .saraOlsTermTotal(terms)
  if (value$mantissa != 0 && value$exponent < -1022) {
    # Round once in units of minsub. At a midpoint the lower expansion
    # can determine rounding even when its leading term is exactly a tie.
    direction <- sign(value$mantissa)
    lower <- floor(abs(value$mantissa) * 2^(value$exponent + 1074))
    midpoint <- .saraOlsParts(-(lower + 0.5), -1074)
    difference <- .saraOlsTermTotal(.saraOlsJoinTerms(list(
      list(mantissa = direction * terms$mantissa, exponent = terms$exponent), midpoint)))
    rounded <- lower + as.integer(difference$mantissa > 0 ||
      (difference$mantissa == 0 && lower %% 2 == 1))
    if (rounded > 0)
      return(.saraOlsRestore(direction * rounded, -1074))
    return(list(value = NA_real_, status = "out_of_range", reason = "underflow"))
  }
  if (value$exponent >= 1024) {
    direction <- sign(value$mantissa)
    limit <- list(mantissa = c(-1, 1), exponent = c(1024, 970))
    difference <- .saraOlsTermTotal(.saraOlsJoinTerms(list(
      list(mantissa = direction * terms$mantissa, exponent = terms$exponent), limit)))
    if (difference$mantissa < 0)
      return(.saraOlsRestore(direction * .Machine$double.xmax, 0))
  }
  .saraOlsRestore(value$mantissa, value$exponent)
}

.saraOlsSumBinary <- function(mantissa, exponent) {
  .saraOlsTotalExpansion(.saraOlsExpansion(mantissa, exponent))
}

.saraOlsTotalExpansion <- function(terms) {
  if (!length(terms$mantissa))
    return(list(mantissa = 0, exponent = 0))
  largest <- max(terms$exponent)
  .saraOlsParts(sum(terms$mantissa * 2^(terms$exponent - largest)), largest)
}

.saraOlsCompactExpansion <- function(mantissa, exponent) {
  present <- which(mantissa != 0)
  if (!length(present))
    return(list(mantissa = numeric(), exponent = numeric()))
  terms <- .saraOlsParts(mantissa[present], exponent[present])
  common <- max(terms$exponent)
  if (common - min(terms$exponent) > 500)
    return(.saraOlsExpansion(terms$mantissa, terms$exponent))

  # With this exponent span, the inputs share a normal binary lattice
  # with spacing at least 2^-552. The exact FastTwoSum residuals stay
  # on that lattice, and no exponent bookkeeping is needed in the loop.
  values <- terms$mantissa * 2^(terms$exponent - common)
  partial <- numeric(length(values))
  count <- 0L
  for (x in values) {
    next_count <- 0L
    for (j in seq_len(count)) {
      y <- partial[j]
      if (abs(x) < abs(y)) {
        temporary <- x
        x <- y
        y <- temporary
      }
      total <- x + y
      low <- y - (total - x)
      if (low != 0) {
        next_count <- next_count + 1L
        partial[next_count] <- low
      }
      x <- total
    }
    count <- next_count
    if (x != 0) {
      count <- count + 1L
      partial[count] <- x
    }
  }
  .saraOlsParts(partial[seq_len(count)], common)
}

.saraOlsExpansion <- function(mantissa, exponent) {
  used <- which(mantissa != 0)
  if (!length(used))
    return(list(mantissa = numeric(), exponent = numeric()))
  terms <- .saraOlsParts(mantissa[used], exponent[used])
  order <- order(terms$exponent, abs(terms$mantissa))
  # A floating-point expansion retains the rounding residual of each
  # addition, so large cancelling terms do not absorb a smaller summand.
  partial_m <- partial_e <- numeric(length(used))
  count <- 0L
  for (k in order) {
    high <- terms$mantissa[k]
    high_e <- terms$exponent[k]
    next_count <- 0L
    for (j in seq_len(count)) {
      low <- partial_m[j]
      low_e <- partial_e[j]
      if (high == 0 || low_e > high_e || (low_e == high_e && abs(low) > abs(high))) {
        temporary <- high
        temporary_e <- high_e
        high <- low
        high_e <- low_e
        low <- temporary
        low_e <- temporary_e
      }
      if (low == 0)
        next
      if (high_e - low_e <= 54) {
        scaled_low <- low * 2^(low_e - high_e)
        combined <- high + scaled_low
        low <- scaled_low - (combined - high)
        low_e <- high_e
        high <- combined
        parts <- .saraOlsParts(high, high_e)
        high <- parts$mantissa
        high_e <- parts$exponent
      }
      if (low != 0) {
        next_count <- next_count + 1L
        parts <- .saraOlsParts(low, low_e)
        partial_m[next_count] <- parts$mantissa
        partial_e[next_count] <- parts$exponent
      }
    }
    count <- next_count
    if (high != 0) {
      count <- count + 1L
      partial_m[count] <- high
      partial_e[count] <- high_e
    }
  }
  indices <- seq_len(count)
  list(mantissa = partial_m[indices], exponent = partial_e[indices])
}
