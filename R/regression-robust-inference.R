# F3-B.2: robust inference over the immutable OLS fit.
# Individual inference reuses the certified point and
# Student inference engines.

.saraRobustInferenceContext <- function(
    fit, method, byte_budget, restrictions = 0L) {

  invalid <- function(code)
    .saraRegressionInvalid(code, "robust_inference")

  if (!.saraRegressionSpecScalar(method, "s") ||
      !method %in% paste0("HC", 0:4))
    return(invalid("invalid_robust_method"))

  budget <- tryCatch(
    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    ),
    error = function(e) 0
  )

  if (budget < 1)
    return(invalid("invalid_resource_budget"))

  if (!is.list(fit) ||
      !.saraOlsSize(fit[["n"]]) ||
      !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))

  if (!identical(fit[["status"]], "ok"))
    return(.saraRegressionRobustCovariance(
      fit, method, byte_budget = budget
    ))

  # Conservative disjoint reservations.
  # No provider receives the entire aggregate budget.
  point_budget <- floor(budget / 2)
  robust_budget <- budget - point_budget

  if (point_budget < 1 || robust_budget < 1)
    return(list(
      status = "resource_limit",
      code = "robust_inference_budget_exceeded",
      method = method
    ))

  point <- .saraInferenceContext(
    fit, point_budget,
    restrictions = restrictions
  )

  if (!identical(point$status, "ok"))
    return(point)

  robust <- .saraRegressionRobustCovariance(
    fit, method,
    reduced = "none",
    byte_budget = robust_budget
  )

  # A resource-limited covariance provider must not
  # erase an independently valid point estimate.
  if (!identical(robust$status, "ok") &&
      !identical(robust$status, "resource_limit"))
    return(robust)

  list(
    status = "ok",
    code = "ok",
    method = method,
    point = point,
    robust = robust,
    resources = list(
      status = "planned",
      byte_budget = budget,
      point_budget = point_budget,
      robust_budget = robust_budget,
      policy = "disjoint_provider_reservations"
    )
  )
}


.saraRegressionRobustContrast <- function(
    fit, contrast = NULL, null = 0,
    level = 0.95, alpha = 0.05,
    method = "HC3",
    byte_budget = 128 * 1024^2,
    coefficient = NULL) {

  invalid <- function(code)
    .saraRegressionInvalid(code, "robust_inference")

  if (missing(fit))
    return(invalid("invalid_fit"))

  if (!.saraOlsVector(null, 1L))
    return(invalid("invalid_null"))

  if (!.saraInferenceProbabilityInput(level) ||
      !.saraInferenceProbabilityInput(alpha))
    return(invalid("invalid_probability_level"))

  if (!is.list(fit) ||
      !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))

  if (!is.null(coefficient)) {
    if (!is.null(contrast) ||
        !.saraOlsSize(coefficient) ||
        coefficient < 1 ||
        coefficient > fit$p)
      return(invalid("invalid_coefficient"))
  } else if (!.saraOlsVector(contrast, fit$p)) {
    return(invalid("invalid_contrast"))
  }

  context <- .saraRobustInferenceContext(
    fit, method, byte_budget
  )

  if (!identical(context$status, "ok"))
    return(context)

  if (!is.null(coefficient))
    contrast <- replace(
      numeric(fit$p), coefficient, 1
    )

  point <- .saraInferencePoint(
    context$point, contrast, null
  )

  covariance <- .saraRobustCovarianceFunctional(
    context$robust, contrast
  )

  inference <- .saraInferenceStudent(
    point, covariance$standard_error,
    fit$df_residual, level, alpha
  )

  c(
    list(
      status = point$status,
      code = point$code,
      method = method,
      reference = "approximate_student_t",
      type = if (is.null(coefficient))
        "contrast" else "coefficient",
      coefficient = coefficient,
      null = null,
      level = level,
      alpha = alpha,
      df_residual = fit$df_residual,
      distance = point$distance,
      estimable = point$estimable,
      estimate = point$estimate,
      difference = point$difference,
      covariance_status = context$robust$status,
      resources = context$resources
    ),
    covariance,
    inference
  )
}


.saraRegressionRobustCoefficient <- function(
    fit, coefficient, null = 0,
    level = 0.95, alpha = 0.05,
    method = "HC3",
    byte_budget = 128 * 1024^2) {

  if (missing(fit))
    return(.saraRegressionInvalid(
      "invalid_fit", "robust_inference"
    ))

  if (missing(coefficient) || is.null(coefficient))
    return(.saraRegressionInvalid(
      "invalid_coefficient", "robust_inference"
    ))

  .saraRegressionRobustContrast(
    fit = fit,
    coefficient = coefficient,
    null = null,
    level = level,
    alpha = alpha,
    method = method,
    byte_budget = byte_budget
  )
}


# Scale each restriction by a power of two derived
# from its certified diagonal covariance.
# Preserve interval endpoints and reject lossy
# materialization of nonzero scaled covariance.

# D125: reserve all potential posterior attempts
# for a joint covariance, including its diagonal.
# The ordinary pass uses QR without posterior recovery.
# A single posterior pass may refine every distinct cell.

.saraRobustJointReservation <- function(ctx, q) {

  base <- ctx$resources$estimated_bytes
  budget <- ctx$resources$byte_budget

  attempts <- as.double(q)*(q+1)/2

  disabled <- function(reason)
    list(
      status = "disabled",
      reason = reason,
      mode = "joint_single_recovery_pass",
      attempts = attempts,
      allowance = 0,
      estimated_total = base
    )

  unit <- .saraRobustPosteriorUnit(ctx)

  if (is.null(unit))
    return(disabled("outside_recovery_domain"))

  allowance <- unit$workspace +
    attempts*32*unit$operations

  total <- base + allowance

  if (!is.finite(total) ||
      !is.finite(budget) ||
      total > budget)
    return(disabled(
      "posterior_budget_exceeded"
    ))

  list(
    status = "planned",
    reason = "ok",
    mode = "joint_single_recovery_pass",
    attempts = attempts,
    workspace = unit$workspace,
    operations = attempts*unit$operations,
    allowance = allowance,
    estimated_total = total
  )
}


.saraRobustJointCell <- function(
    ctx, left, right = NULL,
    refine = FALSE) {

  quadratic <- is.null(right)

  ordinary <- function() {

    result <- .saraRobustCovarianceFunctional(
      ctx,left,right
    )

    if (quadratic)
      result$variance
    else result$covariance
  }

  if (!refine ||
      !identical(
        ctx$resources$posterior$status,
        "planned"
      ))
    return(ordinary())

  make_axis <- function(x) {

    admission <- .saraCovarianceAdmit(
      ctx,x
    )

    if (!identical(admission$status,"ok"))
      return(NULL)

    .saraRobustAxis(
      ctx,admission,
      if (ctx$fit$row_space == "full")
        x[ctx$retained]
    )
  }

  a <- make_axis(left)

  b <- if (quadratic) a else
    make_axis(right)

  if (is.null(a) || is.null(b)) {

    fallback <- ctx

    fallback$resources$posterior <- list(
      status = "disabled",
      reason = "refined_axis_unavailable",
      attempts = 0
    )

    result <- .saraRobustCovarianceFunctional(
      fallback,left,right
    )

    return(
      result[[if (quadratic)
        "variance" else "covariance"]]
    )
  }

  original <- .saraRobustFormQR(
    ctx,a,b,quadratic
  )

  if (is.null(original$interval))
    return(
      .saraCovarianceResults(
        original,quadratic
      )[[if (quadratic)
        "variance" else "covariance"]]
    )

  recovered <- tryCatch(
    .saraRobustPosteriorRecover(
      ctx,a,b,original
    ),
    error = function(e) NULL
  )

  selected <- if (is.null(recovered))
    original else recovered

  .saraCovarianceResults(
    selected,quadratic
  )[[if (quadratic)
    "variance" else "covariance"]]
}


# Sufficient exact rank bound from certified
# residual support and effective design rows.
# An inconclusive bound never certifies rank.

.saraRobustSupportSingularity <-
  function(context,q,byte_budget=1024^2) {

    unresolved <- function(reason) {
      list(
        status="not_established",
        code=reason
      )
    }

    if (!is.list(context) ||
        !identical(context$status,"ok") ||
        !isTRUE(context$availability$available))
      return(unresolved(
        "provider_unavailable"
      ))

    fit <- context$fit

    n <- fit$n
    r <- fit$rank

    if (length(q)!=1L ||
        !is.finite(q) ||
        q!=floor(q) ||
        q<1L ||
        q>r)
      return(unresolved(
        "invalid_restriction_dimension"
      ))

    # Bounded diagnostic domain.
    if (n>512L || r>32L)
      return(unresolved(
        "outside_certificate_domain"
      ))

    required <- 65536+
      128*as.double(n)*(r+1)

    if (length(byte_budget)!=1L ||
        !is.finite(byte_budget) ||
        byte_budget<required)
      return(unresolved(
        "resource_limit"
      ))

    residual <- context$residual

    if (!identical(
        residual$original_id,
        fit$original_id) ||
        length(residual$status)!=n)
      return(unresolved(
        "residual_identity_unresolved"
      ))

    # Only certified zeros may be excluded.
    # Unresolved residuals remain in the support.

    zero <- !is.na(residual$status) &
      residual$status=="certified_zero"

    support <- which(!zero)

    X <- fit$comparison_basis$design

    if (!is.matrix(X) ||
        !identical(
          dim(X),c(as.integer(n),as.integer(r))
        ) ||
        any(!is.finite(X)))
      return(unresolved(
        "design_identity_unresolved"
      ))

    active <- X[support,,drop=FALSE]

    # Count distinct rows by exact equality.
    # No rounding, string formatting or tolerance.

    representatives <- integer()

    for (i in seq_len(nrow(active))) {

      duplicate <- FALSE

      for (j in representatives) {

        if (all(active[i,]==active[j,])) {

          duplicate <- TRUE

          break
        }
      }

      if (!duplicate) {

        representatives <- c(
          representatives,i
        )

        # A sufficient upper bound has
        # not been established.
        if (length(representatives)>=q)
          return(list(
            status="not_established",
            code="support_bound_inconclusive",
            support_size=length(support),
            distinct_rows_lower_bound=q,
            estimated_bytes=required
          ))
      }
    }

    upper <- length(representatives)

    list(
      status="certified_singular",
      code="covariance_rank_deficient",
      certificate="exact_residual_support",
      rank_upper_bound=upper,
      restriction_dimension=q,
      support_size=length(support),
      certified_zero_count=sum(zero),
      representative_ids=
        fit$original_id[
          support[representatives]
        ],
      estimated_bytes=required
    )
  }


# A bounded joint pass can share Gram geometry, residuals and weights.
# Keep the already certified leverage complements in the joint context.
.saraRobustJointSharedReservation <- function(context) {
  unit <- .saraRobustPosteriorUnit(context)
  if (is.null(unit))
    return(NULL)

  n <- as.double(context$n)
  r <- as.double(context$rank)
  # Retain the full posterior workspace and reserve the overlapping
  # scaled row intervals for two influences, weights and a single cell.
  workspace <- unit$workspace + 512 * n

  # Charge work by kernel and operand size, as in the posterior plan.
  # One symmetric Gram and its verification, one response, two
  # influences, one weight vector, three weighted cell sums and
  # dimension-only verification. This estimates work, as opposed to
  # counting scalar instructions inside BLAS and expansion arithmetic.
  gram <- 6 * n * r * (r + 1) / 2
  response_and_influences <- 32 * n * r
  weights_and_cells <- 160 * n
  verification <- 24 * r^3
  operations <- gram + response_and_influences +
    weights_and_cells + verification
  allowance <- workspace + 32 * operations
  total <- context$resources$estimated_bytes + allowance
  if (total > context$resources$byte_budget)
    return(NULL)

  list(status = "planned", reason = "ok",
       mode = "joint_shared_recovery_pass", attempts = 3,
       workspace = workspace, operations = operations,
       allowance = allowance, estimated_total = total)
}


.saraRobustJointSharedCells <- function(context, L, ordinary) {
  plan <- .saraRobustPosteriorPlan(context)
  if (is.null(plan) ||
      (!is.null(context$leverage) &&
       !all(context$leverage$status == "certified_positive")))
    return(NULL)

  geometry <- .saraPosteriorGeometry(context$fit$comparison_basis$design)
  if (is.null(geometry) || !is.finite(geometry$rho) || geometry$rho > 1e-8)
    return(NULL)

  residual <- .saraPosteriorIntersection(context$residual$bounds,
    .saraPosteriorResponse(geometry, context$fit$y))
  if (is.null(residual))
    return(NULL)
  context$residual$bounds <- residual
  weights <- .saraRobustWeights(context)
  influence <- lapply(1:2, function(i)
    .saraPosteriorInfluence(geometry, L[i, context$retained]))
  if (is.null(weights) || any(vapply(influence, is.null, FALSE)))
    return(NULL)

  cells <- ordinary
  for (j in 1:2) {
    for (i in seq_len(j)) {
      product <- if (i == j) .saraRobustSquare(influence[[i]]) else
        .saraRobustBilinear(influence[[i]], influence[[j]])
      cell <- ordinary[[i, j]]
      interval <- .saraPosteriorIntersection(cell$bounds,
        .saraRobustSum(.saraRobustPositiveMultiply(product, weights)))
      if (is.null(interval))
        return(NULL)
      source <- cell$source
      source$recovery <- "verified_posterior_gram"
      source$posterior_rho <- geometry$rho
      source$posterior_resources <- plan
      refined <- .saraCovarianceReport(interval, source)
      if (isTRUE(refined$available))
        cells[[i, j]] <- refined
    }
  }
  cells
}


.saraRobustJointVariationalEnergy <- function(solution) {
  system <- solution$system
  geometry <- solution$geometry
  if (is.null(system) || solution$energy$lower$mantissa <= 0 ||
      !identical(geometry$method, "verified_cholesky"))
    return(NULL)

  # For exact covariance A and difference b in the certified enclosures,
  # b' A^-1 b = 2*x'b - x'Ax + (b-Ax)' A^-1 (b-Ax).
  # x is a binary64 trial vector. Only the identity and the inherited
  # bound on A^-1 are used for certification.
  shift <- max(vapply(system$differences, function(b)
    if (b$center$mantissa == 0) -Inf else b$center$exponent, 0))
  if (!is.finite(shift))
    return(NULL)
  scaled <- lapply(system$differences, .saraInferenceShift, -shift)
  d <- vapply(scaled, function(b) {
    p <- b$center
    if (p$mantissa == 0) 0 else p$mantissa * 2^p$exponent
  }, 0)
  U <- chol(system$center)
  x <- backsolve(U, backsolve(U, d, transpose = TRUE))
  if (!.saraOlsR02Safe(x))
    return(NULL)

  x_bounds <- .saraFitMeasurePoint(x)
  residual <- linear <- vector("list", 2L)
  for (i in 1:2) {
    row <- .saraRobustEnclose(system$center[i, ], system$radius[i, ])
    product <- .saraRobustSum(.saraRobustBilinear(row, x_bounds))
    residual[[i]] <- .saraInferenceAdd(scaled[[i]], product, -1)
    linear[[i]] <- .saraInferenceAdd(scaled[[i]], residual[[i]])
  }
  combine <- function(parts) {
    fields <- c("center", "lower", "upper")
    setNames(lapply(fields, function(side)
      list(mantissa = vapply(parts, function(p) p[[side]]$mantissa, 0),
           exponent = vapply(parts, function(p) p[[side]]$exponent, 0))), fields)
  }

  main <- .saraRobustSum(.saraRobustBilinear(x_bounds, combine(linear)))
  squared <- .saraRobustSum(.saraRobustSquare(combine(residual)))
  k <- .saraFitMeasurePoint(geometry$inverse_factor_bound)
  remaining <- .saraOlsR02LowerOneMinus(geometry$relative_defect)
  inverse <- .saraFitMeasureRatio(.saraRobustSquare(k),
    .saraFitMeasurePoint(remaining))$upper
  correction <- .saraRobustProduct(squared$upper, inverse, 1)
  main$upper <- .saraOlsComparisonEndpoint(main$upper, correction, 1)
  .saraPosteriorIntersection(solution$energy, .saraInferenceShift(main, 2 * shift))
}


.saraRobustJointGeometry <- function(
    context, L, differences,
    refine = FALSE, cells = NULL) {

  q <- nrow(L)

  fail <- function(reason, status = "precision_insufficient")
    list(reason = reason, status = status)

  supplied <- !is.null(cells)
  if (q == 2L && !supplied)
    cells <- matrix(vector("list", 4L), 2L, 2L)

  diagonal <- if (supplied) diag(cells) else
    lapply(seq_len(q), function(i)
      .saraRobustJointCell(context, L[i, ], refine = refine))

  if (any(vapply(diagonal, function(v)
      identical(v$resolution, "certified_zero"),
      FALSE)))
    return(fail(
      "zero_restriction_variance", "singular"
    ))

  if (any(vapply(diagonal, function(v)
      is.null(v$bounds) ||
      v$bounds$lower$mantissa <= 0 ||
      v$bounds$center$mantissa <= 0,
      FALSE)))
    return(fail(
      "restriction_variance_unresolved"
    ))

  shifts <- vapply(diagonal, function(v)
    floor(v$bounds$center$exponent / 2),
    0
  )

  S <- E <- matrix(0, q, q)

  materialize <- function(part, shift) {

    if (is.null(part) ||
        length(part$mantissa) != 1L ||
        length(part$exponent) != 1L ||
        !is.finite(part$mantissa) ||
        !is.finite(part$exponent))
      return(NA_real_)

    if (part$mantissa == 0)
      return(0)

    exponent <- part$exponent - shift

    # Conservative normalized materialization domain.
    # No silently rounded-away nonzero entries.
    if (exponent < -900 || exponent > 400)
      return(NA_real_)

    value <- part$mantissa * 2^exponent

    if (!is.finite(value) || value == 0)
      return(NA_real_)

    value
  }

  for (j in seq_len(q)) {
    for (i in seq_len(j)) {

      v <- if (i == j) diagonal[[i]] else if (supplied) cells[[i, j]] else
        .saraRobustJointCell(context, L[i, ], L[j, ], refine = refine)
      if (!is.null(cells))
        cells[[i, j]] <- v

      b <- v$bounds

      if (is.null(b))
        return(fail(
          "restriction_covariance_unresolved"
        ))

      shift <- shifts[i] + shifts[j]

      values <- vapply(
        b[c("center", "lower", "upper")],
        materialize, 0,
        shift = shift
      )

      if (any(!is.finite(values)) ||
          values[2L] > values[1L] ||
          values[1L] > values[3L])
        return(fail(
          "restriction_covariance_scaling_unresolved"
        ))

      center <- values[1L]

      radius <- .saraOlsR02Upper(
        max(abs(values[-1L] - center)) +
          16 * .Machine$double.eps *
          max(abs(values)) +
          2^-1022
      )

      if (!is.finite(radius))
        return(fail(
          "restriction_covariance_bounds_unresolved"
        ))

      S[i, j] <- S[j, i] <- center
      E[i, j] <- E[j, i] <- radius
    }
  }

  scaled_differences <- Map(
    function(d, shift) {
      if (is.null(d$bounds))
        return(NULL)
      .saraInferenceShift(d$bounds, -shift)
    },
    differences, shifts
  )

  # The shared solver aligns differences to a
  # common exponent. Refuse an alignment whose
  # nonzero endpoints could be lost.
  parts <- unlist(
    lapply(scaled_differences, function(b)
      if (is.null(b)) list() else unname(b)),
    recursive = FALSE
  )

  powers <- vapply(parts, function(p)
    if (p$mantissa == 0) NA_real_
    else p$exponent, 0
  )

  powers <- powers[is.finite(powers)]

  if (length(powers) &&
      max(powers) - min(powers) > 900)
    return(fail(
      "restriction_difference_scaling_unresolved"
    ))

  solved <- .saraInferenceJointEnergy(
    S, E, scaled_differences
  )

  if (!is.null(solved$geometry)) {
    solved$geometry$scaling <-
      "power_of_two_diagonal"

    solved$geometry$shifts <- shifts
  }

  if (q == 2L && !is.null(solved$energy)) {
    solved$system <- list(center = S, radius = E, differences = scaled_differences)
    solved$cells <- cells
  }
  solved
}


.saraRegressionRobustJoint <- function(
    fit, L, null = NULL, alpha = 0.05,
    method = "HC3",
    byte_budget = 128 * 1024^2) {

  invalid <- function(code)
    .saraRegressionInvalid(
      code, "robust_joint_inference"
    )

  if (missing(L) || !is.matrix(L) ||
      !identical(class(L), c("matrix", "array")) ||
      !typeof(L) %in% c("integer", "double") ||
      nrow(L) == 0L ||
      any(!is.finite(L)))
    return(invalid("invalid_restrictions"))

  if (missing(fit) || !is.list(fit) ||
      !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))

  if (ncol(L) != fit$p ||
      !.saraInferenceProbabilityInput(alpha) ||
      (!is.null(null) &&
       !.saraOlsVector(null, nrow(L))))
    return(invalid("invalid_joint_input"))

  context <- .saraRobustInferenceContext(
    fit, method, byte_budget,
    restrictions = nrow(L)
  )

  if (!identical(context$status, "ok"))
    return(context)

  if (is.null(null))
    null <- numeric(nrow(L))

  df <- fit$df_residual

  base <- list(
    method = method,
    reference = "approximate_wald_f",
    restrictions = nrow(L),
    df_residual = df,
    alpha = alpha,
    resources = context$resources
  )

  finish <- function(
      status, code, details = list(),
      energy = NULL) {

    missing <- .saraFitMeasureMissing(
      code, status
    )

    wald <- if (is.null(energy)) missing else
      .saraInferenceReport(energy, 1e-5)

    bounds <- if (is.null(energy)) NULL else
      .saraInferencePositiveRatio(
        energy,
        .saraFitMeasurePoint(
          details$df_restriction
        )
      )

    statistic <- if (is.null(bounds)) missing else
      .saraInferenceReport(bounds, 1e-5)

    tail <- if (is.null(bounds))
      .saraInferenceNoTail(missing) else
      .saraInferenceTail(
        bounds, df, alpha,
        q = details$df_restriction
      )

    c(
      list(status = status, code = code),
      base, details,
      list(wald = wald, f = statistic),
      tail
    )
  }

  admitted <- lapply(seq_len(nrow(L)), function(i)
    .saraCovarianceAdmit(
      context$point, L[i, ]
    )
  )

  states <- vapply(admitted, "[[", "", "status")

  if (any(states == "not_estimable"))
    return(finish(
      "not_estimable",
      "nonestimable_restriction",
      list(rejected = which(
        states == "not_estimable"
      ))
    ))

  if (any(states != "ok") ||
      !.saraOlsR02ArithmeticSupported())
    return(finish(
      "precision_insufficient",
      "restriction_admission_unresolved"
    ))

  reduced <- .saraInferenceRestrictions(
    L, null
  )

  if (is.null(reduced$independent))
    return(finish(
      reduced$status, reduced$code
    ))

  keep <- reduced$independent

  q <- length(keep)

  details <- c(
    list(df_restriction = q),
    reduced[c(
      "independent",
      "redundant",
      "incompatible"
    )]
  )

  if (reduced$status != "ok")
    return(finish(
      reduced$status, reduced$code,
      details
    ))

  if (q == 0L || df == 0L)
    return(finish(
      "not_applicable",
      if (q == 0L)
        "no_independent_restrictions"
      else "no_residual_df",
      details
    ))

  if (q > fit$rank)
    return(finish(
      "singular",
      "contrast_dimension_exceeds_rank",
      details
    ))

  if (!identical(context$robust$status, "ok"))
    return(finish(
      context$robust$status,
      context$robust$code,
      details
    ))

  differences <- lapply(keep, function(i)
    .saraInferencePoint(
      context$point, L[i, ], null[i]
    )$difference
  )

  joint_context <- context$robust

  reservation <- .saraRobustJointReservation(
    joint_context,q
  )

  # Disable implicit posterior recovery in the
  # ordinary pass. No posterior attempts are
  # consumed by this geometry.

  ordinary_context <- joint_context

  ordinary_context$resources$posterior <- list(
    status = "disabled",
    reason = "ordinary_qr_pass",
    mode = "joint_ordinary",
    attempts = 0,
    allowance = 0,
    estimated_total =
      ordinary_context$resources$estimated_bytes
  )

  joint_context$resources$posterior <-
    reservation

  restrictions <- L[keep, , drop = FALSE]

  solved <- .saraRobustJointGeometry(
    ordinary_context,
    restrictions,
    differences
  )

  result <- function(solution, recovery, plan = reservation) {

    d <- c(details,list(
      geometry = solution$geometry,
      posterior_resources = plan,
      joint_recovery = recovery
    ))

    if (is.null(solution$energy))
      return(finish(
        if (is.null(solution$status))
          "precision_insufficient"
        else solution$status,
        solution$reason,d
      ))

    finish(
      "ok","ok",d,
      solution$energy
    )
  }

  # Selective algebraic diagnosis. The ordinary
  # statistical path and posterior reservation
  # are unchanged.

  if (is.null(solved$energy) &&
      identical(
        solved$reason,
        "covariance_invertibility_unresolved"
      )) {

    rb <- ordinary_context$resources

    reserved <- rb$estimated_bytes
    allowance <- rb$byte_budget

    remaining <- if (
        length(reserved) == 1L &&
        length(allowance) == 1L &&
        is.finite(reserved) &&
        is.finite(allowance) &&
        reserved >= 0 &&
        allowance >= reserved)
      allowance - reserved
    else 0

    certificate <- .saraRobustSupportSingularity(
      ordinary_context, q,
      byte_budget = min(1024^2, remaining)
    )

    if (identical(
        certificate$status,
        "certified_singular"
      )) {

      solved$status <- "singular"
      solved$reason <- certificate$code

      solved$geometry <- list(
        method = "exact_residual_support",
        singularity_certificate = certificate,
        certificate_resources = list(
          provider_budget = allowance,
          provider_estimated_bytes = reserved,
          certificate_budget = min(
            1024^2, remaining
          ),
          certificate_estimated_bytes =
            certificate$estimated_bytes
        )
      )
    }
  }

  ordinary <- result(
    solved,"ordinary"
  )

  fields <- c(
    "wald","f","p","log_p"
  )

  availability <- function(x)
    vapply(
      fields,
      function(k)
        isTRUE(x[[k]]$available),
      FALSE
    )

  before <- availability(ordinary)

  recoverable <- any(vapply(
    fields,
    function(k)
      identical(
        ordinary[[k]]$reason,
        "relative_uncertainty"
      ),
    FALSE
  ))

  accept <- function(candidate) {
    after <- availability(candidate)
    !any(before & !after) && any(!before & after) &&
      (!identical(ordinary$decision$status, "resolved") ||
       identical(candidate$decision, ordinary$decision))
  }

  # The extra enclosure is scoped to the normal two-restriction tail.
  # The original candidate and selection rule still apply elsewhere.
  lower <- ordinary$p$bounds$lower
  normal_pending <- q == 2L && all(before[c("wald", "f", "log_p")]) &&
    identical(ordinary$p$reason, "relative_uncertainty") &&
    !is.null(lower) &&
    !.saraRobustLess(lower, .saraOlsParts(.Machine$double.xmin, 0))

  variational <- function(solution, recovery, plan = reservation) {
    energy <- tryCatch(.saraRobustJointVariationalEnergy(solution),
      error = function(e) NULL)
    if (is.null(energy))
      return(NULL)
    solution$energy <- energy
    solution$geometry$energy_method <- "variational_residual"
    candidate <- result(solution, recovery, plan)
    if (accept(candidate)) candidate
  }

  if (all(before) || !recoverable || is.null(solved$energy))
    return(ordinary)

  plan <- reservation
  if (identical(plan$status, "planned")) {
    refined <- .saraRobustJointGeometry(joint_context,
      restrictions, differences, refine = TRUE)
  } else {
    if (!normal_pending)
      return(ordinary)
    candidate <- variational(solved, "ordinary")
    if (!is.null(candidate))
      return(candidate)
    if (!identical(plan$reason, "posterior_budget_exceeded"))
      return(ordinary)

    plan <- .saraRobustJointSharedReservation(joint_context)
    if (is.null(plan))
      return(ordinary)
    joint_context$resources$posterior <- plan
    cells <- tryCatch(.saraRobustJointSharedCells(joint_context, restrictions, solved$cells),
      error = function(e) NULL)
    if (is.null(cells))
      return(ordinary)
    refined <- .saraRobustJointGeometry(joint_context,
      restrictions, differences, cells = cells)
  }

  if (is.null(refined$energy))
    return(ordinary)

  intersection <- .saraPosteriorIntersection(solved$energy, refined$energy)
  if (is.null(intersection))
    return(ordinary)
  refined$energy <- intersection

  recovery <- "verified_posterior_gram"
  candidate <- result(refined, recovery, plan)
  if (accept(candidate))
    return(candidate)
  if (normal_pending) {
    candidate <- variational(refined, recovery, plan)
    if (!is.null(candidate))
      return(candidate)
  }
  ordinary

}


# Original column identity without reconstruction,
# normalization or numerical comparison tolerance.

.saraRobustBlockColumn <- function(fit, j) {

  k <- match(j, fit$retained)

  if (!is.na(k))
    return(fit$comparison_basis$design[, k])

  k <- match(j, fit$discarded)

  if (!is.na(k))
    return(
      fit$comparison_basis$discarded_design[, k]
    )

  NULL
}


.saraRobustBlockSubsetRestrictions <- function(
    reduced, full, comparison) {

  fail <- function(code)
    list(
      status = "not_available",
      code = code
    )

  if (!identical(comparison$status, "ok") ||
      !identical(
        comparison$nesting_status, "exact"
      ))
    return(fail("exact_nesting_required"))

  if (!identical(
        reduced$original_id, full$original_id
      ) ||
      !identical(reduced$y, full$y))
    return(fail("incompatible_sample"))

  q <- comparison$df_incremental

  if (q <= 0L)
    return(fail("no_positive_rank_increment"))

  if (full$rank != full$p ||
      reduced$rank != reduced$p)
    return(fail(
      "general_block_equivalence_required"
    ))

  keep <- integer(reduced$p)

  for (j in seq_len(reduced$p)) {

    column <- .saraRobustBlockColumn(
      reduced, j
    )

    if (is.null(column))
      return(fail("column_identity_unresolved"))

    candidates <- setdiff(
      seq_len(full$p), keep
    )

    matches <- candidates[vapply(
      candidates,
      function(k) {
        other <- .saraRobustBlockColumn(
          full, k
        )

        !is.null(other) &&
          identical(
            as.double(column),
            as.double(other)
          )
      },
      FALSE
    )]

    if (length(matches) != 1L)
      return(fail(
        "general_block_equivalence_required"
      ))

    keep[j] <- matches
  }

  remove <- setdiff(
    seq_len(full$p), keep
  )

  if (length(remove) != q)
    return(fail(
      "restriction_dimension_mismatch"
    ))

  L <- matrix(0, q, full$p)

  L[cbind(seq_len(q), remove)] <- 1

  list(
    status = "ok",
    code = "ok",
    L = L,
    null = numeric(q),
    retained_positions = keep,
    removed_positions = remove,
    df_restriction = q,
    certificate = "exact_original_column_subset"
  )
}


.saraRegressionRobustHierarchical <- function(
    reduced, full, intercept,
    alpha = 0.05, method = "HC3",
    byte_budget = 128 * 1024^2) {

  invalid <- function(code)
    .saraRegressionInvalid(
      code, "robust_hierarchical"
    )

  if (missing(reduced) || missing(full))
    return(invalid("invalid_fit"))

  if (missing(intercept) ||
      !.saraOlsFlag(intercept))
    return(invalid(
      "invalid_intercept_declaration"
    ))

  if (!.saraInferenceProbabilityInput(alpha))
    return(invalid(
      "invalid_probability_level"
    ))

  if (!.saraRegressionSpecScalar(method, "s") ||
      !method %in% paste0("HC", 0:4))
    return(invalid("invalid_robust_method"))

  budget <- tryCatch(
    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    ),
    error = function(e) 0
  )

  if (budget < 1)
    return(invalid("invalid_resource_budget"))

  for (fit in list(reduced, full)) {
    if (!is.list(fit) ||
        !.saraOlsSize(fit[["n"]]) ||
        !.saraOlsSize(fit[["p"]]))
      return(invalid("invalid_fit"))
  }

  # Reserve the block identity and restriction
  # workspace separately from both providers.

  resources <- .saraRegressionSpecResult({

    cost <- .saraRegressionBuilderProduct
    add <- .saraRegressionBuilderAdd

    reserve <- Reduce(add, c(
      128 * 1024,
      cost(c(64, max(reduced$n, full$n))),
      cost(c(32, full$p, full$p)),
      cost(c(256, full$p))
    ))

    # This preliminary check selects a resource
    # route only; it does not certify nesting.

    structural <- list(
      status="ok",
      nesting_status="exact",
      df_incremental=full$rank-reduced$rank
    )

    fast <- .saraRobustBlockSubsetRestrictions(
      reduced,full,structural
    )

    general <- identical(
      fast$code,
      "general_block_equivalence_required"
    )

    general_plan <- if (general)
      .saraRobustExactBlockPlan(
        reduced,full,max(0,budget-reserve)
      ) else list(
        status="not_required",
        code="ok",
        estimated_bytes=0
      )

    general_bytes <- general_plan$estimated_bytes

    remaining <- budget-reserve-general_bytes

    list(
      status = if (remaining >= 2)
        "planned" else "resource_limit",
      byte_budget = budget,
      block_workspace = reserve,
      exact_block_workspace = general_bytes,
      exact_block_plan = general_plan,
      classical_budget = max(
        0, floor(remaining/2)
      ),
      robust_budget = max(
        0, remaining-floor(remaining/2)
      )
    )
  })

  if (!identical(resources$status, "planned"))
    return(list(
      status = "resource_limit",
      code = "robust_block_budget_exceeded",
      method = method,
      resources = resources
    ))

  classical <- .saraRegressionHierarchical(
    reduced, full,
    intercept = intercept,
    alpha = alpha,
    byte_budget = resources$classical_budget
  )

  absent <- function(code)
    .saraFitMeasureMissing(code)

  finish <- function(
      status, code,
      restrictions = NULL,
      robust = NULL) {

    if (is.null(robust)) {

      missing <- absent(code)

      robust <- c(
        list(
          status = status,
          code = code,
          method = method,
          wald = missing,
          f = missing
        ),
        .saraInferenceNoTail(missing)
      )
    }

    list(
      status = status,
      code = code,
      method = method,
      classical = classical,
      restrictions = restrictions,
      robust = robust,
      resources = resources
    )
  }

  if (!identical(classical$status, "ok") ||
      is.null(classical$comparison))
    return(finish(
      classical$status,
      classical$code
    ))

  restrictions <- .saraRobustBlockRestrictions(
    reduced, full,
    classical$comparison,
    byte_budget=resources$exact_block_workspace
  )

  if (!identical(restrictions$status, "ok"))
    return(finish(
      restrictions$status,
      restrictions$code,
      restrictions
    ))

  robust <- .saraRegressionRobustJoint(
    full,
    restrictions$L,
    restrictions$null,
    alpha = alpha,
    method = method,
    byte_budget = resources$robust_budget
  )

  finish(
    robust$status,
    robust$code,
    restrictions,
    robust
  )
}



.saraRobustExactBlockPlan <- function(
    reduced,full,byte_budget) {

  fail <- function(code)
    list(
      status="disabled",
      code=code,
      estimated_bytes=0
    )

  n <- full$n
  p <- full$p
  r <- reduced$rank

  if (!.saraOlsSize(n) ||
      !.saraOlsSize(p) ||
      !.saraOlsSize(r) ||
      !.saraOlsSize(reduced$p))
    return(fail("invalid_fit"))

  if (n>512L || p>32L ||
      reduced$p>32L || r>16L)
    return(fail("exact_block_domain_limit"))

  cost <- .saraRegressionBuilderProduct
  add <- .saraRegressionBuilderAdd

  estimate <- Reduce(add,c(
    128*1024,
    cost(c(4096,n,r+p+1)),
    cost(c(512,p,p))
  ))

  if (!is.finite(estimate) ||
      estimate>byte_budget)
    return(fail("exact_block_budget_exceeded"))

  list(
    status="planned",
    code="ok",
    estimated_bytes=estimate,
    byte_budget=byte_budget,
    domain="bounded_exact_elimination"
  )
}



.saraRobustExactBlockRestrictions <- function(
    reduced,full,comparison,
    byte_budget=32*1024^2) {

  fail <- function(code)
    list(
      status="not_available",
      code=code
    )

  if (!identical(comparison$status,"ok") ||
      !identical(
        comparison$nesting_status,"exact"
      ))
    return(fail("exact_nesting_required"))

  if (!identical(
        reduced$original_id,
        full$original_id
      ) ||
      !identical(reduced$y,full$y))
    return(fail("incompatible_sample"))

  q <- comparison$df_incremental

  if (length(q)!=1L ||
      !is.finite(q) || q<=0)
    return(fail("no_positive_rank_increment"))

  n <- full$n
  r <- reduced$rank
  p <- full$p

  # Restricted prototype domain.
  # Production resource accounting is deferred
  # to C2-B.

  if (n>512L || p>32L ||
      reduced$p>32L || r>16L)
    return(fail("exact_block_domain_limit"))

  plan <- .saraRobustExactBlockPlan(
    reduced,full,byte_budget
  )

  if (!identical(plan$status,"planned"))
    return(fail(plan$code))

  estimate <- plan$estimated_bytes

  # Use every original full-model column,
  # including discarded aliases.

  X <- matrix(0,n,p)

  for (j in seq_len(p)) {

    column <- .saraRobustBlockColumn(
      full,j
    )

    if (is.null(column) ||
        length(column)!=n ||
        any(!is.finite(column)))
      return(fail(
        "column_identity_unresolved"
      ))

    X[,j] <- column
  }

  # Eliminate against the effective retained
  # reduced-model design.

  Z <- if (r==0L)
    matrix(0,n,0L) else
      reduced$comparison_basis$design

  if (!is.matrix(Z) ||
      nrow(Z)!=n ||
      ncol(Z)!=r ||
      any(!is.finite(Z)))
    return(fail(
      "reduced_basis_unavailable"
    ))

  empty <- function()
    list(
      mantissa=numeric(),
      exponent=numeric()
    )

  part <- function(x) {

    if (x==0)
      return(empty())

    .saraOlsParts(x,0)
  }

  iszero <- function(x)
    length(x$mantissa)==0L

  subtract_products <- function(
      a,b,c,d) {

    .saraOlsComparisonSum(
      .saraOlsMultiplyExpansions(a,b),
      .saraOlsMultiplyExpansions(c,d),
      -1,
      expansion=TRUE
    )
  }

  M <- cbind(Z,X)

  width <- ncol(M)

  rows <- lapply(
    seq_len(n),
    function(i)
      lapply(M[i,],part)
  )

  active <- seq_len(n)

  pivots <- integer()

  operations <- 0

  # Fraction-free exact elimination.
  # The same operations are applied to Z and X.

  for (j in seq_len(r)) {

    present <- vapply(
      active,
      function(i)
        !iszero(rows[[i]][[j]]),
      FALSE
    )

    if (!any(present))
      return(fail(
        "reduced_rank_certificate_mismatch"
      ))

    i <- active[which(present)[1L]]

    pivots <- c(pivots,i)

    for (k in active[present & active!=i]) {

      left <- rows[[i]][[j]]

      right <- rows[[k]][[j]]

      hseq <- seq.int(j+1L,width)

      replacement <- lapply(
        hseq,
        function(h)
          subtract_products(
            left,rows[[k]][[h]],
            right,rows[[i]][[h]]
          )
      )

      operations <- operations+
        length(replacement)

      if (any(lengths(lapply(
        replacement,"[[","mantissa"
      ))>32L))
        return(fail(
          "exact_block_expansion_limit"
        ))

      powers <- unlist(
        lapply(
          replacement,"[[","exponent"
        ),
        use.names=FALSE
      )

      if (length(powers)) {

        shift <- max(powers)

        if (shift-min(powers)>16384)
          return(fail(
            "exact_block_exponent_limit"
          ))

        replacement <- lapply(
          replacement,
          function(a)
            list(
              mantissa=a$mantissa,
              exponent=a$exponent-shift
            )
        )
      }

      rows[[k]][hseq] <- replacement

      rows[[k]][[j]] <- empty()
    }

    active <- active[active!=i]
  }

  if (length(pivots)!=r)
    return(fail(
      "reduced_rank_certificate_mismatch"
    ))

  # Verify that the retained transformed rows
  # annihilate the reduced basis exactly.

  for (i in active) {

    if (r>0L &&
        !all(vapply(
          rows[[i]][seq_len(r)],
          iszero,FALSE
        )))
      return(fail(
        "reduced_annihilation_failed"
      ))
  }

  candidates <- list()

  origins <- integer()

  unrepresentable <- 0L

  proportional_recovered <- 0L

  for (i in active) {

    a <- rows[[i]][r+seq_len(p)]

    if (all(vapply(a,iszero,FALSE)))
      next

    powers <- unlist(
      lapply(a,"[[","exponent"),
      use.names=FALSE
    )

    shift <- max(powers)

    v <- numeric(p)

    representable <- TRUE

    for (j in seq_len(p)) {

      b <- a[[j]]

      if (iszero(b))
        next

      # Materialize only a finite double,
      # then verify its exact binary identity.

      b$exponent <- b$exponent-shift

      if (any(b$exponent < -1074) ||
          any(b$exponent > 1023)) {

        representable <- FALSE
        break
      }

      value <- sum(
        b$mantissa*2^b$exponent
      )

      if (!is.finite(value) ||
          value==0) {

        representable <- FALSE
        break
      }

      difference <- .saraOlsComparisonSum(
        b,part(value),-1,
        expansion=TRUE
      )

      if (!iszero(difference)) {

        representable <- FALSE
        break
      }

      v[j] <- value
    }

    if (!representable) {

      recovered <-
        .saraRobustExactProportionalRow(a)

      if (is.null(recovered)) {

        unrepresentable <-
          unrepresentable+1L

        next
      }

      v <- recovered

      proportional_recovered <-
        proportional_recovered+1L
    }

    candidates[[length(candidates)+1L]] <- v

    origins <- c(origins,i)
  }

  if (!length(candidates))
    return(fail(
      "exact_block_no_representable_rows"
    ))

  C <- do.call(rbind,candidates)

  # Exact rank selection using the existing
  # restriction-elimination kernel.

  independent <- .saraInferenceRestrictions(
    C,numeric(nrow(C))
  )

  if (!identical(independent$status,"ok"))
    return(fail(
      "exact_block_rank_unresolved"
    ))

  keep <- independent$independent

  if (length(keep)!=q)
    return(fail(
      "restriction_dimension_mismatch"
    ))

  L <- C[keep,,drop=FALSE]

  list(
    status="ok",
    code="ok",
    L=L,
    null=numeric(q),
    df_restriction=q,
    certificate="exact_fraction_free_annihilator",
    pivot_rows=pivots,
    restriction_rows=origins[keep],
    candidate_rows=nrow(C),
    unrepresentable_rows=unrepresentable,
    proportional_recovered_rows=
      proportional_recovered,
    elimination_operations=operations,
    estimated_bytes=estimate
  )
}



.saraRobustBlockRestrictions <- function(
    reduced,full,comparison,
    byte_budget=32*1024^2) {

  fast <- .saraRobustBlockSubsetRestrictions(
    reduced,full,comparison
  )

  if (identical(fast$status,"ok"))
    return(fast)

  if (!identical(
        fast$code,
        "general_block_equivalence_required"
      ))
    return(fast)

  .saraRobustExactBlockRestrictions(
    reduced,full,comparison,
    byte_budget=byte_budget
  )
}



# Recover an exactly proportional representable row.
# Numerical ratios propose candidates only.
# Exact cross-products certify their equivalence.

.saraRobustExactProportionalRow <- function(a) {

  p <- length(a)

  nonzero <- which(vapply(
    a,
    function(b)
      length(b$mantissa)>0L,
    FALSE
  ))

  if (!length(nonzero))
    return(NULL)

  # A nonzero scalar multiple of a coordinate
  # vector always defines the same null space.

  if (length(nonzero)==1L) {

    v <- numeric(p)

    v[nonzero] <- 1

    return(v)
  }

  powers <- unlist(
    lapply(a,"[[","exponent"),
    use.names=FALSE
  )

  if (!length(powers) ||
      any(!is.finite(powers)) ||
      max(powers)-min(powers)>16384)
    return(NULL)

  shift <- max(powers)

  approximate <- vapply(
    a,
    function(b) {

      if (!length(b$mantissa))
        return(0)

      sum(
        b$mantissa*
          2^(b$exponent-shift)
      )
    },
    0.0
  )

  if (any(!is.finite(approximate)))
    return(NULL)

  # Prefer the largest usable pivot.

  pivots <- nonzero[
    order(
      abs(approximate[nonzero]),
      decreasing=TRUE
    )
  ]

  part <- function(x) {

    if (x==0)
      return(list(
        mantissa=numeric(),
        exponent=numeric()
      ))

    .saraOlsParts(x,0)
  }

  for (k in pivots) {

    if (approximate[k]==0)
      next

    v <- approximate/approximate[k]

    v[k] <- 1

    if (any(!is.finite(v)) ||
        any(v[nonzero]==0))
      next

    certified <- TRUE

    for (j in nonzero) {

      if (j==k)
        next

      difference <- tryCatch(

        .saraOlsComparisonSum(

          .saraOlsMultiplyExpansions(
            a[[j]],part(v[k])
          ),

          .saraOlsMultiplyExpansions(
            a[[k]],part(v[j])
          ),

          -1,
          expansion=TRUE
        ),

        error=function(e) NULL
      )

      if (is.null(difference) ||
          !is.list(difference) ||
          is.null(difference$mantissa) ||
          length(difference$mantissa)!=0L) {

        certified <- FALSE

        break
      }
    }

    if (certified)
      return(v)
  }

  NULL
}
