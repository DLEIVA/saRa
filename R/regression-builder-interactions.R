# F2-C.2-E: row-wise products and local basis reuse.
# Structural deduplication remains the responsibility
# of F2-B.2.

.saraRegressionBuilderInteraction <- function(
    bases, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(bases) || length(bases) < 2L)
      .saraRegressionSpecFail(
        "invalid_interaction_operands",
        "basis.interaction"
      )

    for (b in bases) {

      if (!is.list(b) ||
          !b[["status"]] %in%
            c("basis_fitted", "evaluated"))
        .saraRegressionSpecFail(
          "invalid_interaction_basis",
          "basis.interaction"
        )

      m <- b[["matrix"]]
      valid <- b[["row_valid"]]

      if (!is.matrix(m) ||
          !typeof(m) %in% c("double", "integer") ||
          !is.logical(valid) ||
          length(valid) != nrow(m) ||
          anyNA(valid))
        .saraRegressionSpecFail(
          "invalid_interaction_basis",
          "basis.interaction"
        )

      if (any(!is.finite(m[valid, , drop = FALSE])))
        .saraRegressionSpecFail(
          "inconsistent_interaction_validity",
          "basis.interaction"
        )
    }

    rows <- vapply(
      bases,
      function(b) nrow(b[["matrix"]]),
      0L
    )

    if (length(unique(rows)) != 1L)
      .saraRegressionSpecFail(
        "incompatible_interaction_rows",
        "basis.interaction"
      )

    n <- rows[[1L]]

    widths <- unname(vapply(
      bases,
      function(b) ncol(b[["matrix"]]),
      0L
    ))

    width <- .saraRegressionBuilderProduct(
      widths
    )

    resources <- .saraRegressionBuilderResourcePlan(
      rows = n,
      columns = width,
      byte_budget = byte_budget,
      matrix_copies = 4L,
      include_qr = FALSE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "interaction_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    # Estimate temporary vectors and column provenance.
    temporary_bytes <- .saraRegressionBuilderAdd(
      .saraRegressionBuilderProduct(c(n, 8, 8)),
      .saraRegressionBuilderProduct(
        c(width, length(bases), 8, 4)
      )
    )

    total <- .saraRegressionBuilderAdd(
      resources$estimated_bytes,
      temporary_bytes
    )

    resources$temporary_bytes <- temporary_bytes
    resources$total_basis_bytes <- total

    if (total > byte_budget)
      return(list(
        status = "resource_limit",
        code = "interaction_resource_budget_exceeded",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    operand_valid <- Reduce(
      `&`,
      lapply(bases, function(b) b[["row_valid"]])
    )

    row_valid <- operand_valid

    values <- matrix(
      NA_real_,
      nrow = n,
      ncol = width
    )

    # Column provenance: one operand column index
    # per interaction column and operand.
    provenance <- matrix(
      integer(),
      nrow = 0L,
      ncol = length(bases)
    )

    if (width > 0) {

      provenance <- matrix(
        0L,
        nrow = width,
        ncol = length(bases)
      )

      colnames(values) <- paste0(
        "interaction_", seq_len(width)
      )

      # Last operand varies fastest.
      indices <- rep.int(1L, length(bases))

      for (j in seq_len(width)) {

        provenance[j, ] <- indices

        v <- rep.int(1, n)

        for (k in seq_along(bases)) {

          v <- v * bases[[k]][["matrix"]][
            , indices[[k]]
          ]
        }

        valid <- operand_valid & is.finite(v)

        values[valid, j] <- v[valid]

        row_valid <- row_valid & valid

        # Advance the mixed-radix column index.
        for (k in rev(seq_along(indices))) {

          if (indices[[k]] < widths[[k]]) {

            indices[[k]] <- indices[[k]] + 1L
            break

          } else {
            indices[[k]] <- 1L
          }
        }
      }
    }

    reasons <- rep.int("valid", n)

    reasons[!operand_valid] <-
      "invalid_interaction_operand"

    reasons[operand_valid & !row_valid] <-
      "invalid_transform"

    list(
      status = "evaluated",
      matrix = values,
      row_valid = unname(row_valid),
      input_valid = unname(operand_valid),
      transform_valid = unname(row_valid),
      reasons = reasons,
      operand_widths = widths,
      provenance = provenance,
      resources = resources,
      fit_authorized = FALSE
    )
  })
}

# A cache is scoped to one sample/evaluation context.
# The caller must provide canonical structural keys.
# A new sample requires a new cache.

.saraRegressionBuilderBasisCache <- function() {

  entries <- new.env(
    hash = TRUE,
    parent = emptyenv()
  )

  hits <- 0L
  misses <- 0L

  get_basis <- function(key, constructor) {

    if (!.saraRegressionSpecScalar(key, "s") ||
        !nzchar(key) ||
        !is.function(constructor))
      stop("Invalid basis cache request")

    if (exists(
      key, envir = entries, inherits = FALSE
    )) {

      hits <<- hits + 1L

      return(get(
        key, envir = entries, inherits = FALSE
      ))
    }

    misses <<- misses + 1L

    result <- constructor()

    # Do not cache unsuccessful constructions.
    if (is.list(result) &&
        identical(
          result[["status"]],
          "basis_fitted"
        ))
      assign(key, result, envir = entries)

    result
  }

  stats <- function() {

    list(
      hits = hits,
      misses = misses,
      entries = length(ls(
        entries, all.names = TRUE
      ))
    )
  }

  list(
    get_basis = get_basis,
    stats = stats
  )
}
