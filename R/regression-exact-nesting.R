# Bounded exact nesting recovery for D65.
# Complementary certificate; no rank changes.
# Resource estimates are provisional D125.


.saraD65OriginalColumn <- function(fit,j) {

  k <- match(j,fit$retained)

  if (!is.na(k))
    return(
      fit$comparison_basis$design[,k]
    )

  k <- match(j,fit$discarded)

  if (!is.na(k) &&
      is.matrix(
        fit$comparison_basis$discarded_design
      ))
    return(
      fit$comparison_basis$discarded_design[,k]
    )

  NULL
}



# Diagnostic only.
# No production function is overridden.

.saraD65ExactRank <- function(
    M,
    byte_budget=32*1024^2,
    operation_limit=1000000) {

  fail <- function(code,operations=0)
    list(
      status="not_available",
      code=code,
      rank=NA_integer_,
      operations=operations
    )

  if (!is.matrix(M) ||
      !is.numeric(M) ||
      any(!is.finite(M)))
    return(fail("invalid_matrix"))

  n <- nrow(M)
  p <- ncol(M)

  if (n>512L || p>64L)
    return(fail("domain_limit"))

  estimate <- 128*1024+
    4096*n*(p+1)+
    512*p*p

  if (!is.finite(estimate) ||
      estimate>byte_budget)
    return(fail("resource_limit"))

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

  if (n==0L || p==0L)
    return(list(
      status="ok",
      code="ok",
      rank=0L,
      pivot_rows=integer(),
      pivot_columns=integer(),
      operations=0,
      estimated_bytes=estimate
    ))

  rows <- lapply(
    seq_len(n),
    function(i)
      lapply(M[i,],part)
  )

  active <- seq_len(n)

  pivot_rows <- integer()
  pivot_columns <- integer()

  operations <- 0

  for (j in seq_len(p)) {

    if (!length(active))
      break

    present <- vapply(
      active,
      function(i)
        !iszero(rows[[i]][[j]]),
      FALSE
    )

    if (!any(present))
      next

    i <- active[which(present)[1L]]

    pivot_rows <- c(pivot_rows,i)

    pivot_columns <- c(pivot_columns,j)

    if (j<p) {

      hseq <- seq.int(j+1L,p)

      for (k in active[present & active!=i]) {

        left <- rows[[i]][[j]]

        right <- rows[[k]][[j]]

        if (operations+length(hseq)>
            operation_limit)
          return(fail(
            "operation_limit",operations
          ))

        replacement <- lapply(
          hseq,
          function(h) {

            .saraOlsComparisonSum(

              .saraOlsMultiplyExpansions(
                left,rows[[k]][[h]]
              ),

              .saraOlsMultiplyExpansions(
                right,rows[[i]][[h]]
              ),

              -1,
              expansion=TRUE
            )
          }
        )

        operations <- operations+
          length(replacement)

        if (any(lengths(lapply(
          replacement,"[[","mantissa"
        ))>32L))
          return(fail(
            "expansion_limit",operations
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
              "exponent_limit",operations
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

    } else {

      for (k in active[present & active!=i])
        rows[[k]][[j]] <- empty()
    }

    active <- active[active!=i]
  }

  residual_zero <- all(vapply(
    active,
    function(i)
      all(vapply(
        rows[[i]],iszero,FALSE
      )),
    FALSE
  ))

  if (!residual_zero)
    return(fail(
      "nonzero_remainder",operations
    ))

  list(
    status="ok",
    code="ok",
    rank=length(pivot_rows),
    pivot_rows=pivot_rows,
    pivot_columns=pivot_columns,
    operations=operations,
    estimated_bytes=estimate,
    certificate="exact_fraction_free_rank"
  )
}


# Experimental certificate.
# Original and effective spaces must agree.

.saraD65ExactNesting <- function(
    reduced,full,
    byte_budget=32*1024^2,
    operation_limit=1000000) {

  fail <- function(code)
    list(
      status="not_available",
      code=code,
      exact=FALSE
    )

  if (!identical(
        reduced$original_id,
        full$original_id
      ) ||
      !identical(reduced$y,full$y))
    return(fail("incompatible_sample"))

  if (reduced$rank>full$rank)
    return(fail("negative_rank_increment"))

  n <- full$n

  if (n>512L ||
      full$p>32L ||
      reduced$p>32L ||
      full$rank>16L ||
      reduced$rank>16L)
    return(fail("domain_limit"))

  reconstruct <- function(fit) {

    X <- matrix(0,fit$n,fit$p)

    for (j in seq_len(fit$p)) {

      column <- .saraD65OriginalColumn(
        fit,j
      )

      if (is.null(column) ||
          length(column)!=fit$n ||
          any(!is.finite(column)))
        return(NULL)

      X[,j] <- column
    }

    X
  }

  F <- reconstruct(full)

  R <- reconstruct(reduced)

  if (is.null(F) || is.null(R))
    return(fail("original_basis_unavailable"))

  FE <- if (full$rank==0L)
    matrix(0,n,0L) else
      full$comparison_basis$design

  RE <- if (reduced$rank==0L)
    matrix(0,n,0L) else
      reduced$comparison_basis$design

  if (!is.matrix(FE) ||
      !is.matrix(RE) ||
      nrow(FE)!=n ||
      nrow(RE)!=n ||
      ncol(FE)!=full$rank ||
      ncol(RE)!=reduced$rank)
    return(fail("effective_basis_unavailable"))

  remaining <- operation_limit

  ranks <- list()

  matrices <- list(

    effective_full=FE,

    effective_reduced=RE,

    full_identity=cbind(FE,F),

    reduced_identity=cbind(RE,R),

    effective_union=cbind(FE,RE)
  )

  for (name in names(matrices)) {

    cert <- .saraD65ExactRank(
      matrices[[name]],
      byte_budget=byte_budget,
      operation_limit=remaining
    )

    if (!identical(cert$status,"ok"))
      return(fail(cert$code))

    ranks[[name]] <- cert

    remaining <- remaining-cert$operations
  }

  v <- vapply(
    ranks,function(x)x$rank,0L
  )

  if (v["effective_full"]!=full$rank ||
      v["effective_reduced"]!=reduced$rank ||
      v["full_identity"]!=full$rank ||
      v["reduced_identity"]!=reduced$rank)
    return(fail("effective_rank_mismatch"))

  if (v["effective_union"]!=full$rank)
    return(fail("exact_inclusion_not_proven"))

  list(
    status="ok",
    code="ok",
    exact=TRUE,
    certificate="exact_fraction_free_nesting",
    ranks=v,
    operations=operation_limit-remaining,
    peak_rank_workspace=max(vapply(
      ranks,
      function(x)x$estimated_bytes,
      0.0
    ))
  )
}


.saraD65ExactPlan <- function(
    reduced,full,byte_budget) {

  fail <- function(code)
    list(
      status="not_available",
      code=code,
      estimated_bytes=NA_real_
    )

  if (!is.numeric(byte_budget) ||
      length(byte_budget)!=1L ||
      !is.finite(byte_budget) ||
      byte_budget<0)
    return(fail("invalid_budget"))

  n <- full$n
  p <- full$p
  k <- reduced$p
  r <- full$rank
  s <- reduced$rank

  dimensions <- c(n,p,k,r,s)

  if (length(dimensions)!=5L ||
      any(!is.finite(dimensions)) ||
      any(dimensions<0) ||
      any(dimensions!=floor(dimensions)))
    return(fail("invalid_dimensions"))

  if (n>512L || p>32L || k>32L ||
      r>16L || s>16L)
    return(fail("domain_limit"))

  if (reduced$n!=n || s>r ||
      r>p || s>k ||
      r>n || s>n)
    return(fail("incompatible_dimensions"))

  widths <- c(r,s,r+p,s+k,r+s)

  # Account for simultaneous materialized
  # matrices, reconstruction and rank workspace.

  matrix_bytes <- 64*n*(
    p+k+sum(widths)+1
  )

  rank_bytes <- max(
    128*1024+
      4096*n*(widths+1)+
      512*widths^2
  )

  # Provisional allowance for exact arithmetic
  # intermediates, separate from stored rows.

  temporary_bytes <- 8*1024^2

  required <- matrix_bytes+
    rank_bytes+
    temporary_bytes+
    256*1024

  if (!is.finite(required) ||
      required>byte_budget)
    return(list(
      status="not_available",
      code="resource_limit",
      estimated_bytes=required,
      byte_budget=byte_budget
    ))

  list(
    status="planned",
    code="ok",
    estimated_bytes=required,
    byte_budget=byte_budget,
    matrix_bytes=matrix_bytes,
    rank_bytes=rank_bytes,
    temporary_bytes=temporary_bytes,
    pair_limit=100000,
    operation_limit=100000,
    operand_limit=32L,
    product_pair_limit=1024
  )
}

.saraD65BoundedNesting <- function(
    reduced,full,byte_budget) {

  plan <- .saraD65ExactPlan(
    reduced,full,byte_budget
  )

  if (!identical(plan$status,"planned"))
    return(list(
      status="not_available",
      code=plan$code,
      exact=FALSE,
      resources=plan,
      pair_products=0
    ))

  state <- new.env(parent=emptyenv())

  state$pairs <- 0

  state$peak <- 0

  state$calls <- 0

  original_multiply <-
    .saraOlsMultiplyExpansions

  bridge <- new.env(
    parent=environment(
      .saraD65ExactRank
    )
  )

  bridge$.saraOlsMultiplyExpansions <-
    function(a,b,...) {

      na <- length(a$mantissa)

      nb <- length(b$mantissa)

      pairs <- as.double(na)*nb

      if (na>plan$operand_limit ||
          nb>plan$operand_limit ||
          pairs>plan$product_pair_limit ||
          pairs>plan$pair_limit-state$pairs) {

        stop(structure(
          list(
            message="exact_pair_limit",
            call=NULL
          ),
          class=c(
            "sara_exact_pair_limit",
            "error","condition"
          )
        ))
      }

      state$pairs <- state$pairs+pairs

      state$peak <- max(
        state$peak,pairs
      )

      state$calls <- state$calls+1

      original_multiply(a,b,...)
    }

  rank <- .saraD65ExactRank

  environment(rank) <- bridge

  bridge$.saraD65ExactRank <-
    rank

  nesting <- .saraD65ExactNesting

  environment(nesting) <- bridge

  answer <- tryCatch(

    nesting(
      reduced,full,
      byte_budget=plan$rank_bytes,
      operation_limit=plan$operation_limit
    ),

    sara_exact_pair_limit=function(e)
      list(
        status="not_available",
        code="exact_pair_limit",
        exact=FALSE
      )
  )

  answer$resources <- plan

  answer$pair_products <- state$pairs

  answer$peak_pair_products <- state$peak

  answer$multiplication_calls <- state$calls

  answer
}
