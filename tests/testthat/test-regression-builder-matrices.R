sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

prepare_sample <- .saraRegressionBuilderPrepareSample
stabilize <- .saraRegressionBuilderStabilizeSample
matrices <- .saraRegressionBuilderCumulativeMatrices
layout <- .saraRegressionBuilderMatrixLayout

budget <- 1e8

stable_fixture <- function(
    m = model,
    d = data,
    b = bindings,
    ids = seq_len(nrow(d)) + 100L,
    active = rep(TRUE, nrow(d)),
    original_ids = NULL) {

  p <- prepare_sample(
    m, b, d, ids, active, budget,
    original_ids = original_ids
  )

  stopifnot(
    p$status %in% c(
      "sample_prepared", "empty_sample"
    )
  )

  stabilize(p, budget)
}

multiblock <- function() {

  m <- make_model()

  m[[1L]]$counter <- "11"

  for (i in seq_along(m)) {

    row <- m[[i]]

    if (!identical(row[["kind"]], "request"))
      next

    if (row$id == "9") {

      m[[i]]$block <- "11"
      m[[i]]$position <- 1L

    } else if (row$id == "10") {

      m[[i]]$block <- "11"
      m[[i]]$position <- 2L
    }
  }

  m <- c(m, list(
    list(
      kind = "block",
      id = "11",
      position = 2L,
      label = "Block 2"
    ),
    list(
      kind = "event",
      operation = "op1",
      position = 11L,
      target = "11",
      change = "create"
    )
  ))

  checked <- .saraRegressionSpecValidate(m)

  stopifnot(!is.null(checked$model))

  checked$model
}

test_that("layout is established without allocating matrices", {

  s <- stable_fixture()

  p <- layout(s$preparation$plan)

  expect_identical(
    p$status, "matrix_layout_planned"
  )

  expect_length(p$blocks, 1L)
  expect_equal(p$blocks[["4"]]$columns, 4)
  expect_true(p$intercept)
  expect_length(p$component_order, 3L)
  expect_false(p$matrix_allocated)
  expect_false(p$fit_authorized)
})

test_that("ordinary factor and interaction matrices are exact", {

  s <- stable_fixture()

  r <- matrices(s, budget)

  expect_identical(
    r$status, "matrices_constructed"
  )

  M <- r$matrices[["4"]]

  expected <- cbind(
    1,
    data$X,
    as.double(data$F == "b"),
    data$X * as.double(data$F == "b")
  )

  expect_equal(
    unname(M$X),
    unname(expected)
  )

  expect_identical(dim(M$X), c(4L, 4L))
  expect_identical(M$original_id, 101:104)
  expect_equal(M$y, data$Y)

  expect_identical(
    colnames(M$X),
    c("intercept", "c2", "c3", "c4")
  )

  expect_true(r$matrix_allocated)
  expect_false(r$fit_authorized)
  expect_false(M$fit_authorized)
})

test_that("cumulative models share the same analytic sample", {

  m <- multiblock()

  d <- data
  d$F[2L] <- NA

  s <- stable_fixture(m, d)

  r <- matrices(s, budget)

  expect_identical(
    r$status, "matrices_constructed"
  )

  expect_identical(
    names(r$matrices), c("4", "11")
  )

  first <- r$matrices[["4"]]
  second <- r$matrices[["11"]]

  expect_identical(dim(first$X), c(3L, 2L))
  expect_identical(dim(second$X), c(3L, 4L))

  expect_identical(
    first$original_id,
    c(101L, 103L, 104L)
  )

  expect_identical(
    first$original_id,
    second$original_id
  )

  expect_identical(first$y, second$y)

  expect_identical(
    first$X,
    second$X[, 1:2, drop = FALSE]
  )

  expect_equal(
    unname(first$X),
    cbind(
      1, d$X[c(1L, 3L, 4L)]
    )
  )

  expect_identical(
    first$column_ids,
    second$column_ids[1:2]
  )

  expect_false(r$fit_authorized)
})

test_that("no intercept is added when explicitly disabled", {

  m <- make_model()
  m[[1L]]$intercept <- FALSE

  s <- stable_fixture(m)

  r <- matrices(s, budget)

  expect_identical(
    r$status, "matrices_constructed"
  )

  M <- r$matrices[["4"]]

  expect_false(M$intercept)

  expect_identical(
    dim(M$X), c(4L, 3L)
  )

  expect_false(
    "intercept" %in% colnames(M$X)
  )

  expect_equal(
    unname(M$X),
    cbind(
      data$X,
      as.double(data$F == "b"),
      data$X * as.double(data$F == "b")
    )
  )
})

test_that("rank deficient columns are preserved", {

  d <- data
  d$X <- rep(1, nrow(d))

  s <- stable_fixture(d = d)

  r <- matrices(s, budget)

  expect_identical(
    r$status, "matrices_constructed"
  )

  X <- r$matrices[["4"]]$X

  expect_equal(ncol(X), 4L)

  expect_lt(
    qr(X)$rank, ncol(X)
  )

  expect_equal(
    unname(X[, 1L]),
    unname(X[, 2L])
  )

  expect_equal(
    unname(X[, 3L]),
    unname(X[, 4L])
  )
})

test_that("single-row wide matrices are not rejected", {

  s <- stable_fixture(
    active = c(FALSE, FALSE, FALSE, TRUE)
  )

  r <- matrices(s, budget)

  expect_identical(
    r$status, "matrices_constructed"
  )

  M <- r$matrices[["4"]]

  expect_identical(
    dim(M$X), c(1L, 4L)
  )

  expect_equal(
    as.double(M$X),
    c(1, 4, 1, 4)
  )

  expect_identical(M$original_id, 104L)
  expect_equal(M$y, 8)
  expect_false(r$fit_authorized)
})

test_that("analytic order and numerical values remain aligned", {

  ids <- c(104L, 101L, 103L, 102L)

  s <- stable_fixture(
    ids = ids,
    original_ids = 101:104
  )

  r <- matrices(s, budget)

  M <- r$matrices[["4"]]

  i <- match(101:104, ids)

  expect_identical(
    M$original_id, 101:104
  )

  expect_equal(
    unname(M$X[, 2L]),
    data$X[i]
  )

  expect_equal(
    M$y,
    data$Y[i]
  )
})

test_that("matrix dimensions are checked before assembly", {

  s <- stable_fixture()

  p <- s$preparation$plan

  p$blocks[["4"]]$columns <- 5

  r <- layout(p)

  expect_identical(
    r$code,
    "inconsistent_cumulative_width"
  )
})

test_that("invalid cumulative prefixes cannot be assembled", {

  s <- stable_fixture(
    m = multiblock()
  )

  p <- s$preparation$plan

  p$blocks[["11"]]$prefix <-
    rev(p$blocks[["11"]]$prefix)

  r <- layout(p)

  expect_identical(
    r$code,
    "invalid_cumulative_prefix"
  )
})

test_that("matrix resources include all accumulated blocks", {

  s <- stable_fixture(
    m = multiblock()
  )

  r <- matrices(s, budget)

  expect_equal(
    r$resources$matrix_bytes,
    4 * (2 + 4) * 8
  )

  expect_equal(
    r$resources$estimated_bytes,
    r$resources$retained_bytes +
      r$resources$additional_bytes
  )

  expect_gt(
    r$resources$additional_bytes,
    r$resources$matrix_bytes
  )

  expect_length(r$resources$blocks, 2L)
})

test_that("matrix aggregate resource limits are mandatory", {

  s <- stable_fixture()

  full <- matrices(s, budget)

  limit <- full$resources$estimated_bytes

  a <- matrices(s, limit)

  b <- matrices(s, limit - 1)

  expect_identical(
    a$status, "matrices_constructed"
  )

  expect_identical(
    b$status, "resource_limit"
  )

  expect_identical(
    b$code, "cumulative_matrix_resource_blocked"
  )

  expect_false(b$matrix_allocated)
  expect_false(b$fit_authorized)
  expect_null(b[["matrices"]])
})

test_that("invalid numerical payload cannot reach matrix assembly", {

  s <- stable_fixture()

  key <- names(s$evaluation$components)[1L]

  s$evaluation$components[[key]]$
    matrix[1L, 1L] <- Inf

  r <- matrices(s, budget)

  expect_identical(
    r$code,
    "invalid_stable_numerical_object"
  )
})

test_that("empty samples cannot construct model matrices", {

  s <- stable_fixture(
    active = rep(FALSE, 4L)
  )

  r <- matrices(s, budget)

  expect_identical(
    r$status, "empty_sample"
  )

  expect_null(r[["matrices"]])
  expect_length(r$original_id, 0L)
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("cumulative construction is deterministic and immutable", {

  s <- stable_fixture()

  before <- serialize(s, NULL)

  a <- matrices(s, budget)
  b <- matrices(s, budget)

  expect_identical(a, b)
  expect_identical(serialize(s, NULL), before)
})

transfer <- .saraRegressionBuilderTransfer

test_that("transfer preserves matrices and final sample identity", {

  s <- stable_fixture()

  r <- transfer(s, budget)

  expect_identical(r$status, "transfer_prepared")

  expect_identical(r$original_id, 101:104)

  expect_equal(r$response, data$Y)

  expect_length(r$models, 1L)
  expect_length(r$column_catalog, 4L)

  expect_identical(
    r$sample_metadata$original_id,
    r$original_id
  )

  expect_false(r$fit_authorized)
  expect_false(r$execution_context_authorized)

  expected <- matrices(s, budget)

  expect_identical(
    r$models[["4"]]$X,
    expected$matrices[["4"]]$X
  )
})

test_that("every numerical column has structural provenance", {

  s <- stable_fixture()

  r <- transfer(s, budget)

  catalog <- r$column_catalog

  expect_identical(
    names(catalog),
    c("intercept", "c2", "c3", "c4")
  )

  expect_identical(
    catalog[["intercept"]]$kind,
    "intercept"
  )

  expect_length(
    catalog[["intercept"]]$operands, 0L
  )

  expect_length(catalog[["c2"]]$operands, 1L)
  expect_length(catalog[["c3"]]$operands, 1L)
  expect_length(catalog[["c4"]]$operands, 2L)

  for (column in catalog[-1L]) {

    component <-
      s$preparation$plan$components[[
        column$component_key
      ]]

    expect_identical(
      column$structural_provenance,
      component$provenance
    )

    for (op in column$operands) {

      expect_true(
        op$basis_key %in%
          names(r$fitted_parameters)
      )

      expect_gte(op$basis_column, 1L)
    }
  }
})

test_that("column provenance reconstructs the numerical values", {

  s <- stable_fixture()

  r <- transfer(s, budget)

  X <- r$models[["4"]]$X

  for (column in r$column_catalog) {

    expected <- rep(
      1, length(r$original_id)
    )

    for (op in column$operands) {

      basis <- s$evaluation$bases[[
        op$basis_key
      ]]

      expected <- expected *
        as.double(
          basis$matrix[, op$basis_column]
        )
    }

    expect_equal(
      as.double(X[, column$position]),
      expected
    )
  }
})

test_that("column identities persist across cumulative models", {

  s <- stable_fixture(
    m = multiblock()
  )

  r <- transfer(s, budget)

  first <- r$models[["4"]]
  second <- r$models[["11"]]

  expect_identical(
    first$column_map,
    second$column_map[1:2]
  )

  expect_identical(
    first$column_map[["c2"]]$first_block,
    "4"
  )

  expect_identical(
    second$column_map[["c3"]]$first_block,
    "11"
  )

  expect_identical(
    second$column_map[["c4"]]$first_block,
    "11"
  )

  expect_identical(
    first$original_id,
    second$original_id
  )
})

test_that("F1-C arguments preserve the complete design without fitting", {

  s <- stable_fixture()

  r <- transfer(s, budget)

  M <- r$models[["4"]]

  expect_identical(
    names(M$fit_arguments),
    c("X", "y", "original_id")
  )

  expect_identical(M$fit_arguments$X, M$X)
  expect_identical(M$fit_arguments$y, M$y)

  expect_identical(
    M$fit_arguments$original_id,
    M$original_id
  )

  expect_false(M$fit_authorized)
  expect_false(r$fit_authorized)
})

test_that("fitted parameters are transported without reestimation", {

  s <- stable_fixture()

  r <- transfer(s, budget)

  expect_identical(
    r$fitted_parameters,
    lapply(
      s$evaluation$bases,
      function(b) b$basis
    )
  )

  expect_identical(
    names(r$fitted_parameters),
    names(s$preparation$plan$bases)
  )
})

test_that("transfer supports explicitly disabled intercept", {

  m <- make_model()

  m[[1L]]$intercept <- FALSE

  s <- stable_fixture(m)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  expect_identical(
    names(r$column_catalog),
    c("c1", "c2", "c3")
  )

  expect_true(all(vapply(
    r$column_catalog,
    function(c) c$kind == "component",
    FALSE
  )))
})

test_that("invalid operand provenance cannot reach transfer", {

  s <- stable_fixture()

  keys <- names(
    s$evaluation$components
  )

  key <- tail(keys, 1L)

  s$evaluation$components[[key]]$
    provenance[1L, 1L] <- 99L

  r <- transfer(s, budget)

  expect_identical(
    r$code,
    "invalid_column_operand_index"
  )
})

test_that("transfer has a mandatory additional resource gate", {

  s <- stable_fixture()

  r <- transfer(s, 1)

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code,
    "transfer_metadata_budget_exceeded"
  )

  expect_null(r[["models"]])
  expect_false(r$fit_authorized)
})

test_that("transfer is unavailable for an empty sample", {

  s <- stable_fixture(
    active = rep(FALSE, 4L)
  )

  r <- transfer(s, budget)

  expect_identical(r$status, "empty_sample")
  expect_length(r$original_id, 0L)
  expect_null(r[["models"]])
  expect_false(r$fit_authorized)
})

test_that("transfer is deterministic and immutable", {

  s <- stable_fixture()

  before <- serialize(s, NULL)

  a <- transfer(s, budget)
  b <- transfer(s, budget)

  expect_identical(a, b)
  expect_identical(serialize(s, NULL), before)
})

marginality_fixture <- function(
    polynomial_interaction = FALSE) {

  m <- make_model()

  if (polynomial_interaction) {

    # Transform the existing X term into a cubic
    # ordinary basis. Its interaction with F
    # must expand all required marginal terms.

    for (i in seq_along(m)) {

      if (identical(m[[i]][["kind"]], "term") &&
          identical(m[[i]][["id"]], "5"))
        m[[i]]$family <- "ordinary"
    }

    m <- c(m, list(
      list(
        kind = "integer_parameter",
        owner = "5",
        position = 1L,
        key = "degree",
        value = 3L
      )
    ))

  } else {

    # Retain X, F and their linear interaction.
    # Add an independent cubic term.

    m[[1L]]$counter <- "12"

    m <- c(m, list(
      list(
        kind = "term",
        id = "11",
        family = "ordinary"
      ),
      list(
        kind = "operand",
        owner = "11",
        position = 1L,
        target = "2"
      ),
      list(
        kind = "integer_parameter",
        owner = "11",
        position = 1L,
        key = "degree",
        value = 3L
      ),
      list(
        kind = "request",
        id = "12",
        block = "4",
        term = "11",
        position = 4L,
        origin = "test"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 11L,
        target = "11",
        change = "create"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 12L,
        target = "12",
        change = "create"
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked[["model"]])) {

    print(checked)

    stop("Invalid marginality fixture")
  }

  checked$model
}

marginality_data <- function() {

  x <- rep(seq(-2, 2, length.out = 9L), 2L)
  z <- rep(c(0, 1), each = 9L)

  data.frame(
    Y = 2 + x + 0.4*x^2 + z + sin(x),
    X = x,
    F = factor(
      ifelse(z == 0, "a", "b"),
      levels = c("a", "b")
    )
  )
}

column_signature <- function(column) {

  if (identical(column$kind, "intercept"))
    return("1")

  parts <- vapply(
    column$operands,
    function(op) {

      if (op$family == "power")
        return(paste0("X", op$atom$degree))

      if (op$family == "factor")
        return("Z")

      stop("Unexpected test operand family")
    },
    ""
  )

  paste(sort(parts), collapse = "*")
}

reference_columns <- function(d) {

  x <- d$X
  z <- as.double(d$F == "b")

  cbind(
    "1" = 1,
    "X1" = x,
    "Z" = z,
    "X1*Z" = x*z,
    "X2" = x^2,
    "X3" = x^3,
    "X2*Z" = x^2*z,
    "X3*Z" = x^3*z
  )
}

test_that("independent cubic and linear interaction use six columns", {

  m <- marginality_fixture(FALSE)
  d <- marginality_data()

  s <- stable_fixture(m, d)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  M <- r$models[["4"]]

  signatures <- unname(vapply(
    r$column_catalog,
    column_signature,
    ""
  ))

  expected <- c(
    "1", "X1", "Z", "X1*Z", "X2", "X3"
  )

  expect_identical(
    dim(M$X), c(18L, 6L)
  )

  expect_setequal(signatures, expected)

  expect_false(anyDuplicated(signatures) > 0)

  expect_false("X2*Z" %in% signatures)
  expect_false("X3*Z" %in% signatures)

  reference <- reference_columns(d)

  expect_equal(
    unname(M$X),
    unname(reference[, signatures, drop = FALSE])
  )

  expect_equal(qr(M$X)$rank, 6L)

  expect_false(r$fit_authorized)
})

test_that("strong cubic interaction requires all eight columns", {

  m <- marginality_fixture(TRUE)
  d <- marginality_data()

  s <- stable_fixture(m, d)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  M <- r$models[["4"]]

  signatures <- unname(vapply(
    r$column_catalog,
    column_signature,
    ""
  ))

  expected <- c(
    "1", "X1", "Z", "X1*Z",
    "X2", "X3", "X2*Z", "X3*Z"
  )

  expect_identical(
    dim(M$X), c(18L, 8L)
  )

  expect_setequal(signatures, expected)

  expect_false(anyDuplicated(signatures) > 0)

  reference <- reference_columns(d)

  expect_equal(
    unname(M$X),
    unname(reference[, signatures, drop = FALSE])
  )

  expect_equal(qr(M$X)$rank, 8L)

  expect_false(r$fit_authorized)
})

test_that("six-column and eight-column models remain effectively nested", {

  d <- marginality_data()

  a <- transfer(
    stable_fixture(
      marginality_fixture(FALSE), d
    ),
    budget
  )

  b <- transfer(
    stable_fixture(
      marginality_fixture(TRUE), d
    ),
    budget
  )

  A <- a$models[["4"]]$X
  B <- b$models[["4"]]$X

  sa <- unname(vapply(
    a$column_catalog,
    column_signature,
    ""
  ))

  sb <- unname(vapply(
    b$column_catalog,
    column_signature,
    ""
  ))

  expect_identical(a$original_id, b$original_id)
  expect_identical(a$response, b$response)

  expect_true(all(sa %in% sb))

  expect_equal(
    unname(A),
    unname(B[, match(sa, sb), drop = FALSE])
  )

  expect_equal(
    qr(cbind(A, B))$rank,
    qr(B)$rank
  )

  expect_equal(
    qr(B)$rank - qr(A)$rank,
    2L
  )
})

additional_block_fixture <- function(
    redundant_request = FALSE) {

  m <- make_model()

  m[[1L]]$counter <-
    if (redundant_request) "12" else "11"

  m <- c(m, list(
    list(
      kind = "block",
      id = "11",
      position = 2L,
      label = "Block 2"
    ),
    list(
      kind = "event",
      operation = "op1",
      position = 11L,
      target = "11",
      change = "create"
    )
  ))

  if (redundant_request) {

    m <- c(m, list(
      list(
        kind = "request",
        id = "12",
        block = "11",
        term = "5",
        position = 1L,
        origin = "test"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 12L,
        target = "12",
        change = "create"
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked[["model"]])) {

    print(checked)

    stop("Invalid additional-block fixture")
  }

  checked$model
}

test_that("empty subsequent blocks preserve the cumulative design", {

  m <- additional_block_fixture(FALSE)

  s <- stable_fixture(m)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  expect_identical(
    names(r$models), c("4", "11")
  )

  a <- r$models[["4"]]
  b <- r$models[["11"]]

  expect_true(b$empty)

  expect_identical(a$X, b$X)
  expect_identical(a$y, b$y)
  expect_identical(a$original_id, b$original_id)
  expect_identical(a$column_map, b$column_map)

  expect_length(b$added_components, 0L)
})

test_that("redundant requests do not create extra numerical columns", {

  m <- additional_block_fixture(TRUE)

  s <- stable_fixture(m)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  a <- r$models[["4"]]
  b <- r$models[["11"]]

  expect_true(b$unchanged)

  expect_identical(a$X, b$X)

  expect_identical(
    a$column_ids, b$column_ids
  )

  expect_identical(
    a$component_keys, b$component_keys
  )

  expect_length(b$added_components, 0L)
  expect_equal(ncol(b$X), 4L)
})

test_that("an empty first block can represent an intercept-only model", {

  m <- multiblock()

  for (i in seq_along(m)) {

    row <- m[[i]]

    if (!identical(row[["kind"]], "request"))
      next

    if (row$id == "8") {

      m[[i]]$block <- "11"
      m[[i]]$position <- 1L

    } else if (row$id == "9") {

      m[[i]]$position <- 2L

    } else if (row$id == "10") {

      m[[i]]$position <- 3L
    }
  }

  checked <- .saraRegressionSpecValidate(m)

  expect_false(is.null(checked$model))

  s <- stable_fixture(checked$model)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  a <- r$models[["4"]]
  b <- r$models[["11"]]

  expect_true(a$empty)

  expect_identical(
    dim(a$X), c(4L, 1L)
  )

  expect_equal(
    as.double(a$X), rep(1, 4L)
  )

  expect_identical(
    a$column_ids, "intercept"
  )

  expect_identical(
    a$X, b$X[, 1L, drop = FALSE]
  )

  expect_identical(
    a$original_id, b$original_id
  )
})

functional_fixture <- function(
    family, parameters) {

  m <- make_model()

  for (i in seq_along(m)) {

    if (identical(m[[i]][["kind"]], "term") &&
        identical(m[[i]][["id"]], "5"))
      m[[i]]$family <- family
  }

  for (j in seq_along(parameters)) {

    value <- parameters[[j]]

    kind <- if (is.integer(value)) {

      "integer_parameter"

    } else if (is.character(value)) {

      "text_parameter"

    } else if (is.logical(value)) {

      "bool_parameter"

    } else {

      "number_parameter"
    }

    m <- c(m, list(
      list(
        kind = kind,
        owner = "5",
        position = as.integer(j),
        key = names(parameters)[j],
        value = value
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked[["model"]])) {

    print(checked)

    stop("Invalid functional fixture")
  }

  checked$model
}

check_functional_design <- function(
    m, d, reference_basis) {

  s <- stable_fixture(m, d)

  r <- transfer(s, budget)

  expect_identical(
    r$status, "transfer_prepared"
  )

  M <- r$models[["4"]]

  q <- ncol(reference_basis)
  z <- as.double(d$F == "b")

  expect_equal(ncol(M$X), 2*q + 2)

  for (column in r$column_catalog) {

    expected <- rep(1, nrow(d))

    for (op in column$operands) {

      if (op$family == "factor") {

        expected <- expected*z

      } else {

        expected <- expected *
          reference_basis[, op$basis_column]
      }
    }

    expect_equal(
      as.double(M$X[, column$position]),
      as.double(expected),
      tolerance = 1e-10
    )
  }

  expect_identical(
    M$original_id, r$original_id
  )

  expect_false(r$fit_authorized)
}

test_that("orthogonal basis interactions preserve every column", {

  d <- marginality_data()

  m <- functional_fixture(
    "orthogonal",
    list(degree = 3L)
  )

  reference <- stats::poly(
    d$X, degree = 3L
  )

  check_functional_design(
    m, d, reference
  )
})

test_that("natural spline interactions preserve effective columns", {

  d <- marginality_data()

  m <- functional_fixture(
    "natural_spline",
    list(
      mode = "automatic",
      df = 3L
    )
  )

  reference <- splines::ns(
    d$X, df = 3L
  )

  check_functional_design(
    m, d, reference
  )
})

test_that("B-spline interactions preserve effective columns", {

  d <- marginality_data()

  m <- functional_fixture(
    "b_spline",
    list(
      mode = "automatic",
      df = 4L
    )
  )

  reference <- splines::bs(
    d$X, df = 4L
  )

  check_functional_design(
    m, d, reference
  )
})

fit_transferred <- function(model) {

  stopifnot(
    identical(model$fit_authorized, FALSE)
  )

  # Test-only invocation of the accepted F1-C engine.
  do.call(
    .saraRegressionFit,
    model$fit_arguments
  )
}

test_that("F1-C consumes the transferred full-rank design", {

  d <- marginality_data()

  r <- transfer(
    stable_fixture(
      marginality_fixture(TRUE), d
    ),
    budget
  )

  expect_identical(
    r$status, "transfer_prepared"
  )

  M <- r$models[["4"]]

  fit <- fit_transferred(M)

  reference <- stats::lm.fit(M$X, M$y)

  expect_identical(fit$status, "ok")

  expect_identical(fit$original_id, M$original_id)

  expect_equal(fit$n, 18L)
  expect_equal(fit$p, 8L)
  expect_equal(fit$rank, 8L)
  expect_equal(fit$df_residual, 10L)

  # D68/D72: identification does not imply
  # numerical resolution of every magnitude.

  unresolved_beta <- 6:8
  resolved_beta <- 1:5

  expect_identical(
    which(is.na(fit$beta_reference)),
    unresolved_beta
  )

  expect_identical(
    fit$resolution$beta_reference,
    c(rep("resolved", 5L),
      rep("precision_insufficient", 3L))
  )

  expect_true(all(
    abs(reference$coefficients[unresolved_beta])
      < 1e-12
  ))

  expect_equal(
    fit$beta_reference[resolved_beta],
    unname(reference$coefficients[resolved_beta]),
    tolerance = 1e-9
  )

  expect_equal(
    fit$fitted,
    unname(reference$fitted.values),
    tolerance = 1e-9
  )

  unresolved_residuals <- c(5L, 14L)

  resolved_residuals <- setdiff(
    seq_len(18L), unresolved_residuals
  )

  expect_identical(
    which(is.na(fit$residuals)),
    unresolved_residuals
  )

  expect_identical(
    fit$original_id[unresolved_residuals],
    c(105L, 114L)
  )

  expected_resolution <- rep(
    "resolved", 18L
  )

  expected_resolution[unresolved_residuals] <-
    "precision_insufficient"

  expect_identical(
    fit$resolution$residuals,
    expected_resolution
  )

  expect_true(all(
    abs(reference$residuals[unresolved_residuals])
      < 1e-12
  ))

  expect_equal(
    fit$residuals[resolved_residuals],
    unname(reference$residuals[resolved_residuals]),
    tolerance = 1e-9
  )

  expect_equal(
    fit$rss,
    sum(reference$residuals^2),
    tolerance = 1e-9
  )

  expect_true(all(fit$identifiable))

  expect_identical(
    fit$column_names,
    M$column_ids
  )

  expect_false(r$fit_authorized)
})

test_that("F1-C verifies nesting of six and eight column models", {

  d <- marginality_data()

  z <- as.double(d$F == "b")

  d$Y <- 2 + d$X +
    0.4*d$X^2 + z +
    0.8*d$X^2*z +
    sin(d$X) + 0.15*cos(3*d$X)

  a <- transfer(
    stable_fixture(
      marginality_fixture(FALSE), d
    ),
    budget
  )

  b <- transfer(
    stable_fixture(
      marginality_fixture(TRUE), d
    ),
    budget
  )

  reduced <- fit_transferred(
    a$models[["4"]]
  )

  full <- fit_transferred(
    b$models[["4"]]
  )

  expect_identical(reduced$status, "ok")
  expect_identical(full$status, "ok")

  expect_identical(
    reduced$original_id,
    full$original_id
  )

  expect_identical(reduced$y, full$y)

  expect_equal(reduced$rank, 6L)
  expect_equal(full$rank, 8L)

  comparison <- .saraRegressionCompare(
    reduced, full
  )

  expect_identical(comparison$status, "ok")

  expect_true(comparison$nested)

  expect_equal(
    comparison$rank_reduced, 6L
  )

  expect_equal(
    comparison$rank_full, 8L
  )

  expect_equal(
    comparison$df_incremental, 2L
  )

  expect_equal(
    comparison$df_residual, 10L
  )

  expect_true(
    comparison$hierarchical_eligible
  )

  expect_identical(
    comparison$delta_status, "ok"
  )

  expect_gt(comparison$delta_rss, 0)

  reference_a <- stats::lm.fit(
    a$models[["4"]]$X, d$Y
  )

  reference_b <- stats::lm.fit(
    b$models[["4"]]$X, d$Y
  )

  reference_delta <-
    sum(reference_a$residuals^2) -
    sum(reference_b$residuals^2)

  expect_equal(
    comparison$delta_rss,
    reference_delta,
    tolerance = 1e-9
  )

  expect_false(a$fit_authorized)
  expect_false(b$fit_authorized)
})

test_that("F1-C compares actual cumulative blocks on common rows", {

  d <- marginality_data()

  d$F[3L] <- NA
  d$Y[7L] <- NA_real_

  r <- transfer(
    stable_fixture(multiblock(), d),
    budget
  )

  expect_identical(
    r$status, "transfer_prepared"
  )

  first <- r$models[["4"]]
  second <- r$models[["11"]]

  a <- fit_transferred(first)
  b <- fit_transferred(second)

  expect_identical(a$status, "ok")
  expect_identical(b$status, "ok")

  expect_equal(a$n, 16L)
  expect_equal(b$n, 16L)

  expect_equal(a$rank, 2L)
  expect_equal(b$rank, 4L)

  expect_identical(
    a$original_id,
    b$original_id
  )

  expect_identical(a$y, b$y)

  expect_false(
    any(c(103L, 107L) %in% a$original_id)
  )

  comparison <- .saraRegressionCompare(a, b)

  expect_identical(comparison$status, "ok")

  expect_true(comparison$nested)

  expect_equal(
    comparison$df_incremental, 2L
  )

  expect_equal(
    comparison$df_residual, 12L
  )

  expect_true(
    comparison$hierarchical_eligible
  )

  reference_a <- stats::lm.fit(first$X, first$y)
  reference_b <- stats::lm.fit(second$X, second$y)

  expect_equal(
    comparison$delta_rss,
    sum(reference_a$residuals^2) -
      sum(reference_b$residuals^2),
    tolerance = 1e-9
  )
})

test_that("rank deficiency remains the responsibility of F1-C", {

  d <- data

  d$X <- rep(1, nrow(d))

  d$Y <- c(2, 5, 3, 7)

  r <- transfer(
    stable_fixture(d = d),
    budget
  )

  M <- r$models[["4"]]

  fit <- fit_transferred(M)

  expect_identical(fit$status, "ok")

  expect_equal(ncol(M$X), 4L)
  expect_equal(fit$p, 4L)
  expect_equal(fit$rank, 2L)

  expect_equal(fit$df_residual, 2L)

  expect_identical(
    unname(fit$identifiable),
    rep(FALSE, 4L)
  )

  expect_equal(
    length(fit$discarded), 2L
  )

  expect_length(M$column_map, 4L)

  reference <- stats::lm.fit(M$X, M$y)

  expect_equal(
    fit$fitted,
    unname(reference$fitted.values),
    tolerance = 1e-9
  )

  expect_equal(
    fit$rss,
    sum(reference$residuals^2),
    tolerance = 1e-9
  )

  expect_false(r$fit_authorized)
})

test_that("transferred column order supports estimability queries", {

  d <- data
  d$X <- rep(1, nrow(d))
  d$Y <- c(2, 5, 3, 7)

  r <- transfer(
    stable_fixture(d = d),
    budget
  )

  M <- r$models[["4"]]

  fit <- fit_transferred(M)

  # Individual coefficient queries, followed by
  # two estimable sums of aliased coefficients.

  L <- rbind(
    diag(4),
    c(1, 1, 0, 0),
    c(0, 0, 1, 1)
  )

  colnames(L) <- M$column_ids

  e <- .saraRegressionEstimability(fit, L)

  v <- .saraRegressionEvaluate(fit, L)

  expect_identical(e$status, "ok")
  expect_identical(v$status, "ok")

  expect_length(e$rows, 6L)
  expect_length(v$rows, 6L)

  expected <- c(rep(FALSE, 4L), TRUE, TRUE)

  expect_identical(
    vapply(e$rows, function(row) row$estimable, FALSE),
    expected
  )

  expect_identical(
    vapply(v$rows, function(row) row$estimable, FALSE),
    expected
  )

  expect_identical(
    vapply(e$rows, function(row) row$status, ""),
    c(rep("not_estimable", 4L), "ok", "ok")
  )

  expect_equal(
    vapply(e$rows[1:4], function(row) row$distance, 0),
    rep(1/sqrt(2), 4L),
    tolerance = 1e-10
  )

  expect_true(all(
    vapply(e$rows[5:6], function(row) row$distance, 0)
      <= fit$tolerance
  ))

  expect_true(all(is.na(
    vapply(v$rows[1:4], function(row) row$value, 0)
  )))

  expect_identical(
    vapply(v$rows, function(row) row$value_status, ""),
    c(rep("not_available", 4L), "ok", "ok")
  )

  expect_identical(
    vapply(v$rows[1:4], function(row) row$value_reason, ""),
    rep("not_estimable", 4L)
  )

  expect_identical(
    vapply(v$rows, function(row) row$value_resolution, ""),
    c(rep("not_available", 4L), "resolved", "resolved")
  )

  expect_equal(
    vapply(v$rows[5:6], function(row) row$value, 0),
    c(2.5, 3.5),
    tolerance = 1e-10
  )

  expect_true(all(vapply(
    e$rows[1:4],
    function(row) is.null(row$coordinates),
    FALSE
  )))

  expect_false(r$fit_authorized)
})

test_that("in-range permuted provenance is rejected", {

  d <- marginality_data()

  m <- functional_fixture(
    "orthogonal",
    list(degree = 3L)
  )

  s <- stable_fixture(m, d)

  keys <- names(s$preparation$plan$components)

  key <- keys[
    vapply(
      s$preparation$plan$components,
      function(c) length(c$operands) > 1L,
      FALSE
    )
  ][1L]

  provenance <-
    s$evaluation$components[[key]]$provenance

  expect_gt(nrow(provenance), 1L)

  s$evaluation$components[[key]]$provenance <-
    provenance[
      rev(seq_len(nrow(provenance))),
      , drop = FALSE
    ]

  r <- transfer(s, budget)

  expect_identical(
    r$code,
    "inconsistent_column_product_order"
  )
})

test_that("repeated in-range product indices are rejected", {

  d <- marginality_data()

  m <- functional_fixture(
    "orthogonal",
    list(degree = 3L)
  )

  s <- stable_fixture(m, d)

  keys <- names(s$preparation$plan$components)

  key <- keys[
    vapply(
      s$preparation$plan$components,
      function(c) length(c$operands) > 1L,
      FALSE
    )
  ][1L]

  provenance <-
    s$evaluation$components[[key]]$provenance

  expect_gt(nrow(provenance), 1L)

  provenance[2L, ] <- provenance[1L, ]

  s$evaluation$components[[key]]$provenance <-
    provenance

  r <- transfer(s, budget)

  expect_identical(
    r$code,
    "inconsistent_column_product_order"
  )
})

test_that("F1-C resolves ordinary full-rank transferred magnitudes", {

  d <- marginality_data()

  z <- as.double(d$F == "b")

  d$Y <- 2 +
    1.3*d$X +
    0.4*d$X^2 -
    0.25*d$X^3 +
    1.1*z +
    0.7*d$X*z +
    0.8*d$X^2*z -
    0.35*d$X^3*z +
    0.13*cos(2.7*d$X) +
    0.07*sin(3.1*d$X + 0.4*z)

  r <- transfer(
    stable_fixture(
      marginality_fixture(TRUE),
      d
    ),
    budget
  )

  expect_identical(
    r$status, "transfer_prepared"
  )

  M <- r$models[["4"]]

  fit <- fit_transferred(M)

  reference <- stats::lm.fit(
    M$X, M$y
  )

  expect_identical(fit$status, "ok")

  expect_identical(
    fit$original_id, M$original_id
  )

  expect_equal(fit$n, 18L)
  expect_equal(fit$p, 8L)
  expect_equal(fit$rank, 8L)

  expect_equal(
    fit$df_residual, 10L
  )

  expect_true(all(fit$identifiable))

  expect_false(anyNA(
    fit$beta_reference
  ))

  expect_false(anyNA(
    fit$residuals
  ))

  expect_identical(
    fit$resolution$beta_reference,
    rep("resolved", 8L)
  )

  expect_identical(
    fit$resolution$residuals,
    rep("resolved", 18L)
  )

  expect_equal(
    fit$beta_reference,
    unname(reference$coefficients),
    tolerance = 1e-9
  )

  expect_equal(
    fit$fitted,
    unname(reference$fitted.values),
    tolerance = 1e-9
  )

  expect_equal(
    fit$residuals,
    unname(reference$residuals),
    tolerance = 1e-9
  )

  expect_equal(
    fit$rss,
    sum(reference$residuals^2),
    tolerance = 1e-9
  )

  expect_equal(
    fit$sigma2,
    sum(reference$residuals^2)/10,
    tolerance = 1e-9
  )

  expect_identical(
    fit$resolution$rss, "resolved"
  )

  expect_identical(
    fit$column_names,
    M$column_ids
  )

  expect_false(r$fit_authorized)
  expect_false(r$execution_context_authorized)
})
