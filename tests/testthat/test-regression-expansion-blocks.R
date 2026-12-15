sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

blocks_expand <- .saraRegressionExpansionBlocks
intrinsic <- .saraRegressionExpansionIntrinsic
request_expand <- .saraRegressionExpansionRequest
pow <- .saraRegressionExpansionPower
prod <- .saraRegressionExpansionProduct
pkey <- .saraRegressionExpansionKey

make_identity <- function(atoms) {
  p <- prod(atoms)
  list(
    status = "identified",
    term = "test",
    source_atoms = atoms,
    product = p,
    key = pkey(p),
    warnings = character()
  )
}

degrees <- function(result) {
  vapply(result$products, function(item) {
    item$product$atoms[[1L]]$degree
  }, 0)
}

test_that("ordinary bases remain complete in restricted mode", {
  id <- make_identity(list(pow("2", 3)))

  r <- request_expand(id, "restricted")

  expect_identical(r$status, "expanded")
  expect_identical(degrees(r), c(1, 2, 3))
  expect_true(all(vapply(r$products, function(p) {
    p$explicit
  }, FALSE)))
  expect_identical(r$combinations, 3)
})

test_that("restricted interactions omit marginality not basis components", {
  id <- make_identity(list(pow("2", 2), pow("3")))

  r <- request_expand(id, "restricted")

  expected <- c(
    pkey(prod(list(pow("2"), pow("3")))),
    pkey(prod(list(pow("2", 2), pow("3"))))
  )

  expect_length(r$products, 2L)
  expect_setequal(
    vapply(r$products, function(p) p$key, ""),
    expected
  )

  strong <- request_expand(id, "strong")

  expect_length(strong$products, 5L)

  explicit <- Filter(
    function(p) p$explicit, strong$products
  )

  expect_setequal(
    vapply(explicit, function(p) p$key, ""),
    expected
  )
})

test_that("products of compatible bases retain intrinsic powers", {
  id <- make_identity(list(
    pow("2", 2), pow("2", 3)
  ))

  r <- request_expand(id, "restricted")

  expect_identical(degrees(r), as.double(2:5))
  expect_identical(r$combinations, 6)

  s <- request_expand(id, "strong")

  expect_identical(degrees(s), as.double(1:5))
  expect_identical(
    vapply(s$products, function(p) p$explicit, FALSE),
    c(FALSE, TRUE, TRUE, TRUE, TRUE)
  )
})

test_that("functional bases and factors remain intact", {
  f <- list(family = "factor", variable = "3")

  spline <- list(
    family = "natural_spline",
    variable = "4",
    parameters = list(df = 4L)
  )

  id <- make_identity(list(pow("2", 2), f, spline))
  r <- request_expand(id, "restricted")

  expect_length(r$products, 2L)

  expect_true(all(vapply(r$products, function(p) {
    length(p$product$atoms) == 3L
  }, FALSE)))

  expect_length(
    request_expand(id, "strong")$products,
    11L
  )
})

test_that("distinct centers remain distinct in products", {
  id <- make_identity(list(
    pow("2", 2, FALSE),
    pow("2", 2, TRUE)
  ))

  r <- request_expand(id, "restricted")

  expect_length(r$products, 4L)

  expect_true(all(vapply(r$products, function(p) {
    length(p$product$atoms) == 2L
  }, FALSE)))
})

test_that("accumulation deduplicates components and keeps provenance", {
  before <- model
  r <- blocks_expand(model)

  expect_identical(r$status, "expanded")
  expect_identical(model, before)

  expect_length(r$blocks, 1L)
  expect_length(r$requests, 3L)
  expect_length(r$components, 3L)

  expect_length(r$blocks[["4"]]$added, 3L)
  expect_length(r$blocks[["4"]]$prefix, 3L)

  expect_identical(r$predictor_variables, c("2", "3"))
  expect_identical(r$required_variables, c("1", "2", "3"))

  expect_length(r$requests[["10"]]$redundant, 2L)
  expect_length(r$requests[["10"]]$explicit, 1L)
  expect_length(r$requests[["10"]]$automatic, 2L)

  expect_false(r$requests[["10"]]$fully_redundant)

  expect_identical(
    r$resources$unique_components, 3L
  )

  expect_identical(
    r$resources$planned_combinations,
    r$resources$visited_combinations
  )
})

# Construct independent valid declarations.
# This is fixture construction, not a B.3 transition.

multiblock_model <- function(
    reverse = FALSE) {

  m <- model

  for (i in seq_along(m)) {
    row <- m[[i]]

    if (row$kind == "header")
      m[[i]]$counter <- "12"

    if (row$kind == "request") {
      if (row$id == "10") {
        m[[i]]$block <- if (reverse) "12" else "4"
        m[[i]]$position <- 1L
      } else {
        m[[i]]$block <- if (reverse) "4" else "12"
        m[[i]]$position <- if (row$id == "8") 1L else 2L
      }
    }
  }

  m <- c(m, list(
    list(kind = "block", id = "11",
         position = 2L, label = "Empty block"),
    list(kind = "block", id = "12",
         position = 3L, label = "Block 3"),
    list(kind = "event", operation = "op1",
         position = 11L, target = "11", change = "create"),
    list(kind = "event", operation = "op1",
         position = 12L, target = "12", change = "create")
  ))


  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked$model)) {
    print(checked)
    stop("Invalid multiblock fixture")
  }

  checked$model
}

test_that("empty blocks and historical prefixes are preserved", {
  m <- multiblock_model()
  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_identical(names(r$blocks), c("4", "11", "12"))

  expect_length(r$blocks[["4"]]$added, 3L)
  expect_true(r$blocks[["11"]]$empty)
  expect_true(r$blocks[["11"]]$unchanged)

  expect_identical(
    r$blocks[["11"]]$prefix,
    r$blocks[["4"]]$prefix
  )

  expect_false(r$blocks[["12"]]$empty)
  expect_true(r$blocks[["12"]]$unchanged)

  expect_true(r$requests[["8"]]$fully_redundant)
  expect_true(r$requests[["9"]]$fully_redundant)

  k <- r$requests[["8"]]$explicit[[1L]]
  component <- r$components[[k]]

  expect_false(component$first$explicit)
  expect_identical(component$first$block, "4")

  expect_length(component$provenance, 2L)
  expect_true(component$provenance[[2L]]$explicit)

  expect_identical(
    component$provenance[[2L]]$block, "12"
  )
})

test_that("reordering reconstructs first inclusion and prefixes", {
  a <- blocks_expand(multiblock_model())
  b <- blocks_expand(multiblock_model(reverse = TRUE))

  expect_setequal(names(a$components), names(b$components))

  expect_length(b$blocks[["4"]]$prefix, 2L)
  expect_length(b$blocks[["11"]]$prefix, 2L)
  expect_length(b$blocks[["12"]]$added, 1L)

  k <- b$requests[["8"]]$explicit[[1L]]

  expect_true(b$components[[k]]$first$explicit)
  expect_false(a$components[[k]]$first$explicit)
})

test_that("aggregate limits reject before block materialization", {
  r <- blocks_expand(model, budget = 5L)

  expect_identical(r$status, "resource_limit")
  expect_identical(
    r$code, "aggregate_expansion_budget_exceeded"
  )
  expect_null(r$blocks)
  expect_null(r$components)

  r <- blocks_expand(model, byte_budget = 1)

  expect_identical(r$status, "resource_limit")
  expect_identical(
    r$code, "expansion_byte_budget_exceeded"
  )
  expect_null(r$components)

  good <- blocks_expand(model)
  limit <- as.integer(good$resources$planned_combinations)

  expect_identical(
    blocks_expand(model, budget = limit)$status,
    "expanded"
  )

  expect_identical(
    blocks_expand(model, budget = limit - 1L)$status,
    "resource_limit"
  )
})

test_that("invalid and empty models are handled structurally", {
  expect_identical(
    blocks_expand(NULL)$code, "invalid_model"
  )

  expect_identical(
    blocks_expand(model, budget = 0L)$code,
    "invalid_expansion_budget"
  )

  expect_identical(
    blocks_expand(model, byte_budget = Inf)$code,
    "invalid_byte_budget"
  )

  m <- .saraRegressionSpecEmpty(
    "blocks-test", "fixture"
  )$model

  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_length(r$blocks, 0L)
  expect_length(r$components, 0L)
  expect_length(r$required_variables, 0L)
  expect_equal(r$resources$planned_combinations, 0)
})

# Independent declaration with selected requests omitted.
# Renumbering here creates a new fixture, not an edit.

subset_request_fixture <- function(keep) {
  m <- model

  omitted <- c("8", "9", "10")
  omitted <- setdiff(omitted, keep)

  m <- Filter(function(row) {
    if (row$kind == "request")
      return(!row$id %in% omitted)

    if (row$kind == "event")
      return(!row$target %in% omitted)

    TRUE
  }, m)

  roots <- Filter(function(row) {
    !is.null(row$id)
  }, m)

  ids <- vapply(roots, function(row) row$id, "")
  map <- setNames(as.character(seq_along(ids)), ids)

  event_position <- 0L
  request_position <- 0L

  for (i in seq_along(m)) {
    row <- m[[i]]

    if (!is.null(row$id))
      row$id <- unname(map[[row$id]])

    if (row$kind == "header")
      row$counter <- as.character(length(ids))

    if (row$kind == "event") {
      event_position <- event_position + 1L
      row$position <- event_position
      row$target <- unname(map[[row$target]])
    }

    if (row$kind == "request") {
      request_position <- request_position + 1L
      row$position <- request_position
    }

    m[[i]] <- row
  }

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked$model)) {
    print(checked)
    stop("Invalid subset fixture")
  }

  checked$model
}

test_that("removing explicit requests preserves required components", {
  full <- blocks_expand(model)
  m <- subset_request_fixture("10")
  reduced <- blocks_expand(m)

  expect_identical(reduced$status, "expanded")
  expect_length(reduced$requests, 1L)
  expect_length(reduced$components, 3L)

  expect_setequal(
    names(reduced$components),
    names(full$components)
  )

  expect_identical(
    reduced$required_variables,
    full$required_variables
  )

  req <- reduced$requests[[1L]]

  expect_length(req$explicit, 1L)
  expect_length(req$automatic, 2L)
  expect_length(req$redundant, 0L)

  expect_true(all(lengths(lapply(
    reduced$components,
    function(p) p$provenance
  )) == 1L))
})

test_that("unrequested library terms do not require predictors", {
  m <- subset_request_fixture("8")
  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_length(r$components, 1L)
  expect_identical(r$predictor_variables, "2")
  expect_identical(r$required_variables, c("1", "2"))

  expect_length(
    .saraRegressionExpansionIndex(m)$terms, 3L
  )
})

test_that("restricted mode omits unrequested marginal effects", {
  m <- subset_request_fixture("10")
  m[[1L]]$hierarchy <- "restricted"

  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_length(r$components, 1L)
  expect_length(r$requests[[1L]]$automatic, 0L)
  expect_identical(r$predictor_variables, c("2", "3"))

  expect_true(
    "restricted_hierarchy" %in% r$warnings
  )
})

test_that("structural expansion is deterministic", {
  m <- multiblock_model()
  a <- blocks_expand(m)
  b <- blocks_expand(m)

  expect_identical(a, b)

  shuffled <- c(m[1L], rev(m[-1L]))

  expect_identical(a, blocks_expand(shuffled))
})

test_that("estimated byte budget has an exact accounting boundary", {
  r <- blocks_expand(model)
  cost <- r$resources$estimated_bytes

  expect_true(is.finite(cost))
  expect_gt(cost, 0)

  expect_identical(
    blocks_expand(model, byte_budget = cost)$status,
    "expanded"
  )

  denied <- blocks_expand(model, byte_budget = cost - 1)

  expect_identical(denied$status, "resource_limit")
  expect_null(denied$components)
  expect_null(denied$blocks)
})

test_that("large intrinsic bases are rejected before enumeration", {
  id <- make_identity(list(
    pow("2", 1000000000)
  ))

  r <- intrinsic(id, budget = 100L)

  expect_identical(r$status, "resource_limit")
  expect_null(r$products)

  id <- make_identity(list(
    pow("2", 100),
    pow("3", 100)
  ))

  r <- intrinsic(id, budget = 9999L)

  expect_identical(r$status, "resource_limit")
  expect_null(r$products)
})

test_that("repeated functional factors retain product multiplicity", {
  f <- list(family = "factor", variable = "3")

  s <- list(
    family = "natural_spline",
    variable = "2",
    parameters = list(df = 4L)
  )

  for (atom in list(f, s)) {
    id <- make_identity(list(atom, atom))

    r <- request_expand(id, "restricted")

    expect_length(r$products, 1L)
    expect_length(r$products[[1L]]$product$atoms, 2L)

    r <- request_expand(id, "strong")

    expect_length(r$products, 2L)

    expect_identical(
      vapply(r$products, function(p) p$explicit, FALSE),
      c(FALSE, TRUE)
    )
  }
})

test_that("individual and accumulated expansion use identical semantics", {
  index <- .saraRegressionExpansionIndex(model)
  r <- blocks_expand(model)

  for (rid in names(r$requests)) {
    req <- r$requests[[rid]]

    individual <- .saraRegressionExpansionTerm(
      index, req$term
    )

    expect_identical(individual$status, "expanded")

    expect_identical(
      vapply(individual$products, function(p) p$key, ""),
      req$effective
    )

    explicit <- Filter(
      function(p) p$explicit,
      individual$products
    )

    expect_identical(
      vapply(explicit, function(p) p$key, ""),
      req$explicit
    )
  }
})

test_that("individual expansion checks combined enumeration cost", {
  id <- make_identity(list(pow("2", 3)))

  # Three intrinsic and four strong combinations.
  expect_identical(
    request_expand(id, "strong", budget = 6L)$status,
    "resource_limit"
  )

  expect_null(
    request_expand(id, "strong", budget = 6L)$products
  )

  r <- request_expand(id, "strong", budget = 7L)

  expect_identical(r$status, "expanded")
  expect_identical(r$combinations, 7)

  expect_identical(
    request_expand(id, "unknown")$code,
    "invalid_hierarchy"
  )

  expect_identical(
    request_expand(list(), "strong")$code,
    "invalid_term_identity"
  )
})

# Add roots to a fresh independent declaration.
# No production editing or retirement semantics.

append_fixture_roots <- function(m, roots) {
  counter <- as.integer(m[[1L]]$counter)

  for (i in seq_along(roots)) {
    id <- as.character(counter + i)

    stopifnot(identical(roots[[i]]$id, id))

    m <- c(m, list(
      roots[[i]],
      list(
        kind = "event",
        operation = "op1",
        position = counter + i,
        target = id,
        change = "create"
      )
    ))
  }

  m[[1L]]$counter <- as.character(
    counter + length(roots)
  )

  m
}

many_requests_fixture <- function(n = 100L) {
  m <- model

  for (i in seq_len(n)) {
    a <- as.integer(m[[1L]]$counter) + 1L
    b <- a + 1L

    m <- append_fixture_roots(m, list(
      list(
        kind = "block",
        id = as.character(a),
        position = i + 1L,
        label = paste("Repeated", i)
      ),
      list(
        kind = "request",
        id = as.character(b),
        block = as.character(a),
        term = "7",
        position = 1L,
        origin = "test"
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked$model)) {
    print(checked)
    stop("Invalid repeated-request fixture")
  }

  checked$model
}

test_that("many redundant requests retain all provenance", {
  m <- many_requests_fixture()
  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_length(r$blocks, 101L)
  expect_length(r$requests, 103L)
  expect_length(r$components, 3L)

  expect_true(all(vapply(r$blocks[-1L],
    function(b) b$unchanged, FALSE
  )))

  expect_true(all(vapply(r$requests[-(1:3)],
    function(q) q$fully_redundant, FALSE
  )))

  expect_identical(
    sum(lengths(lapply(
      r$components, function(p) p$provenance
    ))),
    305L
  )

  expect_identical(
    r$resources$planned_combinations,
    r$resources$visited_combinations
  )

  expect_identical(
    r$resources$unique_components, 3L
  )

  denied <- blocks_expand(m, budget = 100L)

  expect_identical(denied$status, "resource_limit")
  expect_null(denied$components)
  expect_null(denied$blocks)
})

test_that("T56 structural protection blocks large Cartesian products", {
  atoms <- lapply(1:6, function(i) {
    pow(as.character(i), 8)
  })

  id <- make_identity(atoms)

  expect_equal(
    prod_numeric <- base::prod(
      .saraRegressionExpansionStrongSizes(id)
    ),
    531441
  )

  expect_equal(prod_numeric * 10000 * 8, 42515280000)

  r <- request_expand(id, "strong", budget = 1000L)

  expect_identical(r$status, "resource_limit")
  expect_null(r$products)

  huge <- make_identity(lapply(1:16, function(i) {
    pow(as.character(i), 8)
  }))

  r <- request_expand(
    huge, "strong",
    budget = .Machine$integer.max
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r$products)
})

test_that("different parameterizations across requests are retained", {
  m <- append_fixture_roots(model, list(
    list(kind = "term", id = "11",
         family = "ordinary"),
    list(kind = "request", id = "12",
         block = "4", term = "11",
         position = 4L, origin = "test")
  ))

  m <- c(m, list(
    list(
      kind = "operand", owner = "11",
      position = 1L, target = "2"
    ),
    list(
      kind = "integer_parameter", owner = "11",
      key = "degree", position = 1L, value = 2L
    ),
    list(
      kind = "bool_parameter", owner = "11",
      key = "centered", position = 2L, value = TRUE
    )
  ))

  r <- blocks_expand(m)

  expect_identical(r$status, "expanded")
  expect_length(r$components, 5L)
  expect_identical(r$multiple_forms, "2")

  expect_true(
    "possible_functional_redundancy" %in% r$warnings
  )

  expect_length(r$requests[["12"]]$explicit, 2L)
  expect_length(r$requests[["12"]]$automatic, 0L)
})
