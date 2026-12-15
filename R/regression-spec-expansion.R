# Derived structural identities.
# Persistent IDs and requested records are never modified.

.saraRegressionExpansionKey <- function(x) {
  bytes <- serialize(x, NULL, ascii = FALSE, version = 2L)
  paste(sprintf("%02x", as.integer(bytes)), collapse = "")
}

.saraRegressionExpansionParameters <- function(rows) {
  if (!length(rows))
    return(list())

  positions <- .saraRegressionSpecColumn(
    rows, "position", 0L
  )

  rows <- rows[order(positions, method = "radix")]

  keys <- .saraRegressionSpecColumn(rows, "key")
  result <- list()

  for (key in sort(unique(keys), method = "radix")) {

    selected <- rows[keys == key]

    if (key == "knot") {
      result[[key]] <- vapply(
        selected, function(row) row$value, 0
      )
    } else {
      result[[key]] <- selected[[1L]]$value
    }
  }

  result
}

.saraRegressionExpansionPower <- function(
    variable, degree = 1, centered = FALSE) {

  list(
    family = "power",
    variable = variable,
    degree = as.double(degree),
    centered = centered
  )
}

.saraRegressionExpansionAtom <- function(
    term, variable, parameters) {

  switch(
    term$family,

    original = {
      if (variable$role == "covariate")
        .saraRegressionExpansionPower(variable$id)
      else
        list(
          family = "factor",
          variable = variable$id
        )
    },

    ordinary = {
      centered <- parameters$centered

      if (is.null(centered))
        centered <- FALSE

      .saraRegressionExpansionPower(
        variable$id,
        parameters$degree,
        centered
      )
    },

    orthogonal =,
    natural_spline =,
    b_spline = {
      list(
        family = term$family,
        variable = variable$id,
        parameters = parameters
      )
    },

    .saraRegressionSpecFail(
      "unsupported_expansion_family",
      "term.family",
      term$id
    )
  )
}

.saraRegressionExpansionProduct <- function(atoms) {

  if (!length(atoms))
    .saraRegressionSpecFail(
      "empty_product", "expansion.product"
    )

  merged <- list()

  for (atom in atoms) {

    index <- integer()

    if (atom$family == "power") {

      compatible <- vapply(
        merged,
        function(previous) {
          identical(previous$family, "power") &&
            identical(previous$variable, atom$variable) &&
            identical(previous$centered, atom$centered)
        },
        logical(1)
      )

      index <- which(compatible)
    }

    if (length(index)) {

      j <- index[[1L]]

      degree <- merged[[j]]$degree + atom$degree

      if (!is.finite(degree) ||
          degree > .Machine$integer.max)
        .saraRegressionSpecFail(
          "expansion_degree_capacity",
          "expansion.degree",
          degree,
          status = "resource_limit"
        )

      merged[[j]]$degree <- degree

    } else {

      merged[[length(merged) + 1L]] <- atom
    }
  }

  keys <- vapply(
    merged,
    .saraRegressionExpansionKey,
    ""
  )

  merged <- merged[order(keys, method = "radix")]

  list(atoms = merged)
}

.saraRegressionExpansionIndex <- function(model) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    graph <- checked$graph
    rows <- checked$model

    select <- function(kind) {
      Filter(
        function(row) {
          row$kind == kind &&
            row$id %in% graph$active
        },
        rows
      )
    }

    variables <- select("variable")
    terms <- select("term")
    requests <- select("request")

    names(variables) <- .saraRegressionSpecColumn(
      variables, "id"
    )

    names(terms) <- .saraRegressionSpecColumn(
      terms, "id"
    )

    names(requests) <- .saraRegressionSpecColumn(
      requests, "id"
    )

    parameter_rows <- Filter(
      function(row) {
        row$kind %in% c(
          "integer_parameter",
          "number_parameter",
          "bool_parameter",
          "text_parameter"
        )
      },
      rows
    )

    owners <- .saraRegressionSpecColumn(
      parameter_rows, "owner"
    )

    parameters <- split(parameter_rows, owners)

    atoms <- list()

    for (id in names(terms)) {

      term <- terms[[id]]

      if (term$family == "interaction")
        next

      variable <- variables[[
        graph$dependencies[[id]][[1L]]
      ]]

      param <- .saraRegressionExpansionParameters(
        parameters[[id]]
      )

      atoms[[id]] <- .saraRegressionExpansionAtom(
        term, variable, param
      )
    }

    list(
      status = "indexed",
      model = rows,
      graph = graph,
      variables = variables,
      terms = terms,
      requests = requests,
      atoms = atoms,
      hierarchy = rows[[1L]]$hierarchy,
      intercept = rows[[1L]]$intercept
    )
  })
}

.saraRegressionExpansionIdentity <- function(index, id) {

  .saraRegressionSpecResult({

    if (!identical(index$status, "indexed"))
      .saraRegressionSpecFail(
        "invalid_expansion_index",
        "expansion.index"
      )

    if (!.saraRegressionSpecScalar(id, "s") ||
        !id %in% names(index$terms))
      .saraRegressionSpecFail(
        "unknown_expansion_term",
        "expansion.term"
      )

    term <- index$terms[[id]]

    operands <- if (term$family == "interaction")
      index$graph$dependencies[[id]]
    else
      id

    atoms <- unname(index$atoms[operands])

    product <- .saraRegressionExpansionProduct(atoms)

    variables <- vapply(
      product$atoms,
      function(atom) atom$variable,
      ""
    )

    warnings <- character()

    if (anyDuplicated(variables))
      warnings <- c(
        warnings,
        "possible_functional_redundancy"
      )

    list(
      status = "identified",
      term = id,
      family = term$family,
      operands = operands,
      source_atoms = atoms,
      product = product,
      key = .saraRegressionExpansionKey(product),
      variables = sort(
        unique(variables),
        method = "radix"
      ),
      warnings = warnings
    )
  })
}

# Structural marginality. Functional bases remain intact.

.saraRegressionExpansionCapacity <- function(
    sizes, budget = 10000L) {

  if (!.saraRegressionSpecScalar(budget, "i") ||
      budget < 1L)
    .saraRegressionSpecFail(
      "invalid_expansion_budget",
      "expansion.budget"
    )

  count <- 1

  for (size in sizes) {

    if (!is.finite(size) || size < 1 ||
        count > budget / size)
      .saraRegressionSpecFail(
        "expansion_budget_exceeded",
        "expansion.capacity",
        list(sizes = sizes, budget = budget),
        status = "resource_limit"
      )

    count <- count * size
  }

  count
}

.saraRegressionExpansionChoices <- function(atom) {

  if (atom$family == "power") {

    return(c(
      list(NULL),
      lapply(seq_len(atom$degree), function(degree) {
        .saraRegressionExpansionPower(
          atom$variable,
          degree,
          atom$centered
        )
      })
    ))
  }

  list(NULL, atom)
}

.saraRegressionExpansionMarginality <- function(
    identity,
    hierarchy = "strong",
    budget = 10000L) {

  .saraRegressionSpecResult({

    if (!identical(identity$status, "identified"))
      .saraRegressionSpecFail(
        "invalid_term_identity",
        "expansion.identity"
      )

    if (!.saraRegressionSpecScalar(hierarchy, "s") ||
        !hierarchy %in% c("strong", "restricted"))
      .saraRegressionSpecFail(
        "invalid_hierarchy",
        "expansion.hierarchy"
      )

    .saraRegressionExpansionCapacity(
      numeric(), budget
    )

    atoms <- identity$product$atoms

    if (hierarchy == "restricted") {

      return(list(
        status = "expanded",
        term = identity$term,
        hierarchy = hierarchy,
        products = list(list(
          key = identity$key,
          product = identity$product,
          explicit = TRUE
        )),
        warnings = unique(c(
          identity$warnings,
          "restricted_hierarchy"
        )),
        combinations = 1
      ))
    }

    sizes <- vapply(
      atoms,
      function(atom) {
        if (atom$family == "power")
          atom$degree + 1
        else
          2
      },
      0
    )

    # Preflight before seq_len or Cartesian allocation.
    count <- .saraRegressionExpansionCapacity(
      sizes, budget
    )

    choices <- lapply(
      atoms,
      .saraRegressionExpansionChoices
    )

    products <- list()
    seen <- new.env(hash = TRUE, parent = emptyenv())

    cursor <- rep.int(1L, length(choices))

    for (iteration in seq_len(count)) {

      selected <- list()

      for (j in seq_along(choices)) {

        atom <- choices[[j]][[cursor[[j]]]]

        if (!is.null(atom))
          selected[[length(selected) + 1L]] <- atom
      }

      if (length(selected)) {

        product <- .saraRegressionExpansionProduct(
          selected
        )

        key <- .saraRegressionExpansionKey(product)

        if (!exists(key, envir = seen,
                    inherits = FALSE)) {

          products[[length(products) + 1L]] <- list(
            key = key,
            product = product,
            explicit = identical(key, identity$key)
          )

          assign(key, TRUE, envir = seen)
        }
      }

      # Deterministic mixed-radix enumeration.
      for (j in seq_along(cursor)) {

        cursor[[j]] <- cursor[[j]] + 1L

        if (cursor[[j]] <= sizes[[j]])
          break

        cursor[[j]] <- 1L
      }
    }

    # Order lower marginality before higher products.
    # This order is structural, not a column order.
    complexity <- vapply(
      products,
      function(item) {

        sum(vapply(
          item$product$atoms,
          function(atom) {
            if (atom$family == "power")
              atom$degree
            else
              1
          },
          0
        ))
      },
      0
    )

    keys <- vapply(
      products,
      function(item) item$key,
      ""
    )

    products <- products[
      order(complexity, keys, method = "radix")
    ]

    list(
      status = "expanded",
      term = identity$term,
      hierarchy = hierarchy,
      products = products,
      warnings = identity$warnings,
      combinations = count
    )
  })
}

.saraRegressionExpansionTerm <- function(
    index, id, budget = 10000L) {

  identity <- .saraRegressionExpansionIdentity(index, id)

  if (!identical(identity$status, "identified"))
    return(identity)

  .saraRegressionExpansionRequest(
    identity, index$hierarchy, budget
  )
}
