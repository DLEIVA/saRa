# F2-B.2-C: derived block expansion.
# No persistent mutation, fitting or column allocation.

.saraRegressionExpansionIntrinsicSizes <- function(identity) {
  vapply(identity$source_atoms, function(atom) {
    if (atom$family == "power") atom$degree else 1
  }, 0)
}

.saraRegressionExpansionStrongSizes <- function(identity) {
  vapply(identity$product$atoms, function(atom) {
    if (atom$family == "power") atom$degree + 1 else 2
  }, 0)
}

.saraRegressionExpansionIntrinsic <- function(
    identity, budget = 10000L) {

  .saraRegressionSpecResult({
    sizes <- .saraRegressionExpansionIntrinsicSizes(identity)
    count <- .saraRegressionExpansionCapacity(sizes, budget)

    atoms <- identity$source_atoms
    cursor <- rep.int(1L, length(atoms))
    seen <- new.env(hash = TRUE, parent = emptyenv())
    products <- list()

    for (iteration in seq_len(count)) {
      selected <- atoms

      for (j in seq_along(atoms)) {
        if (atoms[[j]]$family == "power")
          selected[[j]]$degree <- as.double(cursor[[j]])
      }

      p <- .saraRegressionExpansionProduct(selected)
      k <- .saraRegressionExpansionKey(p)

      if (!exists(k, seen, inherits = FALSE)) {
        assign(k, TRUE, seen)
        products[[length(products) + 1L]] <- list(
          key = k, product = p, explicit = TRUE
        )
      }

      for (j in seq_along(cursor)) {
        cursor[[j]] <- cursor[[j]] + 1
        if (cursor[[j]] <= sizes[[j]]) break
        cursor[[j]] <- 1
      }
    }

    complexity <- vapply(products, function(item) {
      sum(vapply(item$product$atoms, function(atom) {
        if (atom$family == "power") atom$degree else 1
      }, 0))
    }, 0)

    keys <- vapply(products, function(item) item$key, "")

    list(
      status = "expanded",
      products = products[order(
        complexity, keys, method = "radix"
      )],
      combinations = count
    )
  })
}

.saraRegressionExpansionRequest <- function(
    identity, hierarchy, budget = 10000L) {

  preflight <- .saraRegressionSpecResult({
    if (!identical(identity$status, "identified") ||
        !length(identity$source_atoms))
      .saraRegressionSpecFail(
        "invalid_term_identity", "expansion.identity"
      )

    if (!identical(hierarchy, "strong") &&
        !identical(hierarchy, "restricted"))
      .saraRegressionSpecFail(
        "invalid_hierarchy", "expansion.hierarchy"
      )

    n <- .saraRegressionExpansionCapacity(
      .saraRegressionExpansionIntrinsicSizes(identity),
      budget
    )

    if (hierarchy == "strong") {
      extra <- .saraRegressionExpansionCapacity(
        .saraRegressionExpansionStrongSizes(identity),
        budget
      )

      if (extra > budget - n)
        .saraRegressionSpecFail(
          "aggregate_expansion_budget_exceeded",
          "expansion.capacity",
          status = "resource_limit"
        )
    }

    list(status = "ready")
  })

  if (!identical(preflight$status, "ready"))
    return(preflight)

  intrinsic <- .saraRegressionExpansionIntrinsic(
    identity, budget
  )

  if (!identical(intrinsic$status, "expanded"))
    return(intrinsic)

  if (identical(hierarchy, "restricted")) {
    intrinsic$warnings <- unique(c(
      identity$warnings, "restricted_hierarchy"
    ))
    return(intrinsic)
  }

  expanded <- .saraRegressionExpansionMarginality(
    identity, hierarchy, budget
  )

  if (!identical(expanded$status, "expanded"))
    return(expanded)

  explicit <- vapply(
    intrinsic$products, function(item) item$key, ""
  )

  expanded$products <- lapply(
    expanded$products, function(item) {
      item$explicit <- item$key %in% explicit
      item
    }
  )

  expanded$combinations <- expanded$combinations +
    intrinsic$combinations

  expanded
}

.saraRegressionExpansionBlocks <- function(
    model,
    budget = 10000L,
    byte_budget = 128 * 1024^2) {

  index <- .saraRegressionExpansionIndex(model)

  if (!identical(index$status, "indexed"))
    return(index)

  .saraRegressionSpecResult({

    .saraRegressionExpansionCapacity(numeric(), budget)

    if (!is.numeric(byte_budget) ||
        length(byte_budget) != 1L ||
        !is.finite(byte_budget) ||
        byte_budget <= 0)
      .saraRegressionSpecFail(
        "invalid_byte_budget", "expansion.byte_budget"
      )

    block_ids <- index$graph$blocks

    request_ids <- unlist(
      index$graph$requests[block_ids],
      use.names = FALSE
    )

    if (is.null(request_ids))
      request_ids <- character()

    # Preflight of all requests before materialization.
    identities <- list()
    planned <- 0
    estimated_bytes <-
      4096 +
      1024 * as.double(length(block_ids)) +
      1024 * as.double(length(request_ids))

    if (!is.finite(estimated_bytes) ||
        estimated_bytes > byte_budget)
      .saraRegressionSpecFail(
        "expansion_byte_budget_exceeded",
        "expansion.memory",
        list(estimated = estimated_bytes,
             budget = byte_budget),
        status = "resource_limit"
      )

    for (rid in request_ids) {
      req <- index$requests[[rid]]

      id <- .saraRegressionExpansionIdentity(
        index, req$term
      )

      if (!identical(id$status, "identified"))
        return(id)

      intrinsic_count <- .saraRegressionExpansionCapacity(
        .saraRegressionExpansionIntrinsicSizes(id),
        budget
      )

      strong_count <- if (index$hierarchy == "strong") {
        .saraRegressionExpansionCapacity(
          .saraRegressionExpansionStrongSizes(id),
          budget
        )
      } else 0

      count <- intrinsic_count + strong_count

      if (count > budget - planned)
        .saraRegressionSpecFail(
          "aggregate_expansion_budget_exceeded",
          "expansion.capacity",
          list(
            request = rid,
            planned = planned,
            additional = count,
            budget = budget
          ),
          status = "resource_limit"
        )

      planned <- planned + count

      # Provisional conservative accounting proxy.
      # Includes structural objects, keys, provenance
      # and storage of cumulative block prefixes.
      unit_bytes <- 4096 +
        8 * as.double(utils::object.size(id)) +
        8 * nchar(id$key, type = "bytes") +
        length(block_ids) * (
          64 + nchar(id$key, type = "bytes")
        )

      cost <- count * unit_bytes

      if (!is.finite(cost) ||
          cost > byte_budget - estimated_bytes)
        .saraRegressionSpecFail(
          "expansion_byte_budget_exceeded",
          "expansion.memory",
          list(
            request = rid,
            estimated = estimated_bytes + cost,
            budget = byte_budget
          ),
          status = "resource_limit"
        )

      estimated_bytes <- estimated_bytes + cost
      identities[[rid]] <- id
    }

    components <- list()
    lookup <- new.env(hash = TRUE, parent = emptyenv())
    requests <- list()
    blocks <- list()
    prefix <- character()
    required <- character()
    warnings <- character()
    visited <- 0

    for (bid in block_ids) {
      added <- character()
      block_requests <- index$graph$requests[[bid]]

      if (is.null(block_requests))
        block_requests <- character()

      for (rid in block_requests) {
        req <- index$requests[[rid]]
        id <- identities[[rid]]

        expanded <- .saraRegressionExpansionRequest(
          id, index$hierarchy, budget
        )

        if (!identical(expanded$status, "expanded"))
          return(expanded)

        visited <- visited + expanded$combinations
        required <- union(required, id$variables)
        warnings <- union(warnings, expanded$warnings)

        effective <- explicit <- automatic <- character()
        redundant <- character()

        for (item in expanded$products) {
          k <- item$key

          occurrence <- list(
            request = rid,
            term = req$term,
            block = bid,
            position = req$position,
            origin = req$origin,
            explicit = item$explicit
          )

          if (exists(k, lookup, inherits = FALSE)) {
            j <- get(k, lookup, inherits = FALSE)

            redundant <- c(redundant, k)

            components[[j]]$provenance <- c(
              components[[j]]$provenance,
              list(occurrence)
            )
          } else {
            j <- length(components) + 1L

            components[[j]] <- list(
              key = k,
              product = item$product,
              first = occurrence,
              provenance = list(occurrence)
            )

            assign(k, j, lookup)

            added <- c(added, k)
            prefix <- c(prefix, k)
          }

          effective <- c(effective, k)

          if (item$explicit)
            explicit <- c(explicit, k)
          else
            automatic <- c(automatic, k)
        }

        requests[[rid]] <- list(
          request = rid,
          term = req$term,
          block = bid,
          origin = req$origin,
          identity = id$key,
          operands = id$operands,
          variables = id$variables,
          effective = effective,
          explicit = explicit,
          automatic = automatic,
          redundant = redundant,
          fully_redundant =
            length(effective) == length(redundant),
          warnings = expanded$warnings
        )
      }

      blocks[[bid]] <- list(
        block = bid,
        requests = block_requests,
        added = added,
        prefix = prefix,
        empty = length(block_requests) == 0L,
        unchanged = length(added) == 0L
      )
    }

    # Multiple parameterizations across requests.
    forms <- list()

    for (id in identities) {
      for (atom in id$source_atoms) {
        form <- atom

        # Different degrees of the same ordinary
        # parameterization are not distinct forms.
        if (form$family == "power")
          form$degree <- NULL

        variable <- atom$variable

        forms[[variable]] <- union(
          forms[[variable]],
          .saraRegressionExpansionKey(form)
        )
      }
    }

    multiple_forms <- names(forms)[
      lengths(forms) > 1L
    ]

    if (length(multiple_forms))
      warnings <- union(
        warnings, "possible_functional_redundancy"
      )

    if (any(vapply(requests, function(req) {
      length(req$redundant) > 0L
    }, FALSE)))
      warnings <- union(
        warnings, "redundant_request_components"
      )

    response <- names(Filter(function(variable) {
      variable$role == "response"
    }, index$variables))

    names(components) <- vapply(
      components, function(item) item$key, ""
    )

    list(
      status = "expanded",
      hierarchy = index$hierarchy,
      intercept = index$intercept,
      blocks = blocks,
      requests = requests,
      components = components,
      predictor_variables = sort(
        required, method = "radix"
      ),
      required_variables = sort(
        union(response, required),
        method = "radix"
      ),
      multiple_forms = sort(
        as.character(multiple_forms),
        method = "radix"
      ),
      warnings = warnings,
      resources = list(
        planned_combinations = planned,
        visited_combinations = visited,
        unique_components = length(components),
        estimated_bytes = estimated_bytes,
        combination_budget = budget,
        byte_budget = byte_budget
      )
    )
  })
}
