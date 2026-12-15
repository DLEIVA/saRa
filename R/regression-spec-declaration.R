# Integrated persistent declaration.
# Structural model v1, exact transport v2,
# and active semantic bindings.

.saraRegressionSpecBindings <- function(
    checked, bindings) {

  if (!.saraRegressionSpecList(bindings) ||
      length(bindings) >
        .saraRegressionSpecMaxRows)
    .saraRegressionSpecFail(
      "invalid_bindings", "bindings")

  variables <- Filter(function(row)
    row$kind == "variable" &&
      row$id %in% checked$graph$active,
    checked$model)

  ids <- .saraRegressionSpecColumn(
    variables, "id")

  result <- stats::setNames(
    vector("list", length(ids)), ids)

  seen <- stats::setNames(
    rep.int(FALSE, length(ids)), ids)

  for (i in seq_along(bindings)) {

    path <- paste0("bindings[", i, "]")

    binding <- .saraRegressionSpecShape(
      bindings[[i]],
      c(variable = "s", name = "s"),
      path)

    id <- binding$variable

    if (!id %in% ids)
      .saraRegressionSpecFail(
        "unknown_binding",
        paste0(path, ".variable"), id)

    if (seen[[id]])
      .saraRegressionSpecFail(
        "duplicate_binding",
        paste0(path, ".variable"), id)

    seen[[id]] <- TRUE

    result[[id]] <- binding
  }

  # Missing selectors remain unselected.
  # Historical names are never copied here.

  unname(result[seen])
}


.saraRegressionSpecDeclarationEncode <- function(
    model, bindings) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    bindings <- .saraRegressionSpecBindings(
      checked, bindings)

    encoded <- .saraRegressionSpecEncodeV2(
      checked$model)

    if (is.null(encoded$envelope))
      return(encoded)

    list(
      status = "declared",
      declaration = list(
        transport_version = 2L,
        envelope = encoded$envelope,
        bindings = bindings
      )
    )
  })
}


.saraRegressionSpecDeclarationDecode <- function(
    declaration) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecList(
          declaration, named = TRUE) ||
        is.null(names(declaration)) ||
        anyNA(names(declaration)) ||
        anyDuplicated(names(declaration)))
      .saraRegressionSpecFail(
        "invalid_declaration", "declaration")

    version <- declaration[["transport_version"]]

    if (!.saraRegressionSpecScalar(version, "i"))
      .saraRegressionSpecFail(
        "invalid_transport_version",
        "transport_version")

    # Unknown versions remain opaque.

    if (version != 2L)
      .saraRegressionSpecFail(
        "unsupported_transport_version",
        "transport_version", version,
        "unsupported_version")

    if (!setequal(names(declaration),
                  c("transport_version",
                    "envelope", "bindings")))
      .saraRegressionSpecFail(
        "invalid_declaration_fields",
        "declaration")

    checked <- .saraRegressionSpecDecodeV2(
      version, declaration$envelope)

    if (is.null(checked$model))
      return(checked)

    bindings <- .saraRegressionSpecBindings(
      checked, declaration$bindings)

    list(
      status = "decoded",
      model = checked$model,
      graph = checked$graph,
      physical_identity = checked$links,
      bindings = bindings
    )
  })
}


.saraRegressionSpecDeclarationResolve <- function(
    declaration, data) {

  decoded <- .saraRegressionSpecDeclarationDecode(
    declaration)

  if (is.null(decoded$model))
    return(decoded)

  resolved <- .saraRegressionSpecResolve(
    decoded$model,
    decoded$bindings,
    data
  )

  if (is.null(resolved$model))
    return(resolved)

  resolved$fit_authorized <- FALSE

  resolved
}

# Integrated declaration dispatch.
# Never fall back from an invalid current declaration.

.saraRegressionSpecDeclarationRead <- function(
    current = NULL,
    current_present = FALSE,
    legacy_present = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(
          current_present, "b") ||
        !.saraRegressionSpecScalar(
          legacy_present, "b"))
      .saraRegressionSpecFail(
        "invalid_transport_presence",
        "declaration")

    if (current_present)
      return(
        .saraRegressionSpecDeclarationDecode(
          current))

    if (legacy_present)
      return(list(
        status = "migration_required",
        code = "legacy_provenance_unverified"
      ))

    list(status = "absent")
  })
}
