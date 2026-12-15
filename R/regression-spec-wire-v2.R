# Transport v2: exact finite binary64 values as hexadecimal strings.
# Structural model version remains 1.

.saraRegressionF64Encode <- function(value) {
  if (!.saraRegressionSpecScalar(value, "n"))
    .saraRegressionSpecFail("invalid_f64_value", "f64")

  if (value == 0)
    value <- 0

  bytes <- writeBin(value, raw(), size = 8L,
                    endian = "big")

  paste(sprintf("%02x", as.integer(bytes)),
        collapse = "")
}

.saraRegressionF64Decode <- function(token,
                                     field = "f64") {
  if (!.saraRegressionSpecScalar(token, "s") ||
      !grepl("\\A[0-9a-f]{16}\\z", token,
             perl = TRUE, useBytes = TRUE))
    .saraRegressionSpecFail("invalid_f64_token", field)

  starts <- seq.int(1L, 15L, by = 2L)
  bytes <- as.raw(strtoi(
    substring(token, starts, starts + 1L),
    base = 16L
  ))

  value <- readBin(bytes, "double", n = 1L,
                   size = 8L, endian = "big")

  if (!is.finite(value))
    .saraRegressionSpecFail("nonfinite_f64", field)

  if (!identical(.saraRegressionF64Encode(value),
                 token))
    .saraRegressionSpecFail("noncanonical_f64", field)

  value
}

.saraRegressionSpecEncodeV2 <- function(model) {
  encoded <- .saraRegressionSpecEncode(model)

  if (is.null(encoded$envelope))
    return(encoded)

  .saraRegressionSpecResult({
    envelope <- lapply(encoded$envelope, function(row) {
      token <- if (identical(row$kind,
                             "number_parameter"))
        .saraRegressionF64Encode(row$n1)
      else
        ""

      index <- match("n1", names(row))
      row[[index]] <- token
      names(row)[index] <- "f64"

      row
    })

    list(status = encoded$status,
         transport_version = 2L,
         envelope = envelope)
  })
}

.saraRegressionSpecDecodeV2 <- function(
    transport_version, envelope) {

  .saraRegressionSpecResult({
    if (!.saraRegressionSpecScalar(
          transport_version, "i"))
      .saraRegressionSpecFail(
        "invalid_transport_version",
        "transport_version")

    if (transport_version != 2L)
      .saraRegressionSpecFail(
        "unsupported_transport_version",
        "transport_version",
        transport_version,
        "unsupported_version")

    if (!.saraRegressionSpecList(envelope) ||
        !length(envelope))
      .saraRegressionSpecFail(
        "invalid_envelope", "envelope")

    if (length(envelope) >
        .saraRegressionSpecMaxRows)
      .saraRegressionSpecFail(
        "row_limit", "envelope",
        .saraRegressionSpecMaxRows)

    template <- .saraRegressionSpecWireTemplate
    names(template)[names(template) == "n1"] <- "f64"
    template$f64 <- ""

    fields <- names(template)
    types <- stats::setNames(
      substr(fields, 1L, 1L), fields)

    types[c("kind", "present", "f64")] <- "s"

    first <- envelope[[1L]]

    if (!.saraRegressionSpecList(first, named = TRUE) ||
        length(first) > 64L ||
        anyDuplicated(names(first)) ||
        !identical(first[["kind"]], "header"))
      .saraRegressionSpecFail(
        "missing_header", "envelope")

    # Dispatch structural version before decoding rows.
    .saraRegressionSpecVersion(first[["i1"]])

    legacy <- lapply(seq_along(envelope), function(i) {
      path <- paste0("envelope[", i, "]")

      row <- .saraRegressionSpecShape(
        envelope[[i]], types, path)

      field <- paste0(path, ".f64")

      if (identical(row$kind, "number_parameter")) {
        value <- .saraRegressionF64Decode(
          row$f64, field)
      } else {
        if (!identical(row$f64, ""))
          .saraRegressionSpecFail(
            "inactive_payload", field)

        value <- 0
      }

      index <- match("f64", names(row))
      row[[index]] <- value
      names(row)[index] <- "n1"

      row
    })

    .saraRegressionSpecDecode(legacy)
  })
}

# Explicit migration of legacy v1 envelopes.
# Verification of legacy numerical provenance is external.

.saraRegressionSpecMigrateV1 <- function(
    envelope,
    verified = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(verified, "b"))
      .saraRegressionSpecFail(
        "invalid_migration_authorization",
        "verified")

    if (!verified)
      return(list(
        status = "migration_required",
        code = "legacy_provenance_unverified"
      ))

    if (!.saraRegressionSpecList(envelope) ||
        !length(envelope))
      .saraRegressionSpecFail(
        "invalid_envelope", "envelope")

    if (length(envelope) >
        .saraRegressionSpecMaxRows)
      .saraRegressionSpecFail(
        "row_limit", "envelope")

    # Dispatch the structural version before
    # interpreting any version-specific payload.

    first <- envelope[[1L]]

    if (!.saraRegressionSpecList(
          first, named = TRUE) ||
        length(first) > 64L ||
        anyDuplicated(names(first)) ||
        !identical(first[["kind"]], "header"))
      .saraRegressionSpecFail(
        "missing_header", "envelope")

    .saraRegressionSpecVersion(first[["i1"]])

    normalized <- lapply(
      seq_along(envelope), function(i) {

        row <- envelope[[i]]
        path <- paste0("envelope[", i, "]")

        if (!.saraRegressionSpecList(
              row, named = TRUE) ||
            anyDuplicated(names(row)))
          .saraRegressionSpecFail(
            "invalid_fields", path)

        value <- row[["n1"]]

        if (.saraRegressionSpecScalar(value, "i")) {
          row$n1 <- as.double(value)
        }

        if (!.saraRegressionSpecScalar(
              row$n1, "n"))
          .saraRegressionSpecFail(
            "invalid_legacy_number",
            paste0(path, ".n1"))

        row
      })

    decoded <- .saraRegressionSpecDecode(
      normalized)

    if (is.null(decoded$model))
      return(decoded)

    .saraRegressionSpecEncodeV2(decoded$model)
  })
}

# Select the current transport without silent legacy fallback.
# Presence must be supplied explicitly by the integration layer.

.saraRegressionSpecReadTransport <- function(
    current = NULL,
    legacy = NULL,
    current_present = FALSE,
    legacy_present = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(
          current_present, "b") ||
        !.saraRegressionSpecScalar(
          legacy_present, "b"))
      .saraRegressionSpecFail(
        "invalid_transport_presence",
        "transport")

    if (current_present) {

      if (!.saraRegressionSpecList(
            current, named = TRUE) ||
          is.null(names(current)) ||
          anyNA(names(current)) ||
          anyDuplicated(names(current)))
        .saraRegressionSpecFail(
          "invalid_transport", "current")

      if (!"transport_version" %in%
          names(current))
        .saraRegressionSpecFail(
          "missing_transport_version",
          "current.transport_version")

      version <- current[["transport_version"]]

      if (!.saraRegressionSpecScalar(
            version, "i"))
        .saraRegressionSpecFail(
          "invalid_transport_version",
          "current.transport_version")

      if (version != 2L)
        .saraRegressionSpecFail(
          "unsupported_transport_version",
          "current.transport_version",
          version,
          "unsupported_version")

      if (!setequal(names(current),
                    c("transport_version",
                      "envelope")))
        .saraRegressionSpecFail(
          "invalid_transport_fields",
          "current")

      return(.saraRegressionSpecDecodeV2(
        version, current[["envelope"]]
      ))
    }

    if (legacy_present)
      return(list(
        status = "migration_required",
        code = "legacy_provenance_unverified"
      ))

    list(status = "absent")
  })
}
