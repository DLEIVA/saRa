# R3 candidate: one Array of homogeneous Groups using native scalar types.
# A presence bit belongs to each schema field, including optional fields.
.saraRegressionSpecWireTemplate <- list(
  kind = "", present = "", s1 = "", s2 = "", s3 = "", s4 = "", s5 = "", s6 = "",
  s7 = "", i1 = 0L, i2 = 0L, n1 = 0, b1 = FALSE
)

.saraRegressionSpecWireSlots <- function() {
  lapply(.saraRegressionSpecSchema, function(fields) {
    types <- tolower(fields)
    slots <- stats::setNames(character(length(types)), names(fields))
    for (type in unique(types))
      slots[types == type] <- paste0(type, seq_len(sum(types == type)))
    slots
  })
}

.saraRegressionSpecEncode <- function(model) {
  checked <- .saraRegressionSpecValidate(model)
  if (is.null(checked$model))
    return(checked)
  layout <- .saraRegressionSpecWireSlots()
  envelope <- lapply(checked$model, function(row) {
    slots <- layout[[row$kind]]
    present <- names(slots) %in% names(row)
    group <- .saraRegressionSpecWireTemplate
    group$kind <- row$kind
    group$present <- paste0(as.integer(present), collapse = "")
    group[slots[present]] <- unname(row[names(slots)[present]])
    group
  })
  list(status = checked$status, envelope = envelope)
}

.saraRegressionSpecUnpack <- function(envelope) {
  if (!.saraRegressionSpecList(envelope) || !length(envelope))
    .saraRegressionSpecFail("invalid_envelope", "envelope")
  if (length(envelope) > .saraRegressionSpecMaxRows)
    .saraRegressionSpecFail("row_limit", "envelope", .saraRegressionSpecMaxRows)
  first <- envelope[[1L]]
  if (!.saraRegressionSpecList(first, named = TRUE) || length(first) > 64L ||
      !identical(first[["kind"]], "header"))
    .saraRegressionSpecFail("missing_header", "envelope")
  if (anyDuplicated(names(first)))
    .saraRegressionSpecFail("invalid_fields", "envelope.header")
  .saraRegressionSpecVersion(first[["i1"]])
  slot_names <- names(.saraRegressionSpecWireTemplate)[-(1:2)]
  types <- c(kind = "s", present = "s", stats::setNames(substr(slot_names, 1L, 1L), slot_names))
  layout <- .saraRegressionSpecWireSlots()
  model <- vector("list", length(envelope))
  for (i in seq_along(envelope)) {
    path <- paste0("envelope[", i, "]")
    group <- .saraRegressionSpecShape(envelope[[i]], types, path)
    .saraRegressionSpecOneOf(group$kind, names(.saraRegressionSpecSchema), paste0(path, ".kind"))
    slots <- layout[[group$kind]]
    bits <- strsplit(group$present, "", fixed = TRUE)[[1L]]
    if (length(bits) != length(slots) || !all(bits %in% c("0", "1")))
      .saraRegressionSpecFail("invalid_presence", paste0(path, ".present"))
    active <- bits == "1"
    unused <- setdiff(names(types), c("kind", "present", slots[active]))
    if (!identical(group[unused], .saraRegressionSpecWireTemplate[unused]))
      .saraRegressionSpecFail("inactive_payload", path)
    model[[i]] <- c(list(kind = group$kind), stats::setNames(group[slots[active]], names(slots)[active]))
  }
  model
}

.saraRegressionSpecDecode <- function(envelope) {
  .saraRegressionSpecResult(.saraRegressionSpecValidate(.saraRegressionSpecUnpack(envelope)))
}

.saraRegressionSpecLinkStates <- function(records, graph) {
  variables <- records$variable[.saraRegressionSpecColumn(records$variable, "id") %in% graph$active]
  links <- records$link
  index <- match(.saraRegressionSpecColumn(variables, "link"),
                 .saraRegressionSpecColumn(links, "id"))
  declared <- nzchar(.saraRegressionSpecColumn(links, "name")) |
    nzchar(.saraRegressionSpecColumn(links, "physical_id"))
  states <- rep.int("pending", length(variables))
  states[which(declared[index])] <- "uncertain"
  stats::setNames(states, .saraRegressionSpecColumn(variables, "id"))
}

.saraRegressionSpecSyntheticLinks <- function(model, context) {
  checked <- .saraRegressionSpecValidate(model)
  if (is.null(checked$model))
    return(checked)
  .saraRegressionSpecResult({
    if (!.saraRegressionSpecList(context, named = TRUE) || length(context) != 3L ||
        !setequal(names(context), c("model", "capture", "observations")) ||
        !.saraRegressionSpecScalar(context$capture, "s") || !nzchar(context$capture) ||
        !.saraRegressionSpecList(context$observations) ||
        length(context$observations) > length(checked$links))
      .saraRegressionSpecFail("invalid_synthetic_context", "context")
    # The caller supplies the complete canonical snapshot and the capture.
    # This is solely a test input, with no adapter from live columns.
    if (!identical(context$model, checked$model))
      .saraRegressionSpecFail("snapshot_mismatch", "context.model")
    variables <- checked$model[.saraRegressionSpecColumn(checked$model, "kind") == "variable"]
    variables <- variables[.saraRegressionSpecColumn(variables, "id") %in% names(checked$links)]
    names(variables) <- names(checked$links)
    seen <- stats::setNames(rep.int(FALSE, length(variables)), names(variables))
    links <- checked$links
    for (row in context$observations) {
      if (!.saraRegressionSpecList(row, named = TRUE) || length(row) > 5L)
        .saraRegressionSpecFail("invalid_observation", "context.observations")
      has_proof <- "proof" %in% names(row)
      proof <- row[["proof"]]
      if (has_proof) {
        if (sum(names(row) == "proof", na.rm = TRUE) != 1L)
          .saraRegressionSpecFail("invalid_fields", "observation.proof")
        row["proof"] <- NULL
      }
      row <- .saraRegressionSpecShape(row, c(variable = "s", link = "S", type = "s", token = "S"),
                                      "observation")
      id <- row$variable
      if (!id %in% names(variables) || seen[[id]])
        .saraRegressionSpecFail("unknown_or_duplicate_observation", "observation.variable", id)
      seen[[id]] <- TRUE
      variable <- variables[[id]]
      if (!identical(variable$link, row$link))
        .saraRegressionSpecFail("observation_link_mismatch", "observation.link", id)
      .saraRegressionSpecOneOf(row$type, c("missing", .saraRegressionSpecTypes), "observation.type")
      if (row$type != "missing" && (is.null(row$token) || !nzchar(row$token)))
        .saraRegressionSpecFail("invalid_observation", "observation.token", id)
      compatible <- switch(variable$role,
        response =, covariate = row$type == "numeric",
        factor = row$type == "factor",
        row$type != "missing")
      if (has_proof) {
        proof <- .saraRegressionSpecShape(proof, c(capture = "s", variable = "s", link = "s",
                                                 token = "s"), "observation.proof")
        if (links[[id]] != "uncertain" || !compatible ||
            !identical(proof, list(capture = enc2utf8(context$capture), variable = id,
                                   link = row$link, token = row$token)))
          .saraRegressionSpecFail("invalid_synthetic_proof", "observation.proof", id)
      }
      links[[id]] <- if (row$type == "missing") "pending" else if (!compatible) "incompatible" else
        if (has_proof) "accredited" else "uncertain"
    }
    checked$links <- links
    checked$status <- if (any(links != "accredited")) "valid_with_pending_links" else "valid"
    checked
  })
}
