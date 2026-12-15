# The requested model is a set of records. Only the explicit positions and
# revisions carry order; the canonical record order is for storage.
.saraRegressionSpecSchema <- list(
  header = c(version = "i", scope = "s", origin = "s", revision = "s",
             counter = "s", last_operation = "S", intercept = "b", hierarchy = "s"),
  variable = c(id = "s", label = "s", role = "s", link = "S", reference = "S", level_count = "I"),
  link = c(id = "s", variable = "s", previous = "S", name = "S", physical_id = "S",
           declared_type = "S", origin = "s", authorized = "b"),
  level = c(owner = "s", position = "i", value = "s"),
  block = c(id = "s", position = "i", label = "s"),
  term = c(id = "s", family = "s"),
  operand = c(owner = "s", position = "i", target = "s"),
  integer_parameter = c(owner = "s", position = "i", key = "s", value = "i"),
  number_parameter = c(owner = "s", position = "i", key = "s", value = "n"),
  bool_parameter = c(owner = "s", position = "i", key = "s", value = "b"),
  text_parameter = c(owner = "s", position = "i", key = "s", value = "s"),
  request = c(id = "s", block = "s", term = "s", position = "i", origin = "s"),
  operation = c(operation = "s", prior = "s", revision = "s", action = "s",
                intent = "s", reason = "S"),
  event = c(operation = "s", position = "i", target = "s", change = "s")
)

.saraRegressionSpecMaxRows <- 8192L
.saraRegressionSpecMaxText <- 4096L
.saraRegressionSpecDigits <- 24L
.saraRegressionSpecRoots <- c("variable", "link", "block", "term", "request")
.saraRegressionSpecRoles <- c("response", "covariate", "factor", "case_label", "order_by")
.saraRegressionSpecTypes <- c("numeric", "factor", "text")
.saraRegressionSpecFamilies <- c("original", "ordinary", "orthogonal",
                                  "natural_spline", "b_spline", "interaction")

.saraRegressionSpecFail <- function(code, field, detail = NULL, status = "invalid") {
  stop(errorCondition(code, class = "sara_regression_spec_error",
                      result = list(status = status, code = code, field = field,
                                    detail = detail)))
}

.saraRegressionSpecResult <- function(expr) {
  tryCatch(expr, sara_regression_spec_error = function(error) error$result)
}

.saraRegressionSpecList <- function(x, named = FALSE) {
  typeof(x) == "list" &&
    (is.null(attributes(x)) || (named && identical(names(attributes(x)), "names")))
}

.saraRegressionSpecScalar <- function(x, type) {
  types <- c(s = "character", i = "integer", n = "double", b = "logical")
  if (length(x) != 1L || !is.null(attributes(x)) ||
      typeof(x) != types[[type]] || is.na(x))
    return(FALSE)
  switch(type,
         s = Encoding(x) != "bytes" && nchar(x, type = "bytes") <= .saraRegressionSpecMaxText &&
           validUTF8(enc2utf8(x)) && nchar(enc2utf8(x), type = "bytes") <= .saraRegressionSpecMaxText,
         n = is.finite(x),
         TRUE)
}

.saraRegressionSpecOneOf <- function(value, allowed, field, detail = NULL) {
  if (any(!value %in% allowed))
    .saraRegressionSpecFail("invalid_discriminant", field, detail)
}

.saraRegressionSpecNonempty <- function(value, field) {
  if (any(!nzchar(value)))
    .saraRegressionSpecFail("empty_value", field)
}

.saraRegressionSpecDecimal <- function(x) {
  .saraRegressionSpecScalar(x, "s") && nchar(x, type = "bytes") <= .saraRegressionSpecDigits &&
    grepl("\\A(?:0|[1-9][0-9]*)\\z", x, perl = TRUE, useBytes = TRUE)
}

.saraRegressionSpecDecimalKey <- function(x) {
  if (!length(x))
    return(character())
  paste0(strrep("0", .saraRegressionSpecDigits - nchar(x, type = "bytes")), x)
}

.saraRegressionSpecIncrement <- function(x) {
  if (!.saraRegressionSpecDecimal(x))
    .saraRegressionSpecFail("invalid_decimal", "counter", x)
  # Only individual digits enter integer arithmetic.
  digits <- utf8ToInt(x) - 48L
  change <- utils::tail(which(digits != 9L), 1L)
  if (!length(change)) {
    if (length(digits) == .saraRegressionSpecDigits)
      .saraRegressionSpecFail("identifier_capacity", "counter")
    return(paste0("1", strrep("0", length(digits))))
  }
  digits[change:length(digits)] <- c(digits[change] + 1L, rep.int(0L, length(digits) - change))
  intToUtf8(digits + 48L)
}

.saraRegressionSpecEmpty <- function(scope, origin) {
  .saraRegressionSpecValidate(list(list(
    kind = "header", version = 1L, scope = scope, origin = origin, revision = "0",
    counter = "0", intercept = TRUE, hierarchy = "strong")))
}

.saraRegressionSpecShape <- function(row, fields, path) {
  if (!.saraRegressionSpecList(row, named = TRUE) || length(row) > length(fields) ||
      is.null(names(row)) || anyNA(names(row)) || anyDuplicated(names(row)) ||
      !all(names(row) %in% names(fields)))
    .saraRegressionSpecFail("invalid_fields", path)
  required <- names(fields)[fields == tolower(fields)]
  missing <- setdiff(required, names(row))
  if (length(missing))
    .saraRegressionSpecFail("missing_field", path, missing[[1L]])
  row <- row[intersect(names(fields), names(row))]
  for (field in names(row)) {
    value <- row[[field]]
    type <- tolower(fields[[field]])
    if (!.saraRegressionSpecScalar(value, type))
      .saraRegressionSpecFail("invalid_scalar", paste(path, field, sep = "."))
    if (type == "s")
      row[[field]] <- enc2utf8(value)
    if (type == "n" && value == 0)
      row[[field]] <- 0
  }
  row
}

.saraRegressionSpecRows <- function(model) {
  if (!.saraRegressionSpecList(model) || !length(model))
    .saraRegressionSpecFail("invalid_model", "model")
  if (length(model) > .saraRegressionSpecMaxRows)
    .saraRegressionSpecFail("row_limit", "model", .saraRegressionSpecMaxRows)
  # Dispatch the header version before interpreting any version-specific fields.
  header <- model[[1L]]
  if (!.saraRegressionSpecList(header, named = TRUE) ||
      length(header) > 64L || !identical(header[["kind"]], "header"))
    .saraRegressionSpecFail("missing_header", "model")
  if (anyDuplicated(names(header)))
    .saraRegressionSpecFail("invalid_fields", "header")
  .saraRegressionSpecVersion(header[["version"]])
  kinds <- names(.saraRegressionSpecSchema)
  for (i in seq_along(model)) {
    row <- model[[i]]
    path <- paste0("model[", i, "]")
    if (!.saraRegressionSpecList(row, named = TRUE) || length(row) > 16L ||
        !.saraRegressionSpecScalar(row[["kind"]], "s"))
      .saraRegressionSpecFail("invalid_record", path)
    kind <- row[["kind"]]
    .saraRegressionSpecOneOf(kind, if (i == 1L) "header" else kinds[-1L], path)
    model[[i]] <- .saraRegressionSpecShape(row, c(kind = "s", .saraRegressionSpecSchema[[kind]]),
                                           path)
  }
  model
}

.saraRegressionSpecVersion <- function(version) {
  if (!.saraRegressionSpecScalar(version, "i") || version < 1L)
    .saraRegressionSpecFail("invalid_version", "header.version")
  if (version != 1L)
    .saraRegressionSpecFail("unsupported_version", "header.version", version,
                            "unsupported_version")
}

.saraRegressionSpecColumn <- function(rows, field, default = "") {
  vapply(rows, function(row) {
    value <- row[[field]]
    if (is.null(value)) default else value
  }, default, USE.NAMES = FALSE)
}

.saraRegressionSpecOrder <- function(pos, field, owner = NULL) {
  if (!identical(sort(pos, method = "radix"), seq_along(pos)))
    .saraRegressionSpecFail("invalid_order", field, owner)
}

.saraRegressionSpecReference <- function(keys, ids, field) {
  index <- match(keys, ids)
  if (anyNA(index))
    .saraRegressionSpecFail("unknown_reference", field, keys[which(is.na(index))[1L]])
  index
}

.saraRegressionSpecHistory <- function(header, records, ids) {
  op <- records$operation
  events <- records$event
  revisions <- .saraRegressionSpecColumn(op, "revision")
  prior <- .saraRegressionSpecColumn(op, "prior")
  operations <- .saraRegressionSpecColumn(op, "operation")
  .saraRegressionSpecNonempty(operations, "operation.operation")
  if (anyDuplicated(operations))
    .saraRegressionSpecFail("duplicate_operation", "operation.operation")
  .saraRegressionSpecOneOf(.saraRegressionSpecColumn(op, "action"),
                           c("structure", "link", "settings"), "operation.action")
  for (value in c(header$revision, header$counter, revisions, prior)) {
    if (!.saraRegressionSpecDecimal(value))
      .saraRegressionSpecFail("invalid_decimal", "history", value)
  }
  op_order <- order(.saraRegressionSpecDecimalKey(revisions), method = "radix")
  # Row limits bound revision indices in v1, which holds the entire history.
  if (!identical(revisions[op_order], as.character(seq_along(op))) ||
      !identical(prior[op_order], as.character(seq_along(op) - 1L)) ||
      header$revision != as.character(length(op)) ||
      !identical(header$last_operation, if (length(op)) utils::tail(operations[op_order], 1L)))
    .saraRegressionSpecFail("revision_chain", "history")
  op_index <- .saraRegressionSpecReference(.saraRegressionSpecColumn(events, "operation"),
                                           operations[op_order], "event.operation")
  target <- .saraRegressionSpecReference(.saraRegressionSpecColumn(events, "target"),
                                         ids, "event.target")
  change <- .saraRegressionSpecColumn(events, "change")
  .saraRegressionSpecOneOf(change, c("create", "update", "retire"), "event.change")
  position <- .saraRegressionSpecColumn(events, "position", 0L)
  event_order <- order(op_index, position, method = "radix")
  counts <- tabulate(op_index, nbins = length(op))
  if (!identical(position[event_order], sequence(counts)) ||
      any((counts == 0L) != (.saraRegressionSpecColumn(op[op_order], "action") == "settings")))
    .saraRegressionSpecFail("invalid_event_order", "event.position")
  if (anyDuplicated(data.frame(operation = op_index, target = target)))
    .saraRegressionSpecFail("duplicate_event_target", "event.target")
  created <- target[event_order][change[event_order] == "create"]
  retired <- target[change == "retire"]
  if (anyDuplicated(created) || length(created) != length(ids) || anyDuplicated(retired))
    .saraRegressionSpecFail("entity_lifecycle", "event.target")
  # Every accepted allocation has a create event, in issuance order.
  if (!identical(ids[created], as.character(seq_along(ids))) ||
      header$counter != as.character(length(ids)))
    .saraRegressionSpecFail("counter_mismatch", "header.counter")
  born <- integer(length(ids))
  born[target[change == "create"]] <- op_index[change == "create"]
  ended <- rep.int(length(op) + 1L, length(ids))
  ended[retired] <- op_index[change == "retire"]
  updates <- change == "update"
  if (any(ended <= born) ||
      any(op_index[updates] <= born[target[updates]] | op_index[updates] >= ended[target[updates]]))
    .saraRegressionSpecFail("entity_lifecycle", "event.change")
  list(born = born, ended = ended, active = ended > length(op),
       op_order = op_order, event_order = event_order)
}

.saraRegressionSpecCover <- function(from, to, history, field, ids) {
  bad <- history$born[from] < history$born[to] | history$ended[from] > history$ended[to]
  if (any(bad))
    .saraRegressionSpecFail("reference_lifecycle", field, ids[from[which(bad)[1L]]])
}

.saraRegressionSpecAcyclic <- function(edges, owner, target, ids) {
  # Iterative topological walk. Edges point from a term to its prerequisite.
  pending <- tabulate(owner, nbins = length(ids))
  dependents <- split(owner, factor(target, levels = seq_along(ids)))
  ready <- integer(length(ids))
  start <- which(pending == 0L & edges)
  ready[seq_along(start)] <- start
  head <- 1L
  tail <- length(start)
  while (head <= tail) {
    for (next_node in dependents[[ready[[head]]]]) {
      pending[next_node] <- pending[next_node] - 1L
      if (pending[next_node] == 0L) {
        tail <- tail + 1L
        ready[[tail]] <- next_node
      }
    }
    head <- head + 1L
  }
  if (any(pending > 0L))
    .saraRegressionSpecFail("dependency_cycle", "operand.target", ids[which(pending > 0L)[1L]])
}

.saraRegressionSpecParameters <- function(term, parameters) {
  positions <- .saraRegressionSpecColumn(parameters, "position", 0L)
  .saraRegressionSpecOrder(positions, "parameter.position", term$id)
  keys <- .saraRegressionSpecColumn(parameters, "key")
  kinds <- .saraRegressionSpecColumn(parameters, "kind")
  if (anyDuplicated(keys[keys != "knot"]))
    .saraRegressionSpecFail("duplicate_parameter", "parameter.key", term$id)
  allowed <- switch(term$family,
    ordinary = c(degree = "integer", centered = "bool"),
    orthogonal = c(degree = "integer"),
    natural_spline = c(mode = "text", df = "integer", knot = "number",
                       lower = "number", upper = "number", basis_intercept = "bool"),
    b_spline = c(mode = "text", df = "integer", knot = "number", degree = "integer",
                 lower = "number", upper = "number", basis_intercept = "bool"),
    character())
  if (!all(keys %in% names(allowed)) ||
      (length(keys) && !all(kinds == paste0(unname(allowed[keys]), "_parameter"))))
    .saraRegressionSpecFail("invalid_parameter", "parameter.key", term$id)
  value <- function(key) {
    index <- match(key, keys)
    if (!is.na(index)) parameters[[index]]$value
  }
  if (term$family %in% c("ordinary", "orthogonal") && !"degree" %in% keys)
    .saraRegressionSpecFail("missing_parameter", "parameter.degree", term$id)
  for (key in intersect(c("degree", "df"), keys)) {
    if (value(key) < 1L)
      .saraRegressionSpecFail("invalid_parameter", paste0("parameter.", key), term$id)
  }
  if (term$family %in% c("natural_spline", "b_spline")) {
    mode <- value("mode")
    if (is.null(mode) || !mode %in% c("automatic", "manual") ||
        (mode == "automatic" && (!"df" %in% keys || any(c("knot", "lower", "upper") %in% keys))) ||
        (mode == "manual" && "df" %in% keys) ||
        xor("lower" %in% keys, "upper" %in% keys))
      .saraRegressionSpecFail("spline_parameter_structure", "parameter.mode", term$id)
  }
}

.saraRegressionSpecLinks <- function(variables, links, ids, kinds, history) {
  variable_id <- .saraRegressionSpecColumn(variables, "id")
  link_id <- .saraRegressionSpecColumn(links, "id")
  index <- match(link_id, ids)
  owner <- .saraRegressionSpecReference(.saraRegressionSpecColumn(links, "variable"),
                                        variable_id, "link.variable")
  .saraRegressionSpecCover(index, match(variable_id[owner], ids), history, "link.variable", ids)
  .saraRegressionSpecNonempty(.saraRegressionSpecColumn(links, "origin"), "link.origin")
  previous <- .saraRegressionSpecColumn(links, "previous")
  .saraRegressionSpecNonempty(vapply(Filter(function(row) "previous" %in% names(row), links),
                                     function(row) row$previous, ""), "link.previous")
  has_previous <- nzchar(previous)
  parent <- .saraRegressionSpecReference(previous[has_previous], link_id, "link.previous")
  roots <- owner[!has_previous]
  if (anyDuplicated(roots) || anyDuplicated(parent) || !all(owner %in% roots) ||
      any(owner[has_previous] != owner[parent]) ||
      any(!.saraRegressionSpecColumn(links, "authorized", FALSE)[has_previous]) ||
      any(history$ended[index[parent]] > history$born[index[has_previous]]))
    .saraRegressionSpecFail("link_history", "link.previous")
  for (link in links) {
    if (!is.null(link$declared_type))
      .saraRegressionSpecOneOf(link$declared_type, .saraRegressionSpecTypes, "link.declared_type")
  }
  selected <- .saraRegressionSpecColumn(variables, "link")
  .saraRegressionSpecNonempty(vapply(Filter(function(row) "link" %in% names(row), variables),
                                     function(row) row$link, ""), "variable.link")
  selected_index <- .saraRegressionSpecReference(selected[nzchar(selected)], link_id, "variable.link")
  if (any(owner[selected_index] != which(nzchar(selected))))
    .saraRegressionSpecFail("link_owner", "variable.link")
  # Retired variables may retain their last reference for inspection.
  active_variables <- history$active[kinds == "variable"]
  active_links <- history$active[index]
  if (!identical(selected[active_variables & nzchar(selected)],
                 link_id[which(active_links)[order(owner[active_links], method = "radix")]]))
    .saraRegressionSpecFail("link_selection", "variable.link")
  invisible(NULL)
}

.saraRegressionSpecGraph <- function(records, ids, kinds, history) {
  variables <- records$variable
  terms <- records$term
  blocks <- records$block
  requests <- records$request
  roles <- .saraRegressionSpecColumn(variables, "role")
  .saraRegressionSpecOneOf(roles, .saraRegressionSpecRoles, "variable.role")
  var_index <- which(kinds == "variable")
  if (anyDuplicated(roles[history$active[var_index] & roles %in% c("response", "case_label", "order_by")]))
    .saraRegressionSpecFail("duplicate_role", "variable.role")
  families <- .saraRegressionSpecColumn(terms, "family")
  .saraRegressionSpecOneOf(families, .saraRegressionSpecFamilies, "term.family")
  .saraRegressionSpecLinks(variables, records$link, ids, kinds, history)

  levels <- records$level
  level_owner <- .saraRegressionSpecReference(.saraRegressionSpecColumn(levels, "owner"),
                                              ids[var_index], "level.owner")
  levels <- split(levels, factor(level_owner, levels = seq_along(variables)))
  for (i in seq_along(variables)) {
    declared <- levels[[i]]
    reference <- variables[[i]]$reference
    count <- variables[[i]]$level_count
    .saraRegressionSpecOrder(.saraRegressionSpecColumn(declared, "position", 0L), "level.position",
                             ids[var_index[i]])
    values <- .saraRegressionSpecColumn(declared, "value")
    if (anyDuplicated(values) ||
        ((!is.null(count) || length(values) || !is.null(reference)) && roles[i] != "factor") ||
        (is.null(count) && length(values)) ||
        (!is.null(count) && (count != length(values) ||
                            (!is.null(reference) && !reference %in% values))))
      .saraRegressionSpecFail("invalid_levels", "variable.reference", ids[var_index[i]])
  }

  operands <- records$operand
  term_index <- which(kinds == "term")
  term_ids <- ids[term_index]
  owner <- .saraRegressionSpecReference(.saraRegressionSpecColumn(operands, "owner"),
                                        term_ids, "operand.owner")
  target <- .saraRegressionSpecReference(.saraRegressionSpecColumn(operands, "target"),
                                         ids, "operand.target")
  term_edges <- kinds[target] == "term"
  .saraRegressionSpecAcyclic(kinds == "term", term_index[owner[term_edges]], target[term_edges], ids)
  .saraRegressionSpecCover(term_index[owner], target, history, "operand.target", ids)
  by_term <- split(seq_along(owner), factor(owner, levels = seq_along(terms)))
  pos <- .saraRegressionSpecColumn(operands, "position", 0L)

  parameters <- c(records$integer_parameter, records$number_parameter,
                  records$bool_parameter, records$text_parameter)
  parameter_owner <- .saraRegressionSpecReference(.saraRegressionSpecColumn(parameters, "owner"),
                                                  term_ids, "parameter.owner")
  parameters <- split(parameters, factor(parameter_owner, levels = seq_along(terms)))
  variable_roles <- character(length(ids))
  variable_roles[var_index] <- roles
  term_families <- character(length(ids))
  term_families[term_index] <- families
  dependencies <- stats::setNames(vector("list", length(terms)), term_ids)
  for (i in seq_along(terms)) {
    rows <- by_term[[i]]
    .saraRegressionSpecOrder(pos[rows], "operand.position", term_ids[i])
    inputs <- target[rows[order(pos[rows], method = "radix")]]
    family <- families[i]
    if (family == "interaction") {
      compatible <- length(inputs) >= 2L && all(kinds[inputs] == "term") &&
        !any(term_families[inputs] == "interaction")
    } else {
      allowed <- if (family == "original") c("covariate", "factor") else "covariate"
      compatible <- length(inputs) == 1L && kinds[inputs] == "variable" &&
        variable_roles[inputs] %in% allowed
    }
    if (!compatible)
      .saraRegressionSpecFail("incompatible_operand", "operand.target", term_ids[i])
    dependencies[[i]] <- ids[inputs]
    .saraRegressionSpecParameters(terms[[i]], parameters[[i]])
  }

  block_index <- which(kinds == "block")
  request_index <- which(kinds == "request")
  block_ids <- ids[block_index]
  block <- .saraRegressionSpecReference(.saraRegressionSpecColumn(requests, "block"),
                                        block_ids, "request.block")
  term <- .saraRegressionSpecReference(.saraRegressionSpecColumn(requests, "term"),
                                       term_ids, "request.term")
  .saraRegressionSpecCover(request_index, block_index[block], history, "request.block", ids)
  .saraRegressionSpecCover(request_index, term_index[term], history, "request.term", ids)
  .saraRegressionSpecNonempty(.saraRegressionSpecColumn(requests, "origin"), "request.origin")
  block_pos <- .saraRegressionSpecColumn(blocks, "position", 0L)
  request_pos <- .saraRegressionSpecColumn(requests, "position", 0L)
  if (any(c(block_pos, request_pos) < 1L))
    .saraRegressionSpecFail("invalid_order", "block_or_request.position")
  active_blocks <- which(history$active[block_index])
  active_requests <- which(history$active[request_index])
  .saraRegressionSpecOrder(block_pos[active_blocks], "block.position")
  active_blocks <- active_blocks[order(block_pos[active_blocks], method = "radix")]
  grouped <- split(active_requests, factor(block[active_requests], levels = seq_along(blocks)))
  ordered_requests <- stats::setNames(vector("list", length(active_blocks)), block_ids[active_blocks])
  for (i in seq_along(active_blocks)) {
    rows <- grouped[[active_blocks[i]]]
    .saraRegressionSpecOrder(request_pos[rows], "request.position", block_ids[active_blocks[i]])
    rows <- rows[order(request_pos[rows], method = "radix")]
    ordered_requests[[i]] <- ids[request_index[rows]]
  }
  list(active = ids[history$active], retired = ids[!history$active],
       blocks = block_ids[active_blocks], requests = ordered_requests,
       dependencies = dependencies[history$active[term_index]])
}

.saraRegressionSpecCanonical <- function(records, history) {
  records$operation <- records$operation[history$op_order]
  records$event <- records$event[history$event_order]
  for (kind in c("level", "operand", "integer_parameter", "number_parameter",
                "bool_parameter", "text_parameter")) {
    rows <- records[[kind]]
    index <- order(.saraRegressionSpecDecimalKey(.saraRegressionSpecColumn(rows, "owner")),
                   .saraRegressionSpecColumn(rows, "position", 0L), method = "radix")
    records[[kind]] <- rows[index]
  }
  unlist(records, recursive = FALSE, use.names = FALSE)
}

.saraRegressionSpecValidate <- function(model) {
  .saraRegressionSpecResult({
    model <- .saraRegressionSpecRows(model)
    header <- model[[1L]]
    .saraRegressionSpecNonempty(c(header$scope, header$origin), "header.scope_or_origin")
    .saraRegressionSpecOneOf(header$hierarchy, c("strong", "restricted"), "header.hierarchy")
    kinds <- names(.saraRegressionSpecSchema)
    # Include empty record collections so that all graph checks use the same path.
    records <- split(model, factor(.saraRegressionSpecColumn(model, "kind"), levels = kinds))
    for (kind in .saraRegressionSpecRoots) {
      rows <- records[[kind]]
      keys <- .saraRegressionSpecColumn(rows, "id")
      valid <- vapply(keys, .saraRegressionSpecDecimal, logical(1))
      if (any(!valid | keys == "0"))
        .saraRegressionSpecFail("invalid_identifier", paste0(kind, ".id"), keys[which(!valid | keys == "0")[1L]])
      records[[kind]] <- rows[order(.saraRegressionSpecDecimalKey(keys), method = "radix")]
    }
    roots <- unlist(records[.saraRegressionSpecRoots], recursive = FALSE, use.names = FALSE)
    ids <- .saraRegressionSpecColumn(roots, "id")
    root_kinds <- .saraRegressionSpecColumn(roots, "kind")
    if (anyDuplicated(ids))
      .saraRegressionSpecFail("duplicate_identifier", "entity.id", ids[anyDuplicated(ids)])
    history <- .saraRegressionSpecHistory(header, records, ids)
    graph <- .saraRegressionSpecGraph(records, ids, root_kinds, history)
    model <- .saraRegressionSpecCanonical(records, history)
    # Link declarations are diagnostic even when they were explicitly authorized.
    links <- .saraRegressionSpecLinkStates(records, graph)
    list(status = if (any(links != "accredited")) "valid_with_pending_links" else "valid",
         model = model, graph = graph, links = links)
  })
}

.saraRegressionSpecAllocate <- function(model, count = 1L) {
  checked <- .saraRegressionSpecValidate(model)
  if (is.null(checked$model))
    return(checked)
  .saraRegressionSpecResult({
    if (!.saraRegressionSpecScalar(count, "i") || count < 0L ||
        count > .saraRegressionSpecMaxRows - length(checked$model))
      .saraRegressionSpecFail("allocation_limit", "count")
    ids <- character(count)
    counter <- checked$model[[1L]]$counter
    for (i in seq_along(ids)) {
      counter <- .saraRegressionSpecIncrement(counter)
      ids[i] <- counter
    }
    list(status = "proposed", ids = ids, counter = counter)
  })
}

.saraRegressionSpecReceipt <- function(model, scope, operation, intent) {
  checked <- .saraRegressionSpecValidate(model)
  if (is.null(checked$model))
    return(checked)
  .saraRegressionSpecResult({
    if (!.saraRegressionSpecScalar(scope, "s") || !identical(scope, checked$model[[1L]]$scope))
      .saraRegressionSpecFail("scope_mismatch", "scope")
    if (!.saraRegressionSpecScalar(operation, "s") || !nzchar(operation) ||
        !.saraRegressionSpecScalar(intent, "s"))
      .saraRegressionSpecFail("invalid_receipt_query", "operation")
    operations <- Filter(function(row) row$kind == "operation", checked$model)
    index <- match(operation, .saraRegressionSpecColumn(operations, "operation"))
    if (is.na(index))
      return(list(status = "not_found"))
    accepted <- operations[[index]]
    if (!identical(enc2utf8(intent), accepted$intent))
      .saraRegressionSpecFail("operation_content_mismatch", "operation", operation)
    events <- Filter(function(row) row$kind == "event" && row$operation == operation,
                     checked$model)
    list(status = "recorded", operation = accepted, events = events)
  })
}
