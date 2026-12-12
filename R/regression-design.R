# Internal F1-B contract. Data and masks use runtime order. The optional
# original_ids vector supplies the complete universe in original order.
.saraRegressionPrepare <- function(data, response = NULL, covariates, factors,
                                   original_id, active, original_ids = NULL,
                                   case_label = NULL, order_by = NULL) {
  if (missing(data) || !identical(class(data), "data.frame"))
    return(.saraRegressionInvalid("invalid_data", "data"))

  n <- nrow(data)
  columns <- names(data)
  if (length(n) != 1L || is.na(n) || n < 0L ||
      length(columns) != length(data) ||
      anyNA(columns) || any(!nzchar(columns)) || anyDuplicated(columns) ||
      any(vapply(data, NROW, numeric(1)) != n))
    return(.saraRegressionInvalid("invalid_columns", "data"))

  if (missing(original_id) || !.saraRegressionIds(original_id) ||
      length(original_id) != n)
    return(.saraRegressionInvalid("invalid_ids", "original_id"))
  if (missing(active) || !.saraRegressionVector(active, "logical") ||
      length(active) != n || anyNA(active))
    return(.saraRegressionInvalid("invalid_activity", "active"))

  universe_known <- !is.null(original_ids)
  if (universe_known) {
    if (!.saraRegressionIds(original_ids) ||
        is.character(original_ids) != is.character(original_id) ||
        anyNA(match(original_id, original_ids)))
      return(.saraRegressionInvalid("invalid_universe", "original_ids"))
  }

  if (missing(covariates))
    return(.saraRegressionInvalid("missing_role", "covariates"))
  if (missing(factors))
    return(.saraRegressionInvalid("missing_role", "factors"))
  roles <- list(response = response, covariates = covariates, factors = factors,
                case_label = case_label, order_by = order_by)
  for (role in names(roles)) {
    selected <- roles[[role]]
    multiple <- role %in% c("covariates", "factors")
    if (is.null(selected) && !multiple)
      next
    if (!.saraRegressionVector(selected, "character") || anyNA(selected) ||
        any(!nzchar(selected)) || (!multiple && length(selected) > 1L))
      return(.saraRegressionInvalid("invalid_role", role))
    if (!all(selected %in% columns))
      return(.saraRegressionInvalid("unknown_column", role,
                                    selected[!selected %in% columns][1L]))
  }

  covariates <- unique(covariates)
  factors <- unique(factors)
  predictors <- c(covariates, factors)
  if (anyDuplicated(c(response, predictors)))
    return(.saraRegressionInvalid("conflicting_roles", "response_or_predictors"))

  for (column in c(response, covariates)) {
    if (!.saraRegressionVector(data[[column]], c("integer", "double")))
      return(.saraRegressionInvalid("invalid_quantitative", "data", column))
  }
  for (column in factors) {
    if (!.saraRegressionFactor(data[[column]]))
      return(.saraRegressionInvalid("invalid_factor", "data", column))
  }
  for (column in c(case_label, order_by)) {
    value <- data[[column]]
    if (!.saraRegressionVector(value, c("integer", "double", "logical", "character")) &&
        !.saraRegressionFactor(value))
      return(.saraRegressionInvalid("invalid_auxiliary", "data", column))
  }
  if (!length(response))
    return(list(status = "incomplete_selection", code = "missing_response",
                field = "response"))

  original_id <- unname(original_id)
  active <- unname(active)
  row_ids <- if (universe_known) unname(original_ids) else original_id
  runtime_position <- match(row_ids, original_id)
  original_position <- if (universe_known) match(original_id, row_ids) else rep(NA_integer_, n)
  filtered <- is.na(runtime_position) | !active[runtime_position]

  predictors_valid <- rep(TRUE, n)
  reasons <- list(data.frame(
    original_id = row_ids[filtered], reason = rep("filtered", sum(filtered)),
    variable = rep(NA_character_, sum(filtered)), detail = rep(NA_character_, sum(filtered))
  ))
  for (column in c(predictors, response)) {
    value <- data[[column]]
    categorical <- column %in% factors
    if (categorical) {
      invalid <- is.na(value) | is.na(levels(value)[as.integer(value)])
    } else {
      invalid <- !is.finite(value)
    }

    is_response <- column == response
    if (is_response) {
      response_valid <- !unname(invalid)
    } else {
      predictors_valid[invalid] <- FALSE
    }
    if (any(invalid)) {
      detail <- rep("missing", sum(invalid))
      if (!categorical)
        detail[is.nan(value[invalid]) | is.infinite(value[invalid])] <- "non_finite"
      reasons[[length(reasons) + 1L]] <- data.frame(
        original_id = original_id[invalid],
        reason = if (is_response) "invalid_response" else "invalid_predictor",
        variable = column, detail = detail
      )
    }
  }

  valid <- predictors_valid & response_valid
  analysis <- active & valid
  prediction_potential <- active & predictors_valid
  fit <- which(analysis)
  candidates <- which(prediction_potential)

  primary <- rep("valid", length(row_ids))
  primary[which(!response_valid[runtime_position])] <- "invalid_response"
  # The invalid_transform slot belongs between predictor and response in F2.
  primary[which(!predictors_valid[runtime_position])] <- "invalid_predictor"
  primary[filtered] <- "filtered"
  categories <- c("filtered", "invalid_predictor", "invalid_transform",
                  "invalid_response", "valid")
  primary_counts <- stats::setNames(tabulate(match(primary, categories), length(categories)),
                                    categories)
  if (!universe_known)
    primary_counts["filtered"] <- NA_integer_

  rows <- data.frame(
    original_id = row_ids,
    original_position = if (universe_known) seq_along(row_ids) else rep(NA_integer_, n),
    runtime_position = runtime_position,
    analytic_position = match(runtime_position, fit),
    primary = primary
  )
  if (length(case_label))
    rows$case_label <- unname(data[[case_label]][runtime_position])

  # Rank all sortable runtime rows before selecting the analytic subset, so
  # excluded rows can leave gaps. With default order, known omitted rows
  # already have a position in the original sequence.
  tie_position <- if (universe_known) original_position else seq_len(n)
  if (length(order_by)) {
    value <- data[[order_by]]
    rows$order_value <- unname(value[runtime_position])
    key <- if (is.factor(value)) as.integer(value) else value
    available <- if (is.numeric(key)) is.finite(key) else !is.na(key)
    if (is.factor(value))
      available <- available & !is.na(levels(value)[key])
    sortable <- which(available)
    ordered <- sortable[order(key[sortable], tie_position[sortable], method = "radix")]
    rows$diagnostic_position <- match(runtime_position, ordered)
  } else {
    ordered <- order(tie_position, method = "radix")
    rows$diagnostic_position <- if (universe_known) rows$original_position else runtime_position
  }

  exclusions <- do.call(rbind, reasons)
  exclusions <- exclusions[order(match(exclusions$original_id, row_ids)), , drop = FALSE]
  rownames(exclusions) <- NULL
  analytic_data <- data[fit, c(response, predictors), drop = FALSE]
  candidate_data <- data[candidates, predictors, drop = FALSE]
  rownames(analytic_data) <- rownames(candidate_data) <- NULL
  factor_levels <- lapply(analytic_data[factors], function(value) {
    declared <- levels(value)
    list(declared = declared, observed = declared[declared %in% as.character(value)])
  })

  list(
    status = if (length(fit)) "ok" else "empty_sample",
    counts = list(
      original = if (universe_known) length(row_ids) else NA_integer_,
      runtime = n, active = sum(active), predictors_valid = sum(predictors_valid),
      valid = sum(valid), analysis = length(fit), prediction_potential = length(candidates),
      primary = primary_counts
    ),
    masks = list(
      original = if (universe_known) rep(TRUE, length(row_ids)) else NULL,
      active = active, predictors_valid = predictors_valid, response_valid = response_valid,
      valid = valid, analysis = analysis, prediction_potential = prediction_potential
    ),
    rows = rows,
    exclusions = exclusions,
    analysis = list(original_id = original_id[fit], data = analytic_data),
    candidates = list(original_id = original_id[candidates], data = candidate_data),
    factor_levels = factor_levels,
    diagnostic = list(
      runtime_positions = ordered[analysis[ordered]],
      order_basis = if (universe_known) "original" else "runtime_only"
    )
  )
}

# Expand one row-valued vector onto an explicit destination sequence.
.saraRegressionExpandRows <- function(values, original_id, target_ids) {
  if (missing(original_id) || !.saraRegressionIds(original_id))
    return(.saraRegressionInvalid("invalid_ids", "original_id"))
  if (missing(target_ids) || !.saraRegressionIds(target_ids) ||
      is.character(target_ids) != is.character(original_id) ||
      anyNA(match(original_id, target_ids)))
    return(.saraRegressionInvalid("invalid_target", "target_ids"))
  if (missing(values) || length(values) != length(original_id) ||
      (!.saraRegressionVector(values, c("integer", "double", "logical", "character")) &&
       !.saraRegressionFactor(values)))
    return(.saraRegressionInvalid("invalid_values", "values"))

  list(status = "ok", original_id = unname(target_ids),
       values = unname(values[match(target_ids, original_id)]))
}

.saraRegressionInvalid <- function(code, field, column = NULL) {
  list(status = "invalid_input", code = code, field = field, column = column)
}

.saraRegressionVector <- function(value, types) {
  !is.object(value) && is.null(dim(value)) && typeof(value) %in% types
}

.saraRegressionIds <- function(ids) {
  if (!.saraRegressionVector(ids, c("integer", "double", "character")))
    return(FALSE)

  # Text identity uses R's character equivalence across encodings.
  if (is.character(ids) && any(Encoding(ids) == "bytes"))
    return(FALSE)
  if (anyNA(ids) || anyDuplicated(ids))
    return(FALSE)

  if (is.character(ids)) all(nzchar(ids)) else all(is.finite(ids))
}

.saraRegressionFactor <- function(value) {
  base_factor <- identical(class(value), "factor") ||
    identical(class(value), c("ordered", "factor"))
  if (!base_factor || typeof(value) != "integer" || !is.null(dim(value)) ||
      !is.character(levels(value)) || anyDuplicated(levels(value)))
    return(FALSE)

  codes <- as.integer(value)
  all(is.na(codes) | (codes >= 1L & codes <= length(levels(value))))
}
