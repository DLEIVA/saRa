# F3-A.4: classical hierarchical inference.
# Contractual scenarios I31-I40.

.hierFit <- function(X, y, ids = seq_along(y)) {
  .saraRegressionFit(X, y, ids)
}

.hierExpect <- function(actual, expected,
                        tolerance = 1e-6) {

  expect_true(actual$available)
  expect_identical(actual$status, "ok")

  if (expected == 0) {
    expect_equal(actual$value, 0)
  } else {
    expect_lte(
      abs(actual$value / expected - 1),
      tolerance
    )
  }
}

.hierReference <- function(
    A, C, y, intercept) {

  a <- lm.fit(A, y)
  c <- lm.fit(C, y)

  rr <- sum(a$residuals^2)
  rf <- sum(c$residuals^2)

  gain <- rr - rf

  tss <- sum(
    (y - if (intercept) mean(y) else 0)^2
  )

  q <- c$rank - a$rank
  df <- c$df.residual

  f <- (gain/q)/(rf/df)

  c(
    delta_rss = gain,
    delta_r_squared = gain/tss,
    semipartial_r_squared = gain/tss,
    partial_r_squared = gain/rr,
    f = f,
    p = pf(f, q, df, lower.tail = FALSE),
    log_p = pf(
      f, q, df,
      lower.tail = FALSE,
      log.p = TRUE
    )
  )
}

.hierParity <- function(
    out, A, C, y, intercept) {

  expect_identical(out$status, "ok")

  ref <- .hierReference(A, C, y, intercept)

  for (field in names(ref)) {

    .hierExpect(
      out$measures[[field]],
      ref[[field]],
      tolerance = if (
        field %in% c("f", "p", "log_p")
      ) 1e-5 else 1e-6
    )
  }

  expect_identical(
    out$measures$delta_r_squared,
    out$measures$semipartial_r_squared
  )
}

.hierData <- function(n = 80L) {

  set.seed(2026121813)

  x <- rnorm(n)
  z <- rnorm(n)
  w <- rnorm(n)

  f <- factor(
    rep(c("a", "b", "c"), length.out = n)
  )

  data.frame(
    Y = 2 + x + 0.6*z - 0.4*w +
      0.5*x^2 + (f == "b") -
      0.8*(f == "c") +
      x*(f == "b") + rnorm(n),
    X = x,
    Z = z,
    W = w,
    F = f
  )
}

.hierModel <- function(
    data, interaction = FALSE,
    degree = NULL, intercept = TRUE) {

  fixture <- new.env()

  sys.source(
    testthat::test_path(
      "fixtures", "regression-spec",
      "model-fixture.R"
    ),
    fixture
  )

  spec <- fixture$make_model()

  index <- function(kind, id)
    which(vapply(spec, function(x)
      identical(x[["kind"]], kind) &&
      identical(x[["id"]], id), FALSE))

  spec[[index("variable", "3")]]$level_count <- 3L

  spec <- c(spec, list(
    list(
      kind = "level",
      owner = "3",
      position = 3L,
      value = "c"
    )
  ))

  spec[[1L]]$intercept <- intercept

  if (!interaction) {

    spec[[index("request", "10")]]$block <- "11"

    spec[[index("request", "10")]]$position <- 1L

    spec[[1L]]$counter <- "11"

    spec <- c(spec, list(
      list(
        kind = "block", id = "11",
        position = 2L,
        label = "Interaction"
      ),
      list(
        kind = "event", operation = "op1",
        position = 11L,
        target = "11", change = "create"
      )
    ))
  }

  if (!is.null(degree)) {

    spec[[index("term", "5")]]$family <- "ordinary"

    spec <- c(spec, list(
      list(
        kind = "integer_parameter",
        owner = "5", position = 1L,
        key = "degree",
        value = as.integer(degree)
      )
    ))
  }

  ids <- rev(seq_len(nrow(data))) + 100L

  prepared <- .saraRegressionBuilderPrepareSample(
    spec, fixture$bindings,
    data, ids,
    seq_len(nrow(data)) != nrow(data),
    1e8
  )

  stable <- .saraRegressionBuilderStabilizeSample(
    prepared, 1e8
  )

  transfer <- .saraRegressionBuilderTransfer(
    stable, 1e8
  )

  stopifnot(
    transfer$status == "transfer_prepared"
  )

  model <- transfer$models[["4"]]

  list(
    model = model,
    fit = do.call(
      .saraRegressionFit,
      model$fit_arguments
    )
  )
}

.hierPositions <- function(
    model, variable, main_only = FALSE) {

  which(vapply(
    model$column_map,
    function(col) {

      if (main_only &&
          length(col$operands) != 1L)
        return(FALSE)

      variable %in% vapply(
        col$operands,
        function(op) op$variable,
        ""
      )
    },
    FALSE
  ))
}

.hierContributionParity <- function(
    input, target, kind, remove) {

  before <- serialize(input, NULL)

  model <- input$model

  out <- .saraRegressionContribution(
    input$fit, model, target, kind
  )

  keep <- setdiff(
    seq_len(ncol(model$X)), remove
  )

  expect_identical(
    out$removed_positions, unname(remove)
  )

  expect_identical(
    out$retained_positions, keep
  )

  expect_identical(
    out$removed_columns,
    model$column_ids[remove]
  )

  expect_identical(
    out$retained_columns,
    model$column_ids[keep]
  )

  expect_identical(
    out$original_id, model$original_id
  )

  .hierParity(
    out,
    model$X[, keep, drop = FALSE],
    model$X,
    model$y,
    model$intercept
  )

  expect_identical(
    serialize(input, NULL), before
  )

  invisible(out)
}

test_that("I31 two nested blocks agree with anova lm", {

  d <- .hierData()

  for (intercept in c(TRUE, FALSE)) {

    m1 <- if (intercept)
      lm(Y ~ X, d) else lm(Y ~ 0 + X, d)

    m2 <- if (intercept)
      lm(Y ~ X + Z + F, d) else
        lm(Y ~ 0 + X + Z + F, d)

    A <- model.matrix(m1)
    C <- model.matrix(m2)

    a <- .hierFit(A, d$Y)
    c <- .hierFit(C, d$Y)

    before <- serialize(list(a, c), NULL)

    out <- .saraRegressionHierarchical(
      a, c, intercept
    )

    .hierParity(out, A, C, d$Y, intercept)

    ref <- anova(m1, m2)

    .hierExpect(
      out$measures$f,
      ref[["F"]][2L], 1e-5
    )

    .hierExpect(
      out$measures$p,
      ref[["Pr(>F)"]][2L], 1e-5
    )

    expect_identical(
      serialize(list(a, c), NULL), before
    )
  }
})

test_that("I32 consecutive block comparisons preserve their own denominators", {

  d <- .hierData()

  matrices <- list(
    model.matrix(~ X, d),
    model.matrix(~ X + Z, d),
    model.matrix(~ X + Z + W + F, d)
  )

  fits <- lapply(
    matrices, .hierFit, y = d$Y
  )

  before <- serialize(fits, NULL)

  out <- .saraRegressionBlocks(
    fits, TRUE
  )

  expect_identical(out$status, "ok")
  expect_length(out$comparisons, 2L)

  for (i in 1:2) {

    .hierParity(
      out$comparisons[[i]],
      matrices[[i]],
      matrices[[i + 1L]],
      d$Y, TRUE
    )
  }

  expect_identical(
    serialize(fits, NULL), before
  )
})

test_that("I33 factor contribution removes its complete evaluated coding", {

  d <- .hierData()

  d$Y[2L] <- NA
  d$X[5L] <- NA

  input <- .hierModel(d)

  remove <- .hierPositions(
    input$model, "3", TRUE
  )

  expect_length(remove, 2L)

  key <- input$model$column_map[[remove[1L]]]$component_key

  a <- .hierContributionParity(
    input, key, "term", remove
  )

  b <- .hierContributionParity(
    input, "3", "predictor", remove
  )

  expect_identical(a$measures, b$measures)

  expect_equal(
    length(input$model$original_id),
    nrow(d) - 3L
  )
})

test_that("I34 predictor contributions remove dependent interaction columns", {

  input <- .hierModel(
    .hierData(), interaction = TRUE
  )

  x <- .hierPositions(input$model, "2")
  f <- .hierPositions(input$model, "3")

  expect_length(x, 3L)
  expect_length(f, 4L)

  .hierContributionParity(
    input, "2", "predictor", x
  )

  .hierContributionParity(
    input, "3", "predictor", f
  )
})

test_that("I35 polynomial families and evaluated spline matrices are removed jointly", {

  d <- .hierData()

  for (degree in 2:3) {

    input <- .hierModel(d, degree = degree)

    remove <- .hierPositions(
      input$model, "2"
    )

    expect_length(remove, degree)

    .hierContributionParity(
      input, "2", "predictor", remove
    )
  }

  # Numerical comparison of complete evaluated
  # spline bases. F2 metadata-specific spline
  # contribution is additionally required in R3.

  A <- model.matrix(~ F, d)

  for (basis in list(
    splines::ns(d$X, df = 4L),
    splines::bs(d$X, df = 4L),
    poly(d$X, degree = 3L)
  )) {

    C <- cbind(A, basis)

    a <- .hierFit(A, d$Y)
    c <- .hierFit(C, d$Y)

    out <- .saraRegressionHierarchical(
      a, c, TRUE
    )

    .hierParity(out, A, C, d$Y, TRUE)

    expect_equal(
      out$comparison$df_incremental,
      ncol(basis)
    )
  }
})

test_that("I36 partial and semipartial measures use distinct denominators", {

  d <- .hierData()

  A <- model.matrix(~ X, d)
  C <- model.matrix(~ X + Z + F, d)

  out <- .saraRegressionHierarchical(
    .hierFit(A, d$Y),
    .hierFit(C, d$Y),
    TRUE
  )

  .hierParity(out, A, C, d$Y, TRUE)

  expect_gt(
    out$measures$partial_r_squared$value,
    out$measures$semipartial_r_squared$value
  )

  expect_identical(
    out$measures$delta_r_squared,
    out$measures$semipartial_r_squared
  )
})

test_that("I37 zero rank increment never authorizes an F test", {

  d <- .hierData()

  A <- model.matrix(~ X + F, d)

  a <- .hierFit(A, d$Y)

  for (c in list(
    a,
    .hierFit(cbind(A, A[, 2L]), d$Y)
  )) {

    out <- .saraRegressionHierarchical(
      a, c, TRUE
    )

    expect_equal(
      out$comparison$df_incremental, 0
    )

    for (field in c("f", "p", "log_p"))
      expect_false(out$measures[[field]]$available)

    expect_true(is.na(out$decision$reject))
  }

  out <- .saraRegressionHierarchical(
    a, a, TRUE
  )

  expect_equal(out$measures$delta_rss$value, 0)

  expect_identical(
    out$measures$delta_rss$resolution,
    "certified_zero"
  )
})

test_that("I38 approximate nesting retains D65 prohibition", {

  d <- 2^-40

  A <- matrix(c(1, d, 0, 0))

  C <- cbind(
    c(1, 0, 0, 0),
    c(0, 0, 1, 0)
  )

  y <- c(1/d, -0.25, 1, 1) * 2^-537

  a <- .hierFit(A, y)
  c <- .hierFit(C, y)

  reference <- .saraRegressionCompare(a, c)

  expect_identical(
    reference$code, "approximate_nesting"
  )

  out <- .saraRegressionHierarchical(
    a, c, FALSE
  )

  expect_identical(out$comparison, reference)

  expect_false(
    out$comparison$hierarchical_numerator_eligible
  )

  for (field in c(
    "delta_rss", "delta_r_squared",
    "partial_r_squared", "f", "p", "log_p"
  ))
    expect_false(out$measures[[field]]$available)

  expect_identical(out$inference_source, "none")
})

test_that("I39 sample response metadata and budget incompatibilities are rejected", {

  d <- .hierData()

  A <- model.matrix(~ X, d)
  C <- model.matrix(~ X + Z, d)

  a <- .hierFit(A, d$Y)

  wrong <- .hierFit(
    C, d$Y, rev(seq_along(d$Y))
  )

  out <- .saraRegressionHierarchical(
    a, wrong, TRUE
  )

  expect_identical(out$code, "sample_mismatch")
  expect_false(out$measures$f$available)

  wrong <- .hierFit(C, d$Y + 1)

  out <- .saraRegressionHierarchical(
    a, wrong, TRUE
  )

  expect_identical(out$code, "response_mismatch")
  expect_false(out$measures$f$available)

  c <- .hierFit(C, d$Y)

  expect_identical(
    .saraRegressionHierarchical(
      a, c, TRUE, byte_budget = 1
    )$status,
    "resource_limit"
  )

  input <- .hierModel(d)

  broken <- input$model

  broken$original_id <- rev(broken$original_id)

  expect_identical(
    .saraRegressionContribution(
      input$fit, broken, "2"
    )$code,
    "incompatible_model_metadata"
  )

  broken <- input$model

  broken$X[1L, 2L] <- broken$X[1L, 2L] + 1

  expect_identical(
    .saraRegressionContribution(
      input$fit, broken, "2"
    )$code,
    "incompatible_model_metadata"
  )

  expect_identical(
    .saraRegressionContribution(
      input$fit, input$model, "unknown"
    )$code,
    "unknown_contribution_target"
  )

  expect_identical(
    .saraRegressionContribution(
      input$fit, input$model, "2",
      byte_budget = 1
    )$status,
    "resource_limit"
  )
})

test_that("I40 certified zero and weak orthogonal gains remain distinct", {

  x <- rep(c(-1, 1), each = 32L)
  e <- rep(c(-1, 1), 32L)

  A <- matrix(1, 64L, 1L)
  C <- cbind(1, x)

  for (g in c(0, 2^-40, 2^-46)) {

    y <- e + x*g

    out <- .saraRegressionHierarchical(
      .hierFit(A, y),
      .hierFit(C, y),
      TRUE
    )

    expect_identical(out$status, "ok")

    if (g == 0) {

      expect_identical(
        out$measures$delta_rss$resolution,
        "certified_zero"
      )

      expect_equal(out$measures$f$value, 0)
      expect_equal(out$measures$p$value, 1)
      expect_equal(out$measures$log_p$value, 0)
      expect_false(out$decision$reject)

    } else {

      .hierExpect(
        out$measures$delta_rss, 64*g^2
      )

      .hierExpect(
        out$measures$f, 62*g^2, 1e-5
      )

      .hierExpect(
        out$measures$partial_r_squared,
        g^2/(1 + g^2)
      )
    }
  }
})

test_that("I40 perfect fits and saturation do not authorize classical inference", {

  x <- rep(c(-1, 1), each = 8L)

  out <- .saraRegressionHierarchical(
    .hierFit(matrix(1, 16L, 1L), x),
    .hierFit(cbind(1, x), x),
    TRUE
  )

  expect_false(out$measures$f$available)
  expect_false(out$measures$p$available)

  y <- c(5, 6)

  out <- .saraRegressionHierarchical(
    .hierFit(matrix(1, 2L, 1L), y),
    .hierFit(cbind(1, 1:2), y),
    TRUE
  )

  expect_false(out$measures$f$available)
  expect_false(out$measures$p$available)
})

# OBS-03/04: a contribution must be bound to the
# original complete design, not just its effective
# retained column space.

.hierIdentityFixture <- function(
    aliased = TRUE,
    interaction = FALSE,
    degree = NULL,
    intercept = TRUE) {

  fixture <- new.env()

  sys.source(
    testthat::test_path(
      "fixtures",
      "regression-spec",
      "model-fixture.R"
    ),
    fixture
  )

  set.seed(2026121812)

  n <- 60L

  x <- rnorm(n)

  f <- factor(rep(
    c("a", "b", "c"),
    length.out = n
  ))

  d <- data.frame(
    Y = 2 + x + 0.5*x^2 +
      (f == "b") - 0.7*(f == "c") +
      x*(f == "b") + rnorm(n),
    X = if (aliased)
      as.double(f == "b") else x,
    F = f
  )

  d$Y[2L] <- NA
  d$X[5L] <- NA

  spec <- fixture$make_model()

  index <- function(kind, id)
    which(vapply(
      spec,
      function(record)
        identical(record[["kind"]], kind) &&
        identical(record[["id"]], id),
      FALSE
    ))

  spec[[index("variable", "3")]]$level_count <- 3L

  spec <- c(spec, list(
    list(
      kind = "level",
      owner = "3",
      position = 3L,
      value = "c"
    )
  ))

  spec[[1L]]$intercept <- intercept

  if (!interaction) {

    spec[[index("request", "10")]]$block <- "11"

    spec[[index("request", "10")]]$position <- 1L

    spec[[1L]]$counter <- "11"

    spec <- c(spec, list(
      list(
        kind = "block",
        id = "11",
        position = 2L,
        label = "Interaction"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 11L,
        target = "11",
        change = "create"
      )
    ))
  }

  if (!is.null(degree)) {

    spec[[index("term", "5")]]$family <- "ordinary"

    spec <- c(spec, list(
      list(
        kind = "integer_parameter",
        owner = "5",
        position = 1L,
        key = "degree",
        value = as.integer(degree)
      )
    ))
  }

  prepared <- .saraRegressionBuilderPrepareSample(
    spec, fixture$bindings, d,
    rev(seq_len(nrow(d))) + 100L,
    seq_len(nrow(d)) != nrow(d),
    1e8
  )

  stable <- .saraRegressionBuilderStabilizeSample(
    prepared, 1e8
  )

  transfer <- .saraRegressionBuilderTransfer(
    stable, 1e8
  )

  stopifnot(
    identical(
      transfer$status,
      "transfer_prepared"
    )
  )

  model <- transfer$models[["4"]]

  list(
    model = model,
    fit = do.call(
      .saraRegressionFit,
      model$fit_arguments
    )
  )
}

test_that(
  "OBS-04 binds contributions to every original design column",
  {

    input <- .hierIdentityFixture()

    fit <- input$fit
    model <- input$model

    frozen <- serialize(input, NULL)

    expect_identical(fit$rank, 3L)
    expect_identical(fit$p, 4L)
    expect_identical(fit$discarded, 3L)

    expect_identical(
      fit$comparison_basis$discarded_design,
      unname(model$X[, 3L, drop = FALSE])
    )

    expect_identical(
      model$X[, 2L],
      model$X[, 3L]
    )

    targets <- c(
      "2", "3", model$component_keys
    )

    kinds <- c(
      "predictor", "predictor",
      rep("term", length(model$component_keys))
    )

    reference <- lapply(
      seq_along(targets),
      function(i)
        .saraRegressionContribution(
          fit, model,
          targets[i], kinds[i]
        )
    )

    expect_identical(
      reference[[1L]]$df_incremental,
      0L
    )

    expect_equal(
      reference[[1L]]$measures$delta_rss$value,
      0
    )

    expect_false(
      reference[[1L]]$measures$f$available
    )

    expect_false(
      reference[[1L]]$measures$p$available
    )

    # Independent reference for the legitimate
    # zero-rank-increment contribution.

    full_lm <- lm.fit(model$X, model$y)

    reduced_lm <- lm.fit(
      model$X[, -2L, drop = FALSE],
      model$y
    )

    expect_equal(
      full_lm$rank,
      reduced_lm$rank
    )

    expect_equal(
      sum(full_lm$residuals^2),
      sum(reduced_lm$residuals^2),
      tolerance = 1e-10
    )

    mutations <- list(
      zero = rep(0, fit$n),
      intercept = model$X[, 1L],
      other_factor = model$X[, 4L],
      scale = 2*model$X[, 3L],
      sign = -model$X[, 3L],
      combine =
        model$X[, 3L] + model$X[, 4L]
    )

    perturbed <- model$X[, 3L]
    perturbed[1L] <- perturbed[1L] + 0.125

    mutations$perturbed <- perturbed

    for (replacement in mutations) {

      bad <- model
      bad$X[, 3L] <- replacement

      expect_false(
        identical(bad$X, model$X)
      )

      expect_null(
        .saraInferenceModelColumns(fit, bad)
      )

      for (i in seq_along(targets)) {

        out <- .saraRegressionContribution(
          fit, bad,
          targets[i], kinds[i]
        )

        expect_identical(
          out$code,
          "incompatible_model_metadata"
        )

        expect_false(out$status == "ok")
      }
    }

    # Mutating both copies in the transfer
    # does not change the original fit identity.

    bad <- model
    bad$X[, 3L] <- 0
    bad$fit_arguments$X <- bad$X

    expect_null(
      .saraInferenceModelColumns(fit, bad)
    )

    for (i in seq_along(targets)) {

      out <- .saraRegressionContribution(
        fit, bad,
        targets[i], kinds[i]
      )

      expect_identical(
        out$code,
        "incompatible_model_metadata"
      )
    }

    # An exact no-op must remain admissible.

    same <- model
    same$X[, 3L] <- same$X[, 2L]

    expect_identical(same, model)

    for (i in seq_along(targets)) {

      expect_identical(
        .saraRegressionContribution(
          fit, same,
          targets[i], kinds[i]
        ),
        reference[[i]]
      )
    }

    # A missing discarded-design certificate
    # must not authorize contributions.

    legacy <- fit

    legacy$comparison_basis$discarded_design <- NULL

    for (i in seq_along(targets)) {

      expect_identical(
        .saraRegressionContribution(
          legacy, model,
          targets[i], kinds[i]
        )$code,
        "incompatible_model_metadata"
      )
    }

    expect_identical(
      serialize(input, NULL),
      frozen
    )
  }
)

test_that(
  "OBS-04 preserves rank-zero and full-rank design identities",
  {

    y <- sin(seq_len(20L))

    X <- cbind(
      intercept = 1,
      x = seq_len(20L)
    )

    full <- .saraRegressionFit(
      X, y, seq_along(y)
    )

    expect_identical(full$rank, 2L)

    expect_null(
      full$comparison_basis$discarded_design
    )

    Z <- matrix(0, 20L, 3L)

    zero <- .saraRegressionFit(
      Z, y, seq_along(y)
    )

    expect_identical(zero$rank, 0L)

    expect_identical(
      zero$comparison_basis$discarded_design,
      unname(Z[, zero$discarded, drop = FALSE])
    )
  }
)

test_that(
  "OBS-03 rejects incompatible component column positions",
  {

    for (intercept in c(TRUE, FALSE)) {

      for (interaction in c(TRUE, FALSE)) {

        for (degree in list(NULL, 3L)) {

          input <- .hierIdentityFixture(
            aliased = FALSE,
            interaction = interaction,
            degree = degree,
            intercept = intercept
          )

          fit <- input$fit
          model <- input$model

          frozen <- serialize(input, NULL)

          expect_false(is.null(
            .saraInferenceModelColumns(fit, model)
          ))

          components <- which(vapply(
            model$column_map,
            function(column)
              identical(
                column$kind,
                "component"
              ),
            FALSE
          ))

          for (j in components) {

            for (position in list(
              999L, 0L, -1L, NA_integer_,
              1.5, "1", integer(), c(1L, 2L)
            )) {

              bad <- model

              bad$column_map[[j]]$component_column <-
                position

              expect_null(
                .saraInferenceModelColumns(
                  fit, bad
                )
              )

              expect_identical(
                .saraRegressionContribution(
                  fit, bad, "2", "predictor"
                )$code,
                "incompatible_model_metadata"
              )
            }
          }

          # Valid but duplicated positions
          # must also be rejected.

          keys <- vapply(
            model$column_map[components],
            function(column)
              column$component_key,
            ""
          )

          groups <- split(components, keys)

          for (group in groups) {

            if (length(group) < 2L)
              next

            bad <- model

            bad$column_map[[group[2L]]]$component_column <-
              1L

            expect_null(
              .saraInferenceModelColumns(
                fit, bad
              )
            )
          }

          expect_identical(
            serialize(input, NULL),
            frozen
          )
        }
      }
    }
  }
)


.hierOperandFixture <- local({
fixture <- new.env()

sys.source(
  if (file.exists(
    "fixtures/regression-spec/model-fixture.R"
  ))
    "fixtures/regression-spec/model-fixture.R"
  else
    "tests/testthat/fixtures/regression-spec/model-fixture.R",
  fixture
)

set.seed(2026121819)

n <- 100L

x <- sort(runif(n, -2, 2))

f <- factor(sample(
  rep(c("a", "b", "c"), length.out = n)
))

d <- data.frame(
  Y = 2 + sin(2*x) + 0.4*x^2 +
    (f == "b") - 0.6*(f == "c") +
    x*(f == "b") + rnorm(n, sd = 0.5),
  X = x,
  F = f
)

d$Y[2L] <- NA
d$X[5L] <- NA

ids <- rev(seq_len(n)) + 100L

eligible <- seq_len(n) != n

.hierOperandBuild <- function(
    family, width,
    intercept, interaction) {

  spec <- fixture$make_model()

  index <- function(kind, id)
    which(vapply(
      spec,
      function(record)
        identical(record[["kind"]], kind) &&
        identical(record[["id"]], id),
      FALSE
    ))

  spec[[index("variable", "3")]]$level_count <- 3L

  spec <- c(spec, list(
    list(
      kind = "level",
      owner = "3",
      position = 3L,
      value = "c"
    )
  ))

  spec[[1L]]$intercept <- intercept

  spec[[index("term", "5")]]$family <- family

  if (family == "orthogonal") {

    spec <- c(spec, list(
      list(
        kind = "integer_parameter",
        owner = "5",
        position = 1L,
        key = "degree",
        value = as.integer(width)
      )
    ))

  } else {

    spec <- c(spec, list(
      list(
        kind = "text_parameter",
        owner = "5",
        position = 1L,
        key = "mode",
        value = "automatic"
      ),
      list(
        kind = "integer_parameter",
        owner = "5",
        position = 2L,
        key = "df",
        value = as.integer(width)
      )
    ))
  }

  if (!interaction) {

    spec[[index("request", "10")]]$block <- "11"

    spec[[index("request", "10")]]$position <- 1L

    spec[[1L]]$counter <- "11"

    spec <- c(spec, list(
      list(
        kind = "block", id = "11",
        position = 2L,
        label = "Interaction"
      ),
      list(
        kind = "event", operation = "op1",
        position = 11L, target = "11",
        change = "create"
      )
    ))
  }

  prepared <- .saraRegressionBuilderPrepareSample(
    spec, fixture$bindings, d, ids,
    eligible, 1e8
  )

  stable <- .saraRegressionBuilderStabilizeSample(
    prepared, 1e8
  )

  transfer <- .saraRegressionBuilderTransfer(
    stable, 1e8
  )

  if (!identical(
      transfer$status, "transfer_prepared")) {

    cat("=== F2 CONSTRUCTION FAILURE ===\n")

    dput(spec)

    for (stage in list(
      prepared, stable, transfer
    )) {

      print(stage[intersect(
        names(stage),
        c("status", "code", "reason",
          "path", "detail", "diagnostics")
      )])
    }

    stop("F2 transfer not prepared")
  }

  model <- transfer$models[["4"]]

  list(
    model = model,
    fit = do.call(
      .saraRegressionFit,
      model$fit_arguments
    )
  )
}


.hierOperandBuild
})


test_that(
  "OBS-05 preserves legitimate F2 basis products",
  {

    for (family in c(
      "orthogonal",
      "natural_spline",
      "b_spline"
    )) {

      width <- if (family == "orthogonal")
        2L else 3L

      for (intercept in c(TRUE, FALSE)) {

        for (interaction in c(TRUE, FALSE)) {

          input <- .hierOperandFixture(
            family, width,
            intercept, interaction
          )

          model <- input$model
          fit <- input$fit

          frozen <- serialize(input, NULL)

          expect_identical(
            fit$status, "ok"
          )

          expect_false(is.null(
            .saraInferenceModelColumns(
              fit, model
            )
          ))

          expect_identical(
            fit$n, 97L
          )

          for (target in c("2", "3")) {

            result <-
              .saraRegressionContribution(
                fit, model, target,
                "predictor"
              )

            expect_identical(
              result$status, "ok"
            )

            expect_identical(
              result$original_id,
              model$original_id
            )

            expect_identical(
              result$comparison$nesting_status,
              "exact"
            )
          }

          for (key in model$component_keys) {

            result <-
              .saraRegressionContribution(
                fit, model, key, "term"
              )

            expect_identical(
              result$status, "ok"
            )
          }

          expect_identical(
            serialize(input, NULL),
            frozen
          )
        }
      }
    }
  }
)

test_that(
  "OBS-05 rejects malformed and displaced operand indices",
  {

    for (family in c(
      "orthogonal",
      "natural_spline",
      "b_spline"
    )) {

      width <- if (family == "orthogonal")
        2L else 3L

      input <- .hierOperandFixture(
        family, width,
        TRUE, TRUE
      )

      fit <- input$fit
      model <- input$model

      frozen <- serialize(input, NULL)

      reject <- function(bad) {

        expect_null(
          .saraInferenceModelColumns(
            fit, bad
          )
        )

        result <-
          .saraRegressionContribution(
            fit, bad, "2", "predictor"
          )

        expect_identical(
          result$status, "invalid_input"
        )

        expect_identical(
          result$code,
          "incompatible_model_metadata"
        )
      }

      for (j in seq_along(
        model$column_map
      )) {

        ops <- model$column_map[[j]]$operands

        for (k in seq_along(ops)) {

          op <- ops[[k]]

          for (field in c(
            "selected_position",
            "basis_column"
          )) {

            alternative <- if (
              op[[field]] == 1L
            ) 2L else 1L

            values <- list(
              999L,
              0L,
              -1L,
              NA_integer_,
              1.5,
              "1",
              integer(),
              c(1L, 2L),
              NULL,
              alternative
            )

            for (value in values) {

              bad <- model

              bad$column_map[[j]]$
                operands[[k]][[field]] <-
                value

              expect_false(
                identical(bad, model)
              )

              reject(bad)
            }
          }
        }
      }

      expect_identical(
        serialize(input, NULL),
        frozen
      )
    }
  }
)

test_that(
  "OBS-05 rejects coordinated operand index mutations",
  {

    for (family in c(
      "orthogonal",
      "natural_spline",
      "b_spline"
    )) {

      width <- if (family == "orthogonal")
        3L else 4L

      input <- .hierOperandFixture(
        family, width,
        TRUE, TRUE
      )

      fit <- input$fit
      model <- input$model

      frozen <- serialize(input, NULL)

      reject <- function(bad) {

        expect_false(
          identical(bad, model)
        )

        expect_null(
          .saraInferenceModelColumns(
            fit, bad
          )
        )

        result <-
          .saraRegressionContribution(
            fit, bad, "2", "predictor"
          )

        expect_identical(
          result$status, "invalid_input"
        )

        expect_identical(
          result$code,
          "incompatible_model_metadata"
        )
      }

      # Change both indices coherently within
      # one operand, leaving X unchanged.

      for (j in seq_along(
        model$column_map
      )) {

        ops <- model$column_map[[j]]$operands

        for (k in seq_along(ops)) {

          op <- ops[[k]]

          if (!identical(
            op$variable, "2"
          ))
            next

          bad <- model

          replacement <- if (
            op$selected_position == 1L
          ) 2L else 1L

          bad$column_map[[j]]$
            operands[[k]]$selected_position <-
            replacement

          bad$column_map[[j]]$
            operands[[k]]$basis_column <-
            replacement

          reject(bad)
        }
      }

      # Reverse all indices of the same
      # functional basis in every component.

      bad <- model

      for (j in seq_along(
        model$column_map
      )) {

        ops <- model$column_map[[j]]$operands

        for (k in seq_along(ops)) {

          op <- ops[[k]]

          if (!identical(
            op$variable, "2"
          ))
            next

          replacement <- as.integer(
            width + 1L -
              op$selected_position
          )

          bad$column_map[[j]]$
            operands[[k]]$selected_position <-
            replacement

          bad$column_map[[j]]$
            operands[[k]]$basis_column <-
            replacement
        }
      }

      reject(bad)

      expect_identical(
        serialize(input, NULL),
        frozen
      )
    }
  }
)


# OBS-06: provisional D125 planning allowances.
# These tests certify admission policy, not physical
# peak memory consumption of the R process.

.hierResourceWorkspace <- function(n,p,copies) {
  8*as.double(n)*p*(copies+1) +
    8*min(n,p)^2
}

.hierResourceFixture <- function(
    n=32L, intercept=TRUE) {

  x <- rep(c(-1,1),length.out=n)
  z <- rep(c(-1,-1,1,1),length.out=n)
  e <- rep(
    c(-1,-1,-1,-1,1,1,1,1),
    length.out=n
  )

  y <- 2*x+z+e

  if (intercept) {
    X <- cbind(1,x,z)
    y <- y+3
    widths <- 1:3
  } else {
    X <- cbind(x,z)
    widths <- 1:2
  }

  lapply(
    widths,
    function(p)
      .saraRegressionFit(
        X[,seq_len(p),drop=FALSE],
        y,seq_len(n)
      )
  )
}

.hierResourceStatistical <- function(x) {
  x$resources <- NULL
  x
}

test_that(
  "OBS-06-A enforces exact hierarchical resource boundaries",
  {

    for (n in c(16L,32L,97L)) {

      for (intercept in c(TRUE,FALSE)) {

        fits <- .hierResourceFixture(
          n,intercept
        )

        reduced <- fits[[1L]]
        full <- fits[[length(fits)]]

        work <- .hierResourceWorkspace(
          n,reduced$p+full$p+2,40
        )

        required <- work+131072

        reference <-
          .saraRegressionHierarchical(
            reduced,full,intercept
          )

        expect_identical(
          reference$status,"ok"
        )

        for (offset in -1:1) {

          result <-
            .saraRegressionHierarchical(
              reduced,full,intercept,
              byte_budget=required+offset
            )

          expect_equal(
            result$resources$estimated_bytes,
            required
          )

          expect_equal(
            result$resources$workspace_bytes,
            work
          )

          expect_equal(
            result$resources$result_reserve_bytes,
            131072
          )

          if (offset<0) {

            expect_identical(
              result$status,"resource_limit"
            )

            expect_identical(
              result$code,
              "hierarchical_budget_exceeded"
            )

            expect_null(result$comparison)

          } else {

            expect_identical(
              .hierResourceStatistical(result),
              .hierResourceStatistical(reference)
            )

            expect_lte(
              as.numeric(object.size(result)),
              131072
            )
          }
        }
      }
    }
  }
)

test_that(
  "OBS-06-B admits block sequences only within aggregate budgets",
  {

    for (n in c(16L,32L,97L)) {

      for (intercept in c(TRUE,FALSE)) {

        fits <- .hierResourceFixture(
          n,intercept
        )

        # Include repeated models to exercise
        # persistent results with zero rank gain.
        fits <- c(
          fits,
          rep(list(fits[[length(fits)]]),3L)
        )

        count <- length(fits)-1L

        work <- vapply(
          seq_len(count),
          function(i)
            .hierResourceWorkspace(
              n,
              fits[[i]]$p+
                fits[[i+1L]]$p+2,
              40
            ),
          0
        )

        overhead <- 4096+256*count

        required <- overhead+
          max(work+131072*seq_len(count))

        reference <- .saraRegressionBlocks(
          fits,intercept
        )

        expect_identical(
          reference$status,"ok"
        )

        for (offset in -1:1) {

          result <- .saraRegressionBlocks(
            fits,intercept,
            byte_budget=required+offset
          )

          expect_equal(
            result$resources$estimated_bytes,
            required
          )

          expect_equal(
            result$resources$persistent_reserve_bytes,
            131072*count
          )

          expect_equal(
            result$resources$overhead_bytes,
            overhead
          )

          if (offset<0) {

            expect_identical(
              result$status,"resource_limit"
            )

            expect_identical(
              result$code,
              "block_sequence_budget_exceeded"
            )

            expect_null(result$comparisons)

          } else {

            expect_identical(
              result$status,"ok"
            )

            expect_length(
              result$comparisons,count
            )

            expect_identical(
              lapply(
                result$comparisons,
                .hierResourceStatistical
              ),
              lapply(
                reference$comparisons,
                .hierResourceStatistical
              )
            )

            expect_lte(
              as.numeric(object.size(result)),
              required
            )
          }
        }
      }
    }
  }
)

test_that(
  "OBS-06-C accounts for dimensional contribution storage",
  {

    for (family in c(
      "orthogonal",
      "natural_spline",
      "b_spline"
    )) {

      for (intercept in c(TRUE,FALSE)) {

        for (interaction in c(TRUE,FALSE)) {

          width <- if (family=="orthogonal")
            3L else 4L

          input <- .hierOperandFixture(
            family,width,
            intercept,interaction
          )

          fit <- input$fit
          model <- input$model

          reserve <- 262144+
            16*as.double(fit$n)+
            512*as.double(fit$p)

          work <- .hierResourceWorkspace(
            fit$n,2*fit$p+2,60
          )

          required <- work+reserve

          for (target in c("2","3")) {

            reference <-
              .saraRegressionContribution(
                fit,model,target
              )

            expect_identical(
              reference$status,"ok"
            )

            for (offset in -1:1) {

              result <-
                .saraRegressionContribution(
                  fit,model,target,
                  byte_budget=required+offset
                )

              expect_equal(
                result$resources$estimated_bytes,
                required
              )

              expect_equal(
                result$resources$workspace_bytes,
                work
              )

              expect_equal(
                result$resources$result_reserve_bytes,
                reserve
              )

              if (offset<0) {

                expect_identical(
                  result$status,"resource_limit"
                )

                expect_identical(
                  result$code,
                  "contribution_budget_exceeded"
                )

                expect_null(result$comparison)

              } else {

                expect_identical(
                  result$status,"ok"
                )

                expect_identical(
                  .hierResourceStatistical(result),
                  .hierResourceStatistical(reference)
                )

                expect_lte(
                  as.numeric(object.size(result)),
                  reserve
                )
              }
            }
          }
        }
      }
    }
  }
)

test_that(
  "OBS-06-D rejects invalid resource budgets across APIs",
  {

    input <- .hierOperandFixture(
      "orthogonal",2L,TRUE,TRUE
    )

    full <- input$fit
    model <- input$model

    reduced <- .saraRegressionFit(
      model$X[,1L,drop=FALSE],
      model$y,model$original_id
    )

    budgets <- list(
      0,-1,NA_real_,Inf,-Inf,
      NaN,1.5,"1000000",
      numeric(),c(1,2),
      TRUE,NULL,2^53,
      structure(1e8,names="budget")
    )

    for (budget in budgets) {

      results <- list(

        .saraRegressionHierarchical(
          reduced,full,TRUE,
          byte_budget=budget
        ),

        .saraRegressionBlocks(
          list(reduced,full),TRUE,
          byte_budget=budget
        ),

        .saraRegressionContribution(
          full,model,"2",
          byte_budget=budget
        )
      )

      for (result in results) {

        expect_identical(
          result$status,"invalid_input"
        )

        expect_identical(
          result$code,
          "invalid_resource_budget"
        )
      }
    }
  }
)

test_that(
  "OBS-06-E protects dimensional resource arithmetic",
  {

    for (n in c(
      0,1,97,1000,100000,1000000
    )) {

      for (p in c(
        0,1,9,100,10000
      )) {

        expected <- 262144+16*n+512*p

        observed <-
          .saraContributionResultReserve(n,p)

        expect_equal(
          observed,expected
        )

        expect_equal(
          .saraContributionResultReserve(
            n+1,p
          )-observed,
          16
        )

        expect_equal(
          .saraContributionResultReserve(
            n,p+1
          )-observed,
          512
        )
      }
    }

    for (dims in list(
      c(2^52,1),
      c(1,2^52),
      c(2^40,2^52),
      c(2^53-1,2^53-1)
    )) {

      result <- .saraRegressionSpecResult({

        list(
          status="planned",
          reserve=
            .saraContributionResultReserve(
              dims[1],dims[2]
            )
        )
      })

      expect_identical(
        result$status,"resource_limit"
      )
    }

    for (n in c(
      .Machine$integer.max+1,
      2^40,2^52
    )) {

      for (p in c(10,100,2^40)) {

        plan <- .saraHierarchicalResourcePlan(
          n,p,128*1024^2,40L
        )

        expect_identical(
          plan$status,"resource_limit"
        )

        expect_false(
          isTRUE(plan$matrix_allocated)
        )
      }
    }
  }
)

test_that(
  "OBS-06-F preserves inputs after resource admission and rejection",
  {

    for (intercept in c(TRUE,FALSE)) {

      fits <- .hierResourceFixture(
        32L,intercept
      )

      frozen <- serialize(fits,NULL)

      for (budget in c(1,128*1024^2)) {

        invisible(
          .saraRegressionHierarchical(
            fits[[1L]],
            fits[[length(fits)]],
            intercept,
            byte_budget=budget
          )
        )

        expect_identical(
          serialize(fits,NULL),
          frozen
        )

        invisible(
          .saraRegressionBlocks(
            fits,intercept,
            byte_budget=budget
          )
        )

        expect_identical(
          serialize(fits,NULL),
          frozen
        )
      }

      input <- .hierOperandFixture(
        "b_spline",4L,
        intercept,TRUE
      )

      frozen <- serialize(input,NULL)

      for (budget in c(1,128*1024^2)) {

        for (target in c("2","3")) {

          invisible(
            .saraRegressionContribution(
              input$fit,input$model,target,
              byte_budget=budget
            )
          )

          expect_identical(
            serialize(input,NULL),
            frozen
          )
        }
      }
    }
  }
)
