product_fit <- function(X, y, order = seq_along(y)) {
  saRa:::.saraRegressionFit(X[order, , drop = FALSE], y[order], order)
}

product_point <- function(fit, L) {
  saRa:::.saraRegressionEvaluate(fit, L)$rows[[1L]]
}

test_that("compensated products retain the rational residue outside double range", {
  d <- 2^-27
  for (power in c(-500, 0, 40, 510, 525)) {
    a <- 2^power
    for (sgn in c(-1, 1)) {
      for (perm in list(1:3, 3:1)) {
        X <- diag(3)[, 1:2]
        y <- sgn * a * c(1-d, -1, 0)
        ref <- -sgn * 2^(2*power-54)
        fit <- product_fit(X, y, perm)
        point <- product_point(fit, a*c(1+d, 1))
        expect_true(point$estimable)
        expect_identical(point$value_status, "ok")
        expect_identical(point$value, ref)
        reversed <- product_point(product_fit(X[, 2:1], y, perm), a*c(1, 1+d))
        expect_identical(reversed$value, ref)
      }
    }
  }
})

test_that("expansions survive projection and round subnormals only at the end", {
  d <- 2^-27
  terms <- lapply(c(1-d, -1), saRa:::.saraOlsBinary)
  first <- saRa:::.saraOlsProjectedTerms(terms, matrix(c(1+d, 1), 2))
  expect_identical(saRa:::.saraOlsRestoreTerms(first[[1L]])$value, -d*d)
  first <- list(list(mantissa=c(1,1), exponent=c(0,-54)), saRa:::.saraOlsBinary(-1))
  second <- saRa:::.saraOlsProjectedTerms(first, matrix(1, 2))
  expect_identical(saRa:::.saraOlsRestoreTerms(second[[1L]])$value, 2^-54)

  a <- 2^-600
  smallest <- 2^-1074
  for (sgn in c(-1, 1)) {
    f <- product_fit(diag(2), sgn * c(a, a))
    expect_identical(product_point(f, c(2^-475, 2^-475))$value, sgn*smallest)
    expect_identical(product_point(f, c(2^-475, 2^-550))$value, sgn*smallest)
    expect_identical(product_point(f, c(2^-475, -2^-550))$value_reason, "underflow")
    expect_identical(product_point(f, c(2^-475, 0))$value_reason, "underflow")
    expect_identical(product_point(f, c(2^-474, 2^-475))$value, sgn*2*smallest)
  }
  midpoint <- list(mantissa = c(1, -1), exponent = c(1024, 970))
  expect_identical(saRa:::.saraOlsRestoreTerms(midpoint)$reason, "overflow")
  below <- list(mantissa = c(1, -1, -1), exponent = c(1024, 970, 0))
  expect_identical(saRa:::.saraOlsRestoreTerms(below)$value, .Machine$double.xmax)
})

test_that("power-separated divisors preserve common exact cancellations", {
  for (power in c(0, 400, 900)) {
    a <- 2^power
    f <- product_fit(diag(c(3, 6, 7)), c(a, a, 1))
    point <- product_point(f, c(2, -4, 7))
    expect_identical(point$value_status, "ok")
    expect_identical(point$value, 1)
    zero <- product_point(f, c(2, -4, 0))
    expect_identical(zero$value, 0)
    expect_identical(zero$value_resolution, "computed_zero")
    expect_identical(product_point(f, c(0, 0, 0))$value_resolution, "certified_zero")
  }
  f <- product_fit(diag(c(3, 5, 15)), c(1, 1, 1))
  p <- product_point(f, c(1, 1, -8))
  expect_true(p$estimable)
  expect_identical(p$value_status, "precision_insufficient")
  expect_true(is.na(p$value))
})

test_that("a lost retained column can be recovered or confined to its support", {
  for (unit in c(1, -1)) {
    X <- matrix(unit * c(2^600, 2^-600, 0), 3)
    y <- c(0, 2^500, 0)
    for (perm in list(1:3, c(2, 3, 1))) {
      f <- product_fit(X, y, perm)
      expect_identical(f$diagnostics$normalization_loss, 1L)
      expect_identical(f$fitted[perm == 1L], 2^-700)
      expect_identical(f$availability$beta_reference$reason, "underflow")
      expect_identical(product_point(f, unit * 2^600)$value, 2^-700)
    }
  }

  X <- cbind(c(2^600,2^-600,0,0,0,0),c(1,1,0,0,0,0),c(0,0,1,1,0,0))
  y <- c(0,2^500,3,7,0,0)
  for (perm in list(1:6, c(4, 6, 2, 3, 1, 5))) {
    f <- product_fit(X,y,perm)
    expect_identical(f$rank, 3L)
    expect_identical(f$resolution$method, "isolated_columns")
    expect_true(all(is.na(f$beta_reference[1:2])))
    expect_identical(f$availability$beta_reference$status[1:2],
                     rep("precision_insufficient", 2))
    expect_identical(f$beta_reference[3], 5)
    expect_identical(f$fitted[perm %in% c(3,4)], c(5,5))
    expect_identical(product_point(f, c(0,0,1))$value, 5)
    failed <- product_point(f, c(2^600,0,0))
    expect_true(failed$estimable)
    expect_identical(failed$value_status, "precision_insufficient")
    zero <- product_point(f, c(0,0,0))
    expect_identical(zero$value_resolution, "certified_zero")
    expect_identical(saRa:::.saraRegressionCompare(f,f)$code, "precision_insufficient")
  }
})

test_that("loss in a discarded column does not taint an independent profile", {
  X <- cbind(c(1,0,0,0), c(0,1,0,0), c(2^600,0,2^-600,0))
  y <- c(2,3,7,0)
  f <- product_fit(X,y)
  expect_identical(f$rank, 2L)
  expect_identical(f$diagnostics$normalization_loss, c(0L,0L,1L))
  expect_identical(f$resolution$normalization_query_loss, c(1L,3L))
  rows <- saRa:::.saraRegressionEvaluate(f, rbind(c(1,0,2^600),c(0,1,0),c(0,NA,0)))$rows
  expect_true(rows[[1L]]$estimable)
  expect_identical(rows[[1L]]$value_status, "precision_insufficient")
  expect_true(rows[[2L]]$estimable)
  expect_equal(rows[[2L]]$value, 3, tolerance = 1e-12)
  expect_identical(rows[[3L]]$status, "invalid_input")
  zero <- product_fit(X, rep(0, 4))
  expect_identical(product_point(zero, c(1,0,2^600))$value_resolution, "certified_zero")

  X <- cbind(c(2^600,2^-600,0,0,0,0),c(1,1,0,0,0,0),c(0,0,1,1,0,0))
  X <- cbind(X, 2*X[,3])
  f <- product_fit(X,c(0,2^500,3,7,0,0))
  expect_identical(f$rank, 3L)
  expect_identical(f$resolution$unavailable_query_block, c(1L,2L))
  expect_true(all(is.na(f$beta_reference[1:2])))
  independent <- product_point(f, c(0,0,1,2))
  expect_true(independent$estimable)
  expect_equal(independent$value, 5, tolerance = 1e-12)
})

test_that("a response loss leaves an isolated supported coefficient usable", {
  largest <- .Machine$double.xmax
  X <- cbind(c(1,1,0), c(0,0,1))
  f <- product_fit(X,c(largest,largest,2^-1074))
  expect_identical(f$diagnostics$response_scaling_loss, 3L)
  expect_identical(f$beta_reference[1], largest)
  expect_identical(f$availability$beta_reference$status[1], "ok")
  fst <- product_point(f,c(0.5,0))
  expect_true(fst$estimable)
  expect_identical(fst$value_status, "ok")
  expect_lte(abs(fst$value / (largest/2) - 1), 1e-12)
  expect_identical(product_point(f,c(0,1))$value_reason, "response_scaling_loss")
})

test_that("dual coordinates preserve isolated effects and reject uncertified ones", {
  largest <- .Machine$double.xmax
  smallest <- 2^-1074
  E <- diag(4)
  X <- cbind(E[,1],E[,2],E[,1]+2e-7*E[,3])
  y <- c(0,smallest,0.75*largest,0)
  f <- product_fit(X, y)
  expect_identical(f$availability$gamma$reason[2], "solve_scaling_loss")
  for (units in c(-1, 1, 2^1022)) {
    p <- product_point(f, c(0,units,0))
    expect_identical(p$value_status, "ok")
    expect_identical(p$value, units*smallest)
  }

  # The tiny RHS is present but belongs to a non-isolated triangular block.
  X[,2] <- E[,1]+E[,2]
  f <- product_fit(X,y)
  expect_identical(f$availability$gamma$reason[2], "solve_scaling_loss")
  p <- product_point(f, c(0,1,0))
  expect_true(p$estimable)
  expect_identical(p$value_status, "precision_insufficient")
  expect_true(is.na(p$value))
})

test_that("structural validation rejects malformed objects before consuming fields", {
  f <- product_fit(diag(3)[,1:2], c(1,2,3))
  mutations <- list(
    function(x) {x$scales <- NULL; x},
    function(x) {x$n <- NULL; x},
    function(x) {x$rank <- 0.5; x},
    function(x) {x$rank <- 4L; x},
    function(x) {x$pivot <- c(1L,1L); x},
    function(x) {x$pivot <- list(1L,2L); x},
    function(x) {x$retained <- 2:1; x},
    function(x) {x$scales$l2[1] <- 0; x},
    function(x) {x$scales$max_abs[1] <- Inf; x},
    function(x) {x$triangular <- matrix(0,3,2); x},
    function(x) {x$scaled$gamma <- 7*x$scaled$gamma; x},
    function(x) {x$scaled$effects <- numeric(); x},
    function(x) {x$availability$gamma$status[1] <- "precision_insufficient"; x},
    function(x) {x$availability$gamma$status <- NULL; x},
    function(x) {x$gamma[1] <- NA_real_; x},
    function(x) {x$resolution$zero_response <- NULL; x},
    function(x) {list(status = "ok", p = x$p)}
  )
  for (change in mutations) {
    bad <- change(f)
    expect_identical(saRa:::.saraRegressionEstimability(bad, c(1,0))$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionEvaluate(bad, c(1,0))$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionCompare(f,bad)$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionCompare(bad,f)$code, "invalid_fit")
  }
  f$inference_basis$df_residual <- 4L
  expect_identical(saRa:::.saraRegressionCompare(f,f)$code, "invalid_fit")
  expect_identical(saRa:::.saraRegressionEvaluate(f,c(1,0))$status, "ok")
})
