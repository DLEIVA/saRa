# F1-C-R01: functional resolution with uncertain
# individual coefficients. Independent of F2.

r01_fit <- function(X, y) {

  fit <- .saraRegressionFit(
    X, y, seq_len(nrow(X))
  )

  stopifnot(
    identical(fit$status, "ok")
  )

  fit
}

r01_points <- function(fit, L) {

  r <- .saraRegressionEvaluate(fit, L)

  stopifnot(
    identical(r$status, "ok")
  )

  r$rows
}

r01_values <- function(rows) {

  vapply(rows, function(r) r$value, 0)
}

r01_status <- function(rows) {

  vapply(
    rows,
    function(r) r$value_status,
    ""
  )
}

r01_polynomial <- function(x, z) {

  cbind(
    1, x, z, x^2, x^3,
    x*z, x^2*z, x^3*z
  )
}

test_that("R01 tiny unresolved slope does not invalidate a large functional", {

  x <- -2:2
  tiny <- 2^-46

  f <- r01_fit(
    cbind(1, x),
    5 + tiny*x
  )

  expect_identical(
    f$resolution$beta_reference[2L],
    "precision_insufficient"
  )

  expect_true(is.na(
    f$beta_reference[2L]
  ))

  q <- r01_points(
    f,
    rbind(
      c(0,1),
      c(1,1),
      c(1,-1),
      c(0,0)
    )
  )

  expect_true(all(vapply(
    q, function(r) r$estimable, FALSE
  )))

  expect_identical(
    r01_status(q),
    c(
      "precision_insufficient",
      "ok", "ok", "ok"
    )
  )

  expect_true(is.na(q[[1L]]$value))

  expect_equal(
    r01_values(q)[2:3],
    c(5+tiny, 5-tiny),
    tolerance = 1e-12
  )

  expect_identical(
    q[[4L]]$value_resolution,
    "certified_zero"
  )

  expect_identical(q[[4L]]$value, 0)
})

test_that("R01 polynomial predictions resolve independently of coefficients", {

  x <- rep(
    seq(-2,2,length.out=9L), 2L
  )

  z <- rep(0:1, each=9L)

  X <- r01_polynomial(x,z)

  y <- 2+x+0.4*x^2+z+sin(x)

  f <- r01_fit(X,y)

  expect_equal(f$rank, 8L)

  uncertain <- which(
    f$resolution$beta_reference ==
      "precision_insufficient"
  )

  expect_length(uncertain, 3L)

  L <- r01_polynomial(
    c(-3,-1.3,0.4,2.5,3),
    c(1,0,1,1,1)
  )

  q <- r01_points(f,L)

  expect_true(all(
    r01_status(q) == "ok"
  ))

  reference <- as.double(
    L %*%
      stats::lm.fit(X,y)$coefficients
  )

  expect_equal(
    r01_values(q),
    reference,
    tolerance=1e-10
  )

  unit <- r01_points(
    f,
    diag(8L)[uncertain,,drop=FALSE]
  )

  expect_true(all(
    r01_status(unit) ==
      "precision_insufficient"
  ))

  expect_true(all(is.na(
    r01_values(unit)
  )))
})

test_that("R01 functional resolution is invariant under ordinary column scaling", {

  x <- rep(
    seq(-2,2,length.out=9L), 2L
  )

  z <- rep(0:1,each=9L)

  X <- r01_polynomial(x,z)

  y <- 2+x+0.4*x^2+z+sin(x)

  L <- r01_polynomial(
    c(-1.3,0.4,2.5),
    c(0,1,1)
  )

  reference <- as.double(
    L %*%
      stats::lm.fit(X,y)$coefficients
  )

  for (exponent in c(-100,0,100)) {

    scale <- 2^(exponent*c(
      0,1,-1,1,-1,1,-1,1
    ))

    f <- r01_fit(
      sweep(X,2L,scale,"*"),
      y
    )

    q <- r01_points(
      f,
      sweep(L,2L,scale,"*")
    )

    expect_equal(f$rank,8L)

    expect_true(all(
      r01_status(q) == "ok"
    ))

    expect_equal(
      r01_values(q),
      reference,
      tolerance=1e-10
    )
  }
})

test_that("R01 cancellation and amplified uncertainty remain protected", {

  x <- -2:2

  f <- r01_fit(
    cbind(1,x),
    5 + 2^-46*x
  )

  q <- r01_points(
    f,
    rbind(
      c(0,1),
      c(0,2^100),
      c(1,2^100),
      c(1,-5*2^46)
    )
  )

  expect_true(all(vapply(
    q,function(r) r$estimable,FALSE
  )))

  expect_true(all(
    r01_status(q) ==
      "precision_insufficient"
  ))

  expect_true(all(is.na(
    r01_values(q)
  )))
})

test_that("R01 overlapping supports retain the individual protection", {

  X <- cbind(
    c(1,1,1,0,0),
    c(0,1,-1,0,0)
  )

  for (large in c(2^60,2^400)) {

    f <- r01_fit(
      X,
      c(large,large,large,1,0)
    )

    q <- r01_points(
      f,
      rbind(
        c(1,0),
        c(0,1),
        c(1,1),
        c(0,0)
      )
    )

    expect_identical(
      r01_status(q),
      c(
        "ok",
        "precision_insufficient",
        "ok","ok"
      )
    )

    expect_equal(
      q[[3L]]$value/large,
      1,
      tolerance=1e-12
    )

    expect_true(is.na(q[[2L]]$value))

    expect_identical(
      q[[4L]]$value_resolution,
      "certified_zero"
    )
  }
})

test_that("R01 cannot recover a query with normalization loss", {

  X <- cbind(
    c(2^600,2^-600,0,0,0,0),
    c(1,1,0,0,0,0),
    c(0,0,1,1,0,0)
  )

  f <- r01_fit(
    X,
    c(0,2^500,3,7,0,0)
  )

  q <- r01_points(
    f,
    rbind(
      c(2^600,0,0),
      c(0,0,1),
      c(0,0,0)
    )
  )

  expect_identical(
    q[[1L]]$value_status,
    "precision_insufficient"
  )

  expect_true(is.na(q[[1L]]$value))

  expect_identical(q[[2L]]$value,5)

  expect_identical(
    q[[3L]]$value_resolution,
    "certified_zero"
  )
})

test_that("R01 missing positive error bounds prevent new recovery", {

  x <- -2:2

  f <- r01_fit(
    cbind(1,x),
    5+2^-46*x
  )

  geometry <- .saraRegressionEstimability(
    f,c(1,1)
  )

  coordinates <- geometry$rows[[1L]]$coordinates

  expect_true(
    geometry$rows[[1L]]$estimable
  )

  for (j in 1:2) {

    altered <- f

    altered$resolution$gamma_error$mantissa[j] <- 0

    q <- .saraOlsPoint(
      altered,coordinates
    )

    expect_identical(
      q$status,
      "precision_insufficient"
    )

    expect_true(is.na(q$value))
  }
})

test_that("R01 does not extend uncertain recovery to double boundaries", {

  x <- -2:2

  f <- r01_fit(
    cbind(1,x),
    5+2^-46*x
  )

  L <- rbind(
    2^-1070*c(1,1),
    2^1021*c(1,1)
  )

  q <- r01_points(f,L)

  expect_true(all(vapply(
    q,function(r) r$estimable,FALSE
  )))

  expect_true(all(
    r01_status(q) ==
      "precision_insufficient"
  ))

  expect_true(all(is.na(
    r01_values(q)
  )))
})
