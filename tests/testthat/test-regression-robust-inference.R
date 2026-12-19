# F3-B.2 R1-A: individual robust inference.

test_that("F3-B.2 individual HC inference matches references", {

  skip_if_not_installed("sandwich")

  set.seed(2026121823)

  n <- 64L

  x <- rnorm(n)
  z <- rnorm(n)

  X <- cbind(intercept = 1, x = x, z = z)

  y <- 1 + 2*x - z +
    (0.25 + abs(x))*rnorm(n)

  fit <- .saraRegressionFit(X, y, seq_len(n))

  frozen <- serialize(fit, NULL)

  reference <- lm(y ~ X - 1)

  df <- n - 3L

  beta <- unname(coef(reference))

  for (method in paste0("HC", 0:4)) {

    V <- sandwich::vcovHC(
      reference, type = method
    )

    for (a in list(
      c(0, 1, 0),
      c(0, 0, 1),
      c(0, 1, -0.5)
    )) {

      estimate <- sum(a * beta)

      variance <- drop(
        crossprod(a, V %*% a)
      )

      se <- sqrt(variance)

      for (null in c(0, 0.25)) {

        t_ref <- (estimate - null) / se

        p_ref <- 2 * pt(
          abs(t_ref), df,
          lower.tail = FALSE
        )

        for (level in c(0.90, 0.95, 0.99)) {

          ans <- .saraRegressionRobustContrast(
            fit, a,
            null = null,
            level = level,
            method = method
          )

          expect_identical(ans$status, "ok")
          expect_true(ans$estimable)
          expect_identical(ans$method, method)
          expect_equal(ans$df_residual, df)

          expect_true(ans$estimate$available)
          expect_true(ans$variance$available)
          expect_true(ans$standard_error$available)
          expect_true(ans$t$available)
          expect_true(ans$p$available)
          expect_true(ans$log_p$available)

          expect_equal(
            ans$estimate$value,
            estimate, tolerance = 1e-8
          )

          expect_equal(
            ans$variance$value,
            variance, tolerance = 1e-8
          )

          expect_equal(
            ans$standard_error$value,
            se, tolerance = 1e-8
          )

          expect_equal(
            ans$t$value,
            t_ref, tolerance = 1e-8
          )

          expect_equal(
            ans$p$value,
            p_ref, tolerance = 1e-7
          )

          expect_equal(
            ans$log_p$value,
            log(p_ref), tolerance = 1e-7
          )

          critical <- qt(
            (1 + level)/2, df
          )

          expect_true(
            ans$confidence_interval$lower$available
          )

          expect_true(
            ans$confidence_interval$upper$available
          )

          expect_equal(
            ans$confidence_interval$lower$value,
            estimate - critical*se,
            tolerance = 1e-7
          )

          expect_equal(
            ans$confidence_interval$upper$value,
            estimate + critical*se,
            tolerance = 1e-7
          )

          expect_identical(
            serialize(fit, NULL), frozen
          )

          expect_true(
            ans$resources$point_budget +
            ans$resources$robust_budget <=
            ans$resources$byte_budget
          )
        }
      }
    }
  }
})


test_that("F3-B.2 coefficient and contrast agree", {

  set.seed(123)

  X <- cbind(1, rnorm(40), rnorm(40))
  y <- rnorm(40)

  fit <- .saraRegressionFit(
    X, y, seq_len(nrow(X))
  )

  for (method in paste0("HC", 0:4)) {

    a <- .saraRegressionRobustCoefficient(
      fit, 2L, method = method
    )

    b <- .saraRegressionRobustContrast(
      fit, c(0, 1, 0), method = method
    )

    expect_identical(a$type, "coefficient")
    expect_identical(b$type, "contrast")

    for (name in c(
      "estimate", "difference", "variance",
      "standard_error", "t", "p", "log_p",
      "confidence_interval", "decision"
    ))
      expect_identical(a[[name]], b[[name]])
  }
})


test_that("F3-B.2 rejects invalid arguments", {

  X <- cbind(1, seq_len(10))
  y <- sin(seq_len(10))

  fit <- .saraRegressionFit(
    X, y, seq_len(10)
  )

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 0L
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 3L
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 2L, method = "HC5"
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 2L, level = 1
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 2L, null = Inf
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustContrast(
      fit, c(0, NA_real_)
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit, 2L, byte_budget = 1
    )$status, "ok"
  ))

  expect_false(identical(
    .saraRegressionRobustCoefficient(
      fit
    )$status, "ok"
  ))
})


test_that("F3-B.2 preserves estimability and aliases", {

  x <- seq_len(24) / 8

  X <- cbind(1, x, x)

  y <- sin(x) + x

  fit <- .saraRegressionFit(
    X, y, seq_len(24)
  )

  frozen <- serialize(fit, NULL)

  for (method in paste0("HC", 0:4)) {

    a <- .saraRegressionRobustCoefficient(
      fit, 2L, method = method
    )

    b <- .saraRegressionRobustContrast(
      fit, c(0, 1, 1), method = method
    )

    expect_false(isTRUE(a$estimable))
    expect_false(isTRUE(a$t$available))
    expect_false(isTRUE(a$p$available))

    expect_true(b$estimable)
    expect_true(b$estimate$available)
    expect_true(b$standard_error$available)
    expect_true(b$t$available)

    expect_identical(
      serialize(fit, NULL), frozen
    )
  }
})


test_that("F3-B.2 zero variance does not authorize inference", {

  X <- cbind(1, seq_len(16))

  y <- 2 + 3*X[,2]

  fit <- .saraRegressionFit(
    X, y, seq_len(16)
  )

  for (method in paste0("HC", 0:4)) {

    ans <- .saraRegressionRobustCoefficient(
      fit, 2L, method = method
    )

    expect_true(ans$estimate$available)
    expect_equal(ans$estimate$value, 3)

    expect_false(isTRUE(ans$t$available))
    expect_false(isTRUE(ans$p$available))

    zero <- .saraRegressionRobustContrast(
      fit, c(0, 0), method = method
    )

    expect_true(zero$estimate$available)
    expect_equal(zero$estimate$value, 0)

    expect_false(isTRUE(zero$t$available))
  }
})


test_that("F3-B.2 HC availability is method specific", {

  X <- cbind(
    1,
    c(1, rep(0, 19))
  )

  y <- sin(seq_len(20))

  fit <- .saraRegressionFit(
    X, y, seq_len(20)
  )

  frozen <- serialize(fit, NULL)

  for (method in paste0("HC", 2:4)) {

    ans <- .saraRegressionRobustCoefficient(
      fit, 2L, method = method
    )

    expect_true(ans$estimate$available)

    expect_false(isTRUE(ans$t$available))
    expect_false(isTRUE(ans$p$available))

    expect_identical(ans$method, method)

    expect_identical(
      serialize(fit, NULL), frozen
    )
  }
})


test_that("F3-B.2 robust Wald matches ordinary references", {

  skip_if_not_installed("sandwich")

  set.seed(2026121824)

  n <- 80L

  x <- rnorm(n)
  z <- rnorm(n)

  X <- cbind(1, x, z, x*z)

  y <- 1 + x - z + 0.5*x*z +
    (0.25 + abs(x))*rnorm(n)

  fit <- .saraRegressionFit(
    X, y, seq_len(n)
  )

  frozen <- serialize(fit, NULL)

  reference <- lm(y ~ X - 1)

  df <- n - ncol(X)

  for (method in paste0("HC", 0:4)) {

    V <- sandwich::vcovHC(
      reference, type = method
    )

    for (L in list(
      rbind(c(0,1,0,0), c(0,0,1,0)),
      rbind(c(0,1,1,0), c(0,0,1,1)),
      diag(4)[2:4, , drop=FALSE]
    )) {

      q <- nrow(L)

      for (null in list(
        numeric(q),
        seq_len(q)/10
      )) {

        d <- drop(L %*% coef(reference)) -
          null

        S <- L %*% V %*% t(L)

        W <- drop(crossprod(
          d, solve(S, d)
        ))

        F <- W/q

        p <- pf(
          F, q, df,
          lower.tail=FALSE
        )

        ans <- .saraRegressionRobustJoint(
          fit, L, null,
          method=method
        )

        expect_identical(ans$status, "ok")
        expect_identical(ans$method, method)

        expect_equal(ans$df_restriction, q)
        expect_equal(ans$df_residual, df)

        expect_true(ans$wald$available)
        expect_true(ans$f$available)
        expect_true(ans$p$available)
        expect_true(ans$log_p$available)

        expect_equal(
          ans$wald$value, W,
          tolerance=1e-7
        )

        expect_equal(
          ans$f$value, F,
          tolerance=1e-7
        )

        expect_equal(
          ans$p$value, p,
          tolerance=1e-7
        )

        expect_equal(
          ans$log_p$value, log(p),
          tolerance=1e-7
        )

        expect_identical(
          ans$geometry$method,
          "verified_cholesky"
        )

        expect_true(
          ans$geometry$relative_defect < 1
        )

        expect_identical(
          serialize(fit,NULL), frozen
        )
      }
    }
  }
})


test_that("F3-B.2 one restriction Wald equals t squared", {

  set.seed(83)

  X <- cbind(1, rnorm(50), rnorm(50))

  y <- X[,2] + rnorm(50)

  fit <- .saraRegressionFit(
    X, y, seq_len(50)
  )

  a <- c(0,1,-0.5)

  for (method in paste0("HC",0:4)) {

    single <- .saraRegressionRobustContrast(
      fit, a, null=0.25,
      method=method
    )

    joint <- .saraRegressionRobustJoint(
      fit, matrix(a,1), null=0.25,
      method=method
    )

    expect_identical(joint$status,"ok")

    expect_equal(
      joint$wald$value,
      single$t$value^2,
      tolerance=1e-7
    )

    expect_equal(
      joint$f$value,
      single$t$value^2,
      tolerance=1e-7
    )

    expect_equal(
      joint$p$value,
      single$p$value,
      tolerance=1e-7
    )
  }
})


test_that("F3-B.2 exact redundancy and incompatible null", {

  set.seed(84)

  X <- cbind(1, rnorm(50), rnorm(50))

  y <- rnorm(50)

  fit <- .saraRegressionFit(
    X, y, seq_len(50)
  )

  L <- rbind(
    c(0,1,0),
    c(0,0,1)
  )

  expanded <- rbind(
    L, 2*L[1,], L[1,]+L[2,]
  )

  for (method in paste0("HC",0:4)) {

    a <- .saraRegressionRobustJoint(
      fit,L,c(0.25,0.5),
      method=method
    )

    b <- .saraRegressionRobustJoint(
      fit,expanded,c(0.25,0.5,0.5,0.75),
      method=method
    )

    expect_identical(a$status,"ok")
    expect_identical(b$status,"ok")

    expect_equal(b$df_restriction,2)
    expect_length(b$redundant,2)

    expect_equal(
      a$wald$value,b$wald$value,
      tolerance=1e-7
    )

    bad <- .saraRegressionRobustJoint(
      fit,expanded,c(0.25,0.5,0.5,1),
      method=method
    )

    expect_identical(
      bad$status,"incompatible"
    )

    expect_false(isTRUE(bad$wald$available))
    expect_false(isTRUE(bad$p$available))
  }
})


test_that("F3-B.2 joint scaling and permutation invariance", {

  set.seed(85)

  X <- cbind(1,rnorm(64),rnorm(64))

  y <- X[,2] - X[,3] + rnorm(64)

  fit <- .saraRegressionFit(
    X,y,seq_len(64)
  )

  L <- rbind(
    c(0,1,0),
    c(0,0,1)
  )

  null <- c(0.125,-0.25)

  for (method in paste0("HC",0:4)) {

    a <- .saraRegressionRobustJoint(
      fit,L,null,method=method
    )

    for (power in c(20,100,300)) {

      scale <- c(2^power,2^-power)

      b <- .saraRegressionRobustJoint(
        fit,(L*scale)[2:1,],
        (null*scale)[2:1],
        method=method
      )

      expect_identical(b$status,"ok")

      expect_true(b$wald$available)

      expect_equal(
        b$wald$value,a$wald$value,
        tolerance=1e-7
      )

      expect_equal(
        b$p$value,a$p$value,
        tolerance=1e-7
      )
    }
  }
})


test_that("F3-B.2 joint inference rejects zero variance", {

  X <- cbind(1,seq_len(16))

  y <- 2 + 3*X[,2]

  fit <- .saraRegressionFit(
    X,y,seq_len(16)
  )

  for (method in paste0("HC",0:4)) {

    ans <- .saraRegressionRobustJoint(
      fit,diag(2),method=method
    )

    expect_false(isTRUE(ans$wald$available))
    expect_false(isTRUE(ans$f$available))
    expect_false(isTRUE(ans$p$available))

    expect_equal(ans$df_restriction,2)
  }
})


test_that("F3-B.2 joint inference preserves D63 admission", {

  x <- seq_len(24)/8

  X <- cbind(1,x,x)

  y <- sin(x)+x

  fit <- .saraRegressionFit(
    X,y,seq_len(24)
  )

  for (method in paste0("HC",0:4)) {

    bad <- .saraRegressionRobustJoint(
      fit,rbind(c(1,0,0),c(0,1,0)),
      method=method
    )

    expect_identical(
      bad$status,"not_estimable"
    )

    expect_false(isTRUE(bad$wald$available))

    good <- .saraRegressionRobustJoint(
      fit,rbind(c(1,0,0),c(0,1,1)),
      method=method
    )

    expect_identical(good$status,"ok")

    expect_true(good$wald$available)
    expect_equal(good$df_restriction,2)
  }
})


test_that("F3-B.2 joint invalid and empty restrictions", {

  X <- cbind(1,seq_len(20))

  y <- sin(seq_len(20))

  fit <- .saraRegressionFit(
    X,y,seq_len(20)
  )

  zero <- .saraRegressionRobustJoint(
    fit,matrix(0,1,2)
  )

  expect_identical(
    zero$code,"no_independent_restrictions"
  )

  expect_false(isTRUE(zero$p$available))

  bad <- .saraRegressionRobustJoint(
    fit,matrix(0,1,2),null=1
  )

  expect_identical(
    bad$status,"incompatible"
  )

  expect_false(isTRUE(bad$p$available))

  expect_false(identical(
    .saraRegressionRobustJoint(
      fit,matrix(NA_real_,1,2)
    )$status,"ok"
  ))

  expect_false(identical(
    .saraRegressionRobustJoint(
      fit,diag(2),byte_budget=1
    )$status,"ok"
  ))
})


test_that("F3-B.2 robust blocks match independent Wald", {

  skip_if_not_installed("sandwich")

  set.seed(2026121826)

  n <- 72L

  x <- rnorm(n)
  z <- rnorm(n)

  g <- factor(rep(letters[1:3], length.out=n))

  designs <- list(
    numeric = cbind(1,x,z),
    factor = model.matrix(~x+g),
    interaction = model.matrix(~x*g+z),
    polynomial = cbind(1,x,poly(z,3)),
    spline = cbind(
      1,x,splines::ns(z,df=4)
    )
  )

  removed <- list(
    numeric = 3L,
    factor = 3:4,
    interaction = 6:7,
    polynomial = 3:5,
    spline = 3:6
  )

  for (name in names(designs)) {

    X <- designs[[name]]

    remove <- removed[[name]]

    keep <- setdiff(
      seq_len(ncol(X)), remove
    )

    y <- drop(
      X %*% seq_len(ncol(X))/ncol(X)
    ) + (0.25+abs(x))*rnorm(n)

    full <- .saraRegressionFit(
      X,y,seq_len(n)
    )

    reduced <- .saraRegressionFit(
      X[,keep,drop=FALSE],
      y,seq_len(n)
    )

    frozen_full <- serialize(full,NULL)
    frozen_reduced <- serialize(reduced,NULL)

    reference <- lm(y~X-1)

    q <- length(remove)

    df <- n-ncol(X)

    for (method in paste0("HC",0:4)) {

      V <- sandwich::vcovHC(
        reference,type=method
      )

      d <- coef(reference)[remove]

      S <- V[remove,remove,drop=FALSE]

      W <- drop(crossprod(
        d,solve(S,d)
      ))

      ans <- .saraRegressionRobustHierarchical(
        reduced,full,
        intercept=TRUE,
        method=method
      )

      expect_identical(ans$status,"ok")

      expect_identical(
        ans$restrictions$certificate,
        "exact_original_column_subset"
      )

      expect_equal(
        ans$restrictions$removed_positions,
        remove
      )

      expect_equal(
        ans$robust$df_restriction,q
      )

      expect_equal(
        ans$robust$df_residual,df
      )

      expect_true(ans$robust$wald$available)
      expect_true(ans$robust$f$available)
      expect_true(ans$robust$p$available)

      expect_equal(
        ans$robust$wald$value,W,
        tolerance=1e-7
      )

      expect_equal(
        ans$robust$f$value,W/q,
        tolerance=1e-7
      )

      expect_equal(
        ans$robust$p$value,
        pf(W/q,q,df,lower.tail=FALSE),
        tolerance=1e-7
      )

      expect_identical(
        serialize(full,NULL),
        frozen_full
      )

      expect_identical(
        serialize(reduced,NULL),
        frozen_reduced
      )

      expect_true(
        ans$resources$block_workspace +
        ans$resources$classical_budget +
        ans$resources$robust_budget <=
        ans$resources$byte_budget
      )
    }
  }
})


test_that("F3-B.2 block identities ignore column order and names", {

  set.seed(126)

  X <- cbind(
    a=1,b=rnorm(50),
    c=rnorm(50),d=rnorm(50)
  )

  y <- rnorm(50)

  full <- .saraRegressionFit(
    X,y,seq_len(50)
  )

  R <- X[,c(3,1),drop=FALSE]

  colnames(R) <- c("renamed","constant")

  reduced <- .saraRegressionFit(
    R,y,seq_len(50)
  )

  for (method in paste0("HC",0:4)) {

    ans <- .saraRegressionRobustHierarchical(
      reduced,full,TRUE,
      method=method
    )

    direct <- .saraRegressionRobustJoint(
      full,diag(4)[c(2,4),],
      method=method
    )

    expect_identical(ans$status,"ok")

    expect_equal(
      ans$restrictions$retained_positions,
      c(3,1)
    )

    expect_equal(
      ans$restrictions$removed_positions,
      c(2,4)
    )

    expect_equal(
      ans$robust$wald$value,
      direct$wald$value,
      tolerance=1e-8
    )
  }
})


test_that("F3-B.2 robust blocks preserve classical measures", {

  set.seed(127)

  X <- cbind(1,rnorm(60),rnorm(60))

  y <- rnorm(60)

  full <- .saraRegressionFit(
    X,y,seq_len(60)
  )

  reduced <- .saraRegressionFit(
    X[,1:2],y,seq_len(60)
  )

  classical <- .saraRegressionHierarchical(
    reduced,full,TRUE
  )

  for (method in paste0("HC",0:4)) {

    ans <- .saraRegressionRobustHierarchical(
      reduced,full,TRUE,
      method=method
    )

    expect_identical(ans$status,"ok")

    expect_identical(
      ans$classical$measures,
      classical$measures
    )

    expect_identical(
      ans$classical$decision,
      classical$decision
    )

    expect_identical(
      ans$robust$method,method
    )
  }
})


test_that("F3-B.2 block equivalence fails safely", {

  set.seed(128)

  X <- cbind(1,rnorm(48),rnorm(48))

  y <- rnorm(48)

  full <- .saraRegressionFit(
    X,y,seq_len(48)
  )

  transformed <- .saraRegressionFit(
    cbind(1,2*X[,2]),
    y,seq_len(48)
  )

  a <- .saraRegressionRobustHierarchical(
    transformed,full,TRUE
  )

  expect_identical(a$status,"ok")

  expect_identical(a$code,"ok")

  expect_true(isTRUE(
    a$robust$wald$available
  ))

  expect_identical(
    a$restrictions$certificate,
    "exact_fraction_free_annihilator"
  )

  expect_true(
    a$restrictions$proportional_recovered_rows>0
  )

  analytical <- matrix(c(0,0,1),1L)

  equivalent <- .saraInferenceRestrictions(
    rbind(a$restrictions$L,analytical),
    c(0,0)
  )

  expect_identical(equivalent$status,"ok")

  expect_length(equivalent$independent,1L)

  direct <- .saraRegressionRobustJoint(
    full,analytical,method="HC3"
  )

  expect_equal(
    a$robust$wald$value,
    direct$wald$value,
    tolerance=1e-8
  )

  expect_equal(
    a$robust$f$value,
    direct$f$value,
    tolerance=1e-8
  )

  expect_equal(
    a$robust$p$value,
    direct$p$value,
    tolerance=1e-8
  )

  expect_equal(
    a$robust$log_p$value,
    direct$log_p$value,
    tolerance=1e-8
  )

  expect_identical(
    a$robust$decision,
    direct$decision
  )

  same <- .saraRegressionRobustHierarchical(
    full,full,TRUE
  )

  expect_false(isTRUE(
    same$robust$wald$available
  ))

  different_y <- .saraRegressionFit(
    X[,1:2],y+1,seq_len(48)
  )

  b <- .saraRegressionRobustHierarchical(
    different_y,full,TRUE
  )

  expect_false(isTRUE(
    b$robust$wald$available
  ))

  different_rows <- .saraRegressionFit(
    X[,1:2],y,seq_len(48)+1L
  )

  c <- .saraRegressionRobustHierarchical(
    different_rows,full,TRUE
  )

  expect_false(isTRUE(
    c$robust$wald$available
  ))

  alias <- .saraRegressionFit(
    cbind(X,X[,2]),y,seq_len(48)
  )

  reduced <- .saraRegressionFit(
    X[,1:2],y,seq_len(48)
  )

  d <- .saraRegressionRobustHierarchical(
    reduced,alias,TRUE
  )

  expect_identical(d$status,"ok")

  expect_identical(d$code,"ok")

  expect_true(isTRUE(
    d$robust$wald$available
  ))

  expect_identical(
    d$restrictions$certificate,
    "exact_fraction_free_annihilator"
  )

  analytical_alias <- matrix(
    c(0,0,1,0),1L
  )

  combined_alias <- rbind(
    d$restrictions$L,
    analytical_alias
  )

  exact_alias <- .saraInferenceRestrictions(
    combined_alias,
    numeric(nrow(combined_alias))
  )

  expect_identical(exact_alias$status,"ok")

  expect_length(exact_alias$independent,1L)

  for (method in paste0("HC",0:4)) {

    aliased <- .saraRegressionRobustHierarchical(
      reduced,alias,TRUE,
      method=method
    )

    ordinary <- .saraRegressionRobustHierarchical(
      reduced,full,TRUE,
      method=method
    )

    direct_alias <- .saraRegressionRobustJoint(
      alias,analytical_alias,
      method=method
    )

    expect_identical(aliased$status,"ok")

    expect_identical(ordinary$status,"ok")

    expect_identical(direct_alias$status,"ok")

    expect_identical(
      aliased$robust$decision,
      ordinary$robust$decision
    )

    expect_identical(
      aliased$robust$decision,
      direct_alias$decision
    )

    for (field in c(
      "wald","f","p","log_p"
    )) {

      expect_true(isTRUE(
        aliased$robust[[field]]$available
      ))

      expect_true(isTRUE(
        ordinary$robust[[field]]$available
      ))

      expect_true(isTRUE(
        direct_alias[[field]]$available
      ))

      expect_equal(
        aliased$robust[[field]]$value,
        ordinary$robust[[field]]$value,
        tolerance=1e-8
      )

      expect_equal(
        aliased$robust[[field]]$value,
        direct_alias[[field]]$value,
        tolerance=1e-8
      )
    }
  }

  small <- .saraRegressionRobustHierarchical(
    reduced,full,TRUE,
    byte_budget=1
  )

  expect_identical(
    small$status,"resource_limit"
  )
})

# F3-B.2: joint posterior recovery regression.
# Frozen deterministic design sequence.
# No production dependency is introduced.

.saraTestJointRecoveryDesigns <- function() {

  set.seed(2026121826)

  n <- 72L

  x <- rnorm(n)
  z <- rnorm(n)

  g <- factor(
    rep(letters[1:3],length.out=n)
  )

  designs <- list(
    numeric=cbind(1,x,z),
    factor=model.matrix(~x+g),
    interaction=model.matrix(~x*g+z),
    polynomial=cbind(1,x,poly(z,3)),
    spline=cbind(1,x,splines::ns(z,df=4))
  )

  removed <- list(
    numeric=3L,
    factor=3:4,
    interaction=6:7,
    polynomial=3:5,
    spline=3:6
  )

  result <- list()

  for (name in names(designs)) {

    X <- designs[[name]]

    y <- drop(
      X%*%seq_len(ncol(X))/ncol(X)
    )+(0.25+abs(x))*rnorm(n)

    if (!name %in% c("polynomial","spline"))
      next

    fit <- .saraRegressionFit(
      X,y,seq_len(n)
    )

    L <- diag(ncol(X))[
      removed[[name]],,
      drop=FALSE
    ]

    result[[name]] <- list(
      X=X,y=y,fit=fit,L=L,
      removed=removed[[name]]
    )
  }

  result
}


test_that(
  "F3-B.2 joint posterior recovery preserves certified inference",
  {

    designs <- .saraTestJointRecoveryDesigns()

    restore <- function(x)
      x$mantissa*2^x$exponent

    for (name in names(designs)) {

      d <- designs[[name]]

      methods <- if (name=="polynomial")
        "HC4" else paste0("HC",0:4)

      for (method in methods) {

        frozen <- serialize(d$fit,NULL)

        ans <- .saraRegressionRobustJoint(
          d$fit,d$L,
          method=method
        )

        expect_identical(ans$status,"ok")

        # QA-R02/QA-R05: preserve the required route.
        posterior_expected <- name == "spline" && method == "HC0"
        expected_recovery <- if (posterior_expected) {
          "verified_posterior_gram"
        } else {
          "ordinary"
        }
        expect_identical(
          ans$joint_recovery, expected_recovery
        )

        expect_identical(
          ans$geometry$method,
          "verified_cholesky"
        )

        expect_identical(
          ans$posterior_resources$status,
          "planned"
        )

        expect_true(is.finite(ans$geometry$relative_defect))
        expect_true(ans$geometry$relative_defect >= 0)
        expect_true(ans$geometry$relative_defect < 1)
        if (posterior_expected) {
          expect_true(ans$geometry$relative_defect < 1e-8)
        }

        q <- nrow(d$L)

        expect_equal(
          ans$posterior_resources$attempts,
          q*(q+1)/2
        )

        expect_identical(
          serialize(d$fit,NULL),
          frozen
        )

        # Compare with the original QR enclosure,
        # without invoking posterior recovery.

        ctx <- .saraRobustInferenceContext(
          d$fit,method,128*1024^2,
          restrictions=q
        )

        ctx$robust$resources$posterior <- list(
          status="disabled",
          reason="test_ordinary_only",
          attempts=0
        )

        differences <- lapply(
          seq_len(q),
          function(i)
            .saraInferencePoint(
              ctx$point,d$L[i,],0
            )$difference
        )

        ordinary <- .saraRobustJointGeometry(
          ctx$robust,d$L,differences
        )

        expect_false(is.null(ordinary$energy))

        expect_true(
          restore(ans$wald$bounds$lower) >=
            restore(ordinary$energy$lower)
        )

        expect_true(
          restore(ans$wald$bounds$upper) <=
            restore(ordinary$energy$upper)
        )

        if (posterior_expected) {
          expect_true(
            ans$geometry$relative_defect <
              ordinary$geometry$relative_defect
          )
        } else {
          expect_identical(
            ans$geometry$relative_defect,
            ordinary$geometry$relative_defect
          )
        }

        for (field in c(
          "wald","f","p","log_p"
        )) {

          expect_true(ans[[field]]$available)

          expect_true(is.finite(ans[[field]]$value))

          # Explicit contractual certification.
          a <- ans[[field]]
          lo <- restore(a$bounds$lower)
          hi <- restore(a$bounds$upper)
          ce <- restore(a$bounds$center)
          expect_true(all(is.finite(c(lo, ce, hi))))
          expect_true(lo <= ce && ce <= hi)
          expect_true(ce != 0)
          radius <- max(abs(lo-ce), abs(hi-ce))/abs(ce)
          expect_true(radius + 8*.Machine$double.eps <= 1e-5)
        }

        # Independent reference, when installed.

        if (requireNamespace(
          "sandwich",quietly=TRUE
        )) {

          X <- d$X
          y <- d$y

          reference <- lm(y~X-1)

          V <- sandwich::vcovHC(
            reference,type=method
          )

          beta <- coef(reference)[d$removed]

          S <- V[
            d$removed,d$removed,
            drop=FALSE
          ]

          W <- drop(crossprod(
            beta,solve(S,beta)
          ))

          F <- W/q

          df <- nrow(X)-ncol(X)

          refs <- c(
            wald=W,
            f=F,
            p=pf(
              F,q,df,lower.tail=FALSE
            ),
            log_p=pf(
              F,q,df,
              lower.tail=FALSE,
              log.p=TRUE
            )
          )

          for (field in names(refs)) {

            a <- ans[[field]]

            ref <- unname(refs[field])

            lo <- restore(a$bounds$lower)

            hi <- restore(a$bounds$upper)

            slack <- 256*.Machine$double.eps*
              max(abs(ref),abs(lo),abs(hi))

            expect_true(
              ref>=lo-slack &&
                ref<=hi+slack
            )

            expect_true(
              abs(a$value-ref) <=
                1e-5*max(
                  abs(ref),
                  .Machine$double.xmin
                )
            )
          }
        }
      }
    }
  }
)


test_that(
  "F3-B.2 joint posterior reservation obeys exact budget boundaries",
  {

    d <- .saraTestJointRecoveryDesigns()$spline

    for (method in paste0("HC",0:4)) {

      ctx <- .saraRegressionRobustCovariance(
        d$fit,method=method
      )

      frozen <- serialize(ctx,NULL)

      for (q in 1:4) {

        plan <- .saraRobustJointReservation(
          ctx,q
        )

        expect_identical(
          plan$status,"planned"
        )

        expect_equal(
          plan$attempts,q*(q+1)/2
        )

        expect_equal(
          plan$estimated_total,
          ctx$resources$estimated_bytes+
            plan$allowance
        )

        boundary <- ctx

        boundary$resources$byte_budget <-
          plan$estimated_total

        admitted <- .saraRobustJointReservation(
          boundary,q
        )

        expect_identical(
          admitted$status,"planned"
        )

        expect_equal(
          admitted$estimated_total,
          boundary$resources$byte_budget
        )

        boundary$resources$byte_budget <-
          plan$estimated_total-1

        denied <- .saraRobustJointReservation(
          boundary,q
        )

        expect_identical(
          denied$status,"disabled"
        )

        expect_identical(
          denied$reason,
          "posterior_budget_exceeded"
        )

        expect_equal(denied$allowance,0)

        expect_equal(
          denied$estimated_total,
          ctx$resources$estimated_bytes
        )
      }

      expect_identical(
        serialize(ctx,NULL),frozen
      )
    }
  }
)


test_that(
  "F3-B.2 denied joint recovery preserves ordinary QR inference",
  {

    d <- .saraTestJointRecoveryDesigns()$spline

    for (method in paste0("HC",0:4)) {

      q <- nrow(d$L)

      budget <- 32*1024^2

      ctx <- .saraRobustInferenceContext(
        d$fit,method,budget,
        restrictions=q
      )

      expect_identical(ctx$status,"ok")

      expect_identical(
        ctx$robust$status,"ok"
      )

      plan <- .saraRobustJointReservation(
        ctx$robust,q
      )

      expect_identical(
        plan$status,"disabled"
      )

      ctx$robust$resources$posterior <- list(
        status="disabled",
        reason="test_ordinary_only",
        attempts=0
      )

      differences <- lapply(
        seq_len(q),
        function(i)
          .saraInferencePoint(
            ctx$point,d$L[i,],0
          )$difference
      )

      ordinary <- .saraRobustJointGeometry(
        ctx$robust,d$L,differences
      )

      frozen <- serialize(d$fit,NULL)

      ans <- .saraRegressionRobustJoint(
        d$fit,d$L,
        method=method,
        byte_budget=budget
      )

      expect_identical(ans$status,"ok")

      expect_identical(
        ans$joint_recovery,"ordinary"
      )

      expect_identical(
        ans$posterior_resources$status,
        "disabled"
      )

      expect_identical(
        ans$wald$bounds,
        ordinary$energy
      )

      expect_true(ans$wald$available)

      expect_true(ans$f$available)

      expect_identical(
        serialize(d$fit,NULL),frozen
      )
    }
  }
)
