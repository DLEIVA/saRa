# R02: dual evaluation of estimable functionals.
# Regression fixture derived from F2-E T19-C0.
# Input design and response are frozen.
# Reference predictions are recomputed by group.

.saraR02TestFixture <- function() {
  fixture <-
  list(X = structure(c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
  1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
  1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1,
  1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1,
  1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0.00024878522837706537, 0.001990281827016523,
  0.0067172011661807644, 0.015922254616132159, 0.031098153547133141,
  0.053737609329446073, 0.085333333333333275, 0.12737803692905728,
  0.18134888241010688, 0.24684159378036932, 0.31979786200194366,
  0.39573955296404284, 0.47018853255587961, 0.53866666666666663,
  0.59669582118561704, 0.63979786200194366, 0.66349465500485905,
  0.66349465500485916, 0.63979786200194377, 0.59669582118561726,
  0.53866666666666674, 0.47018853255587961, 0.39573955296404284,
  0.31979786200194366, 0.24684159378036929, 0.18134888241010688,
  0.12737803692905747, 0.085333333333333428, 0.053737609329446115,
  0.031098153547133169, 0.015922254616132184, 0.0067172011661807644,
  0.001990281827016523, 0.00024878522837706537, 0, 0, -0.028850560168411837,
  -0.056944177517428328, -0.083523909227654153, -0.10783281247969392,
  -0.12911394445415242, -0.14661036233163419, -0.15956512329274392,
  -0.16722128451808632, -0.16882322159430502, -0.16377483723875724,
  -0.1517898595879548, -0.13261761374146133, -0.10600742479884054,
  -0.071708617859656071, -0.029470518023471504, 0.020957549610149576,
  0.079826259941643413, 0.14729787713476308, 0.22150121840954873,
  0.29853165404232707, 0.37439614357274159, 0.44510164654043566,
  0.50665512248505296, 0.55506353094623706, 0.58633383146363127,
  0.59647298357687928, 0.58197862001943645, 0.54361904761904778,
  0.48436151603498556, 0.40719144800777474, 0.31509426627793991,
  0.21105539358600595, 0.098060252672497655, -0.020905733722060209,
  -0.14285714285714288, 0, 0.086551680505235512, 0.17083253255228498,
  0.25057172768296249, 0.3234984374390818, 0.3873418333624572,
  0.43983108699490259, 0.47869536987823175, 0.50166385355425902,
  0.50648132659049527, 0.49278223766379359, 0.46387103648981187,
  0.42347383247802828, 0.37531673503792107, 0.32312585357896817,
  0.27062729751064768, 0.22154717624243758, 0.17961159918381625,
  0.1484387301117456, 0.12916398325531855, 0.12044002329575923,
  0.1208115692817754, 0.12882334026207504, 0.14302005528536604,
  0.16194643340035636, 0.18414719365575391, 0.20816705510026651,
  0.23265306122448975, 0.25714285714285712, 0.28163265306122437,
  0.30612244897959179, 0.33061224489795915, 0.35510204081632651,
  0.37959183673469393, 0.40408163265306118, 0.4285714285714286,
  0, -0.057701120336823675, -0.11388835503485666, -0.16704781845530831,
  -0.21566562495938785, -0.25822788890830484, -0.29322072466326837,
  -0.31913024658548783, -0.33444256903617264, -0.33765421772699683,
  -0.32852149177586237, -0.3092473576598746, -0.28231588831868554,
  -0.25021115669194738, -0.21541723571931212, -0.1804181983404318,
  -0.1476981174949584, -0.11974106612254416, -0.098928055254283276,
  -0.085269672024439788, -0.076406079670447838, -0.069874379521183597,
  -0.063211672905523292, -0.053955061152343137, -0.039641645590519373,
  -0.017808527548928196, 0.01400719164355421, 0.05799028182701637,
  0.11390476190476174, 0.18026822157434391, 0.2555879494655004,
  0.33837123420796877, 0.4271253644314868, 0.52035762876579195,
  0.61657531584062197, 0.71428571428571419, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0.39573955296404284, 0.47018853255587961, 0.53866666666666663,
  0.59669582118561704, 0.63979786200194366, 0.66349465500485905,
  0.66349465500485916, 0.63979786200194377, 0.59669582118561726,
  0.53866666666666674, 0.47018853255587961, 0.39573955296404284,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, -0, -0, -0, -0, -0, -0,
  -0, -0, -0, -0, -0, -0.13261761374146133, -0.10600742479884054,
  -0.071708617859656071, -0.029470518023471504, 0.020957549610149576,
  0.079826259941643413, 0.14729787713476308, 0.22150121840954873,
  0.29853165404232707, 0.37439614357274159, 0.44510164654043566,
  0.50665512248505296, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, -0, -0, 0,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.42347383247802828, 0.37531673503792107,
  0.32312585357896817, 0.27062729751064768, 0.22154717624243758,
  0.17961159918381625, 0.1484387301117456, 0.12916398325531855,
  0.12044002329575923, 0.1208115692817754, 0.12882334026207504,
  0.14302005528536604, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, -0,
  -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0.28231588831868554,
  -0.25021115669194738, -0.21541723571931212, -0.1804181983404318,
  -0.1476981174949584, -0.11974106612254416, -0.098928055254283276,
  -0.085269672024439788, -0.076406079670447838, -0.069874379521183597,
  -0.063211672905523292, -0.053955061152343137, -0, -0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.31979786200194366, 0.24684159378036929,
  0.18134888241010688, 0.12737803692905747, 0.085333333333333428,
  0.053737609329446115, 0.031098153547133169, 0.015922254616132184,
  0.0067172011661807644, 0.001990281827016523, 0.00024878522837706537,
  0, 0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0,
  -0, 0, 0, 0, 0, 0, 0, 0, 0, 0.55506353094623706, 0.58633383146363127,
  0.59647298357687928, 0.58197862001943645, 0.54361904761904778,
  0.48436151603498556, 0.40719144800777474, 0.31509426627793991,
  0.21105539358600595, 0.098060252672497655, -0.020905733722060209,
  -0.14285714285714288, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.16194643340035636, 0.18414719365575391,
  0.20816705510026651, 0.23265306122448975, 0.25714285714285712,
  0.28163265306122437, 0.30612244897959179, 0.33061224489795915,
  0.35510204081632651, 0.37959183673469393, 0.40408163265306118,
  0.4285714285714286, 0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0,
  -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0, -0.039641645590519373,
  -0.017808527548928196, 0.01400719164355421, 0.05799028182701637,
  0.11390476190476174, 0.18026822157434391, 0.2555879494655004,
  0.33837123420796877, 0.4271253644314868, 0.52035762876579195,
  0.61657531584062197, 0.71428571428571419), dim = c(36L, 15L), dimnames = list(
      NULL, c("intercept", "c2", "c3", "c4", "c5", "c6", "c7",
      "c8", "c9", "c10", "c11", "c12", "c13", "c14", "c15"))),
      y = c(-0.24755870455763107, -0.55578220052372385, -1.1148068547248968,
      -0.2127550343066642, -0.60196299668465603, -0.72668179231682051,
      0.72566740818706521, 0.49680747398701425, -0.004935882998901811,
      0.87965080959033182, 0.41428865232050316, 0.22474241031415521,
      2.3831929681908495, 2.2257536352798897, 1.795086352047135,
      2.6850575764290516, 2.1544378952932761, 1.8889895402542112,
      3.3306774486131712, 3.2310264323611455, 2.8795681201322449,
      3.7973446072128785, 3.2175624501760205, 2.8711836342551562,
      3.5745801892563822, 3.5144818208581663, 3.2440556356642083,
      4.2098431650637886, 3.6009098347361097, 3.1750190842007124,
      4.5216458492602225, 4.4797137186582212, 4.2856878437464658,
      5.3158676629788637, 4.7001166277225828, 4.2024663439670649
      ), ids = 101:136, group = structure(c(1L, 1L, 1L, 1L, 1L,
      1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L,
      2L, 2L, 2L, 2L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L,
      3L), levels = c("A", "B", "C"), class = "factor"))

  fixture
}

test_that("R02 preserves the original OLS fit", {

  f <- .saraR02TestFixture()

  old <- .saraRegressionFit(
    f$X,f$y,f$ids
  )

  new <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=32*1024^2
  )

  expect_identical(old$status,"ok")
  expect_equal(old$rank,13L)
  expect_null(old$r02_bound)
  expect_false(is.null(new$r02_bound))

  stripped <- new
  stripped$r02_bound <- NULL

  expect_identical(stripped,old)

})

test_that("R02 recovers estimable observed spline-factor profiles", {

  f <- .saraR02TestFixture()

  old <- .saraRegressionFit(
    f$X,f$y,f$ids
  )

  new <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=32*1024^2
  )

  a <- .saraRegressionEvaluate(old,f$X)
  b <- .saraRegressionEvaluate(new,f$X)

  expect_identical(a$status,"ok")
  expect_identical(b$status,"ok")

  expect_length(a$rows,36L)
  expect_length(b$rows,36L)

  expect_true(all(vapply(
    a$rows,function(r) r$estimable,FALSE
  )))

  expect_true(all(vapply(
    a$rows,function(r) {
      r$value_status=="precision_insufficient"
    },FALSE
  )))

  expect_true(all(vapply(
    b$rows,function(r) {
      r$value_status=="ok"
    },FALSE
  )))

  expected <- numeric(length(f$y))

  for (g in unique(f$group)) {

    j <- which(f$group==g)

    expected[j] <- stats::lm.fit(
      f$X[j,,drop=FALSE],
      f$y[j]
    )$fitted.values
  }

  actual <- vapply(
    b$rows,function(r) r$value,NA_real_
  )

  expect_true(
    max(abs(actual-expected))<1e-9
  )

  fields <- c(
    "estimable","status",
    "distance","margin","coordinates"
  )

  for (i in seq_along(a$rows)) {

    expect_identical(
      a$rows[[i]][fields],
      b$rows[[i]][fields]
    )

    single <- .saraRegressionEvaluate(
      new,f$X[i,,drop=FALSE]
    )

    expect_identical(
      single$rows[[1L]],b$rows[[i]]
    )
  }

})

test_that("R02 never promotes nonestimable queries", {

  f <- .saraR02TestFixture()

  old <- .saraRegressionFit(
    f$X,f$y,f$ids
  )

  new <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=32*1024^2
  )

  L <- diag(ncol(f$X))
  colnames(L) <- colnames(f$X)

  a <- .saraRegressionEvaluate(old,L)
  b <- .saraRegressionEvaluate(new,L)

  nonestimable <- which(!vapply(
    a$rows,function(r) r$estimable,FALSE
  ))

  expect_true(length(nonestimable)>0)

  for (i in nonestimable) {

    expect_identical(
      b$rows[[i]],a$rows[[i]]
    )
  }

})

test_that("R02 rejects modified serialized contexts", {

  f <- .saraR02TestFixture()

  old <- .saraRegressionFit(
    f$X,f$y,f$ids
  )

  new <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=32*1024^2
  )

  baseline <- .saraRegressionEvaluate(
    old,f$X
  )

  mutations <- list(

    discarded_column=function(x) {

      j <- new$discarded[1L]
      x$Z[1,j] <- x$Z[1,j]+0.1
      x
    },

    qr_basis=function(x) {

      x$Q[1,1] <- x$Q[1,1]+0.1
      x
    },

    coefficient_bound=function(x) {

      x$gamma_bound <- x$gamma_bound/1000
      x
    },

    normalization_error=function(x) {

      x$Z_error[,] <- 0
      x
    },

    inverse_residual=function(x) {

      x$rho <- 0
      x
    }
  )

  for (mutate in mutations) {

    bad <- new

    payload <- unserialize(
      bad$r02_bound$snapshot
    )

    original <- payload$context

    payload$context <- mutate(
      payload$context
    )

    expect_false(identical(
      original,payload$context
    ))

    bad$r02_bound$snapshot <-
      serialize(
        payload,NULL,version=3
      )

    expect_null(
      .saraOlsR02Open(
        bad,bad$r02_bound
      )
    )

    expect_identical(
      .saraRegressionEvaluate(
        bad,f$X
      ),
      baseline
    )
  }

})

test_that("R02 respects its optional resource allowance", {

  f <- .saraR02TestFixture()

  old <- .saraRegressionFit(
    f$X,f$y,f$ids
  )

  new <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=32*1024^2
  )

  low <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=1
  )

  expect_identical(low,old)

  expect_null(
    .saraOlsR02Open(
      new,new$r02_bound,
      byte_budget=1
    )
  )

  limit <- new$r02_bound$estimated_bytes

  rejected <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=limit
  )

  admitted <- .saraRegressionFit(
    f$X,f$y,f$ids,
    r02_byte_budget=limit+1
  )

  expect_null(rejected$r02_bound)

  expect_false(
    is.null(admitted$r02_bound)
  )

  expect_identical(
    .saraRegressionEvaluate(
      admitted,f$X
    ),
    .saraRegressionEvaluate(
      new,f$X
    )
  )

})

test_that("R02 adds no context to a full-rank fit", {

  x <- seq(-1,1,length.out=24)

  X <- cbind(
    intercept=1,
    x=x,
    x2=x^2
  )

  y <- sin(x)
  ids <- seq_along(x)

  old <- .saraRegressionFit(
    X,y,ids
  )

  new <- .saraRegressionFit(
    X,y,ids,
    r02_byte_budget=32*1024^2
  )

  expect_equal(old$rank,3L)
  expect_null(new$r02_bound)
  expect_identical(new,old)

  expect_identical(
    .saraRegressionEvaluate(new,X),
    .saraRegressionEvaluate(old,X)
  )

})

test_that("R02 arithmetic envelopes reject unsupported results", {

  expect_gt(
    .saraOlsR02PositiveProduct(
      2^-600,2^-600
    ),0
  )

  expect_true(is.infinite(
    .saraOlsR02PositiveProduct(
      2^800,2^800
    )
  ))

  expect_true(is.infinite(
    .saraOlsR02PositiveProduct(-1,2)
  ))

  expect_true(is.infinite(
    .saraOlsR02PositiveSum(c(1,NA))
  ))

  for (k in c(1,10,30,45,50,53)) {

    rho <- 1-2^-k

    bound <- .saraOlsR02LowerOneMinus(
      rho
    )

    expect_gte(bound,0)
    expect_lte(bound,1-rho)
  }

  expect_equal(
    .saraOlsR02LowerOneMinus(1),0
  )

})


.saraR02TestBuilderModel <- function() {

  f <- .saraR02TestFixture()

  column_ids <- colnames(f$X)

  list(
    X=f$X,
    y=f$y,
    original_id=f$ids,
    column_ids=column_ids,
    column_map=setNames(
      as.list(column_ids),column_ids
    ),
    block="R02-validation",
    fit_authorized=FALSE,
    fit_arguments=list(
      X=f$X,
      y=f$y,
      original_id=f$ids
    )
  )
}

test_that("R02 builder fit respects optional memory allowances", {

  model <- .saraR02TestBuilderModel()

  budget <- 32*1024^2

  baseline <- .saraRegressionBuilderFitContext(
    model,budget,enable_r02=FALSE
  )

  candidate <- .saraRegressionBuilderFitContext(
    model,budget,enable_r02=TRUE
  )

  expect_identical(
    baseline$status,"fit_context_prepared"
  )

  expect_identical(
    candidate$status,"fit_context_prepared"
  )

  old <- unserialize(
    baseline$snapshot
  )$fit

  new <- unserialize(
    candidate$snapshot
  )$fit

  expect_null(old$r02_bound)
  expect_false(is.null(new$r02_bound))

  stripped <- new
  stripped$r02_bound <- NULL

  expect_identical(stripped,old)

  expect_lt(
    candidate$resources$reserve,budget
  )

  expect_gt(
    candidate$resources$reserve,
    baseline$resources$reserve
  )

  expect_identical(
    candidate$fit_authorized,FALSE
  )

  expect_identical(
    candidate$output_authorized,FALSE
  )

  small_budget <- max(
    baseline$resources$reserve,
    baseline$resources$preflight$estimated_bytes +
      4*as.double(utils::object.size(model)) +
      4096
  )+1

  limited <- .saraRegressionBuilderFitContext(
    model,small_budget,enable_r02=TRUE
  )

  expect_identical(
    limited$status,"fit_context_prepared"
  )

  limited_fit <- unserialize(
    limited$snapshot
  )$fit

  expect_null(limited_fit$r02_bound)

  expect_identical(limited_fit,old)

  expect_lt(
    limited$resources$reserve,small_budget
  )

})

test_that("R02 builder evaluation falls back without extra memory", {

  model <- .saraR02TestBuilderModel()

  budget <- 32*1024^2

  baseline <- .saraRegressionBuilderFitContext(
    model,budget,enable_r02=FALSE
  )

  candidate <- .saraRegressionBuilderFitContext(
    model,budget,enable_r02=TRUE
  )

  expect_identical(
    baseline$status,"fit_context_prepared"
  )

  expect_identical(
    candidate$status,"fit_context_prepared"
  )

  old <- unserialize(
    baseline$snapshot
  )$fit

  new <- unserialize(
    candidate$snapshot
  )$fit

  expect_false(is.null(new$r02_bound))

  ids <- model$original_id

  profiles <- list(
    status="profile_matrix_constructed",
    block=model$block,
    column_ids=model$column_ids,
    column_map=model$column_map,
    original_id=ids,
    row_valid=rep(TRUE,length(ids)),
    profile_ids=ids,
    invalid_ids=ids[FALSE],
    L=model$X,
    warnings=list(),
    exclusions=list()
  )

  evaluate <- function(fit,budget) {

    .saraRegressionBuilderEvaluateProfiles(
      model,fit,profiles,budget
    )
  }

  a <- evaluate(old,budget)
  b <- evaluate(new,budget)

  expect_identical(
    a$status,"profiles_evaluated"
  )

  expect_identical(
    b$status,"profiles_evaluated"
  )

  expect_false(any(a$rows$available))
  expect_true(all(b$rows$available))

  expect_identical(
    a$rows$estimable,
    b$rows$estimable
  )

  expect_identical(
    a$rows[c("distance","margin")],
    b$rows[c("distance","margin")]
  )

  expect_equal(
    b$rows$value,
    new$fitted,
    tolerance=1e-9
  )

  expect_identical(
    b$fit_authorized,FALSE
  )

  expect_identical(
    b$output_authorized,FALSE
  )

  expect_lte(
    b$resources$estimated_bytes,budget
  )

  extra <- new$r02_bound$estimated_bytes

  base_reserve <-
    b$resources$estimated_bytes-extra

  # Enough for evaluation, without R02 workspace.

  limited <- evaluate(new,base_reserve)

  expect_identical(
    limited$status,"profiles_evaluated"
  )

  expect_identical(
    limited$rows,a$rows
  )

  expect_lte(
    limited$resources$estimated_bytes,
    base_reserve
  )

  # The exact boundary must not admit R02.

  boundary <- evaluate(
    new,b$resources$estimated_bytes
  )

  expect_identical(
    boundary$status,"profiles_evaluated"
  )

  expect_identical(
    boundary$rows,a$rows
  )

  # One additional byte admits the workspace
  # under the provisional accounting convention.

  admitted <- evaluate(
    new,b$resources$estimated_bytes+1
  )

  expect_identical(
    admitted$status,"profiles_evaluated"
  )

  expect_identical(
    admitted$rows,b$rows
  )

})
