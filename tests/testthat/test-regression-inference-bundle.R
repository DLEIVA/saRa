# F3-B.2: C9 transfer and provider isolation.

.saraC9TestFit <- function(X,y) {

  .saraRegressionFit(
    X,y,seq_len(nrow(X))
  )
}

.saraC9TestData <- function() {

  x <- rep(-3:4,each=4)

  z <- sin(seq_along(x))

  y <- 2+x+(1+abs(x)/4)*z

  list(x=x,z=z,y=y,n=length(x))
}

test_that(
  "C9 preserves a single OLS fit across HC methods",
  {

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(1,d$x),d$y
    )

    frozen <- serialize(fit,NULL)

    reference <- NULL

    for (method in paste0("HC",0:4)) {

      b <- .saraRegressionInferenceBundle(
        fit,method
      )

      expect_identical(b$status,"ok")

      expect_identical(
        b$fit_validation,
        "provider_validated"
      )

      expect_identical(b$schema,1L)

      expect_identical(b$method,method)

      expect_identical(b$fit,fit)

      expect_identical(
        b$classical$fit,fit
      )

      expect_identical(
        b$robust$fit,fit
      )

      expect_identical(
        b$identity$original_id,
        fit$original_id
      )

      expect_identical(
        b$identity$rank,fit$rank
      )

      expect_identical(
        b$df_residual,fit$df_residual
      )

      expect_identical(
        b$residual_variance$provider,
        "classical"
      )

      expect_identical(
        b$residual_variance$magnitude,
        b$classical$sigma2
      )

      expect_true(
        b$residual_variance$available
      )

      expect_equal(
        b$residual_variance$magnitude$value,
        sum(lm.fit(
          cbind(1,d$x),d$y
        )$residuals^2)/fit$df_residual,
        tolerance=1e-6
      )

      for (contrast in list(
          c(1,0),c(0,1),c(1,2),c(0,0))) {

        p <- .saraInferenceBundlePoint(
          b,contrast
        )

        expect_identical(
          p,
          .saraInferencePoint(
            b$classical,contrast,0
          )
        )

        expect_identical(
          .saraInferenceBundleCovariance(
            b,contrast,
            provider="classical"
          ),
          .saraCovarianceFunctional(
            b$classical,contrast
          )
        )

        expect_identical(
          .saraInferenceBundleCovariance(
            b,contrast,
            provider="robust"
          ),
          .saraRobustCovarianceFunctional(
            b$robust,contrast
          )
        )
      }

      if (is.null(reference)) {

        reference <- b

      } else {

        expect_identical(
          b$classical,
          reference$classical
        )

        expect_identical(
          b$residual_variance,
          reference$residual_variance
        )
      }

      expect_identical(
        serialize(fit,NULL),frozen
      )
    }
  }
)

test_that(
  "C9 keeps the individual prediction policy classical",
  {

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(1,d$x),d$y
    )

    for (method in paste0("HC",0:4)) {

      b <- .saraRegressionInferenceBundle(
        fit,method
      )

      expect_true(
        b$prediction_policy$
          mean_response$classical
      )

      expect_true(
        b$prediction_policy$
          mean_response$robust
      )

      expect_true(
        b$prediction_policy$
          individual$classical
      )

      expect_false(
        b$prediction_policy$
          individual$robust
      )

      expect_identical(
        b$prediction_policy$
          residual_variance_provider,
        "classical"
      )

      expect_identical(
        b$prediction_policy$implementation,
        "deferred_to_F5"
      )
    }
  }
)

test_that(
  "C9 preserves saturation and unit leverage gates",
  {

    fit <- .saraC9TestFit(
      diag(4),c(1,2,4,8)
    )

    for (method in paste0("HC",0:4)) {

      b <- .saraRegressionInferenceBundle(
        fit,method
      )

      expect_equal(b$df_residual,0)

      expect_true(
        b$availability$point$available
      )

      expect_false(
        b$residual_variance$available
      )

      expect_false(
        b$availability$classical$available
      )

      expect_identical(
        b$availability$robust$available,
        method=="HC0"
      )
    }

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(
        1,
        c(1,rep(0,d$n-1L)),
        d$x
      ),
      d$y
    )

    for (method in paste0("HC",0:4)) {

      b <- .saraRegressionInferenceBundle(
        fit,method
      )

      expect_true(
        b$availability$point$available
      )

      expect_true(
        b$availability$classical$available
      )

      expect_true(
        b$residual_variance$available
      )

      expect_identical(
        b$availability$robust$available,
        method %in% c("HC0","HC1")
      )

      if (method %in% c("HC2","HC3","HC4")) {

        expect_identical(
          b$availability$robust$reason,
          "unit_leverage"
        )
      }
    }
  }
)

test_that(
  "C9 preserves exact zero and rank zero distinctions",
  {

    d <- .saraC9TestData()

    perfect <- .saraC9TestFit(
      cbind(1,d$x),
      2+3*d$x
    )

    zero <- .saraC9TestFit(
      matrix(0,d$n,2),
      rep(0,d$n)
    )

    rank_zero <- .saraC9TestFit(
      matrix(0,d$n,2),d$y
    )

    for (fit in list(
        perfect,zero,rank_zero)) {

      for (method in paste0("HC",0:4)) {

        b <- .saraRegressionInferenceBundle(
          fit,method
        )

        expect_true(
          b$residual_variance$available
        )

        expect_identical(
          b$residual_variance$magnitude,
          b$classical$sigma2
        )

        if (identical(fit,perfect) ||
            identical(fit,zero)) {

          expect_equal(
            b$residual_variance$magnitude$value,
            0
          )
        }

        if (fit$rank==0L) {

          expect_identical(
            b$availability$robust$available,
            method!="HC4"
          )

          if (method=="HC4") {

            expect_identical(
              b$availability$robust$reason,
              "zero_effective_rank"
            )
          }
        }
      }
    }
  }
)

test_that(
  "C9 preserves estimability under exact aliasing",
  {

    d <- .saraC9TestData()

    for (scale in c(1,2)) {

      fit <- .saraC9TestFit(
        cbind(1,d$x,scale*d$x),
        d$y
      )

      for (method in paste0("HC",0:4)) {

        b <- .saraRegressionInferenceBundle(
          fit,method
        )

        estimable <- c(0,1,scale)

        nonestimable <- c(0,1,0)

        expect_true(
          .saraInferenceBundlePoint(
            b,estimable
          )$estimable
        )

        expect_false(
          .saraInferenceBundlePoint(
            b,nonestimable
          )$estimable
        )

        for (provider in c(
            "classical","robust")) {

          ref <- if (provider=="classical")
            .saraCovarianceFunctional(
              b$classical,estimable
            )
          else
            .saraRobustCovarianceFunctional(
              b$robust,estimable
            )

          expect_identical(
            .saraInferenceBundleCovariance(
              b,estimable,
              provider=provider
            ),
            ref
          )
        }
      }
    }
  }
)

test_that(
  "C9 disjoint reservations preserve provider isolation",
  {

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(1,d$x),d$y
    )

    for (method in c("HC0","HC3","HC4")) {

      for (budget in c(
          65536,65537,
          2^17,2^18,2^19,
          2^20,2^27)) {

        b <- .saraRegressionInferenceBundle(
          fit,method,budget
        )

        expect_identical(b$status,"ok")

        r <- b$resources

        expect_true(
          r$reserved_bytes<=budget
        )

        expect_equal(
          r$reserved_bytes,
          r$bundle_workspace+
            r$classical_budget+
            r$robust_budget
        )

        expect_identical(
          b$classical,
          .saraInferenceContext(
            fit,r$classical_budget
          )
        )

        expect_identical(
          b$robust,
          .saraRegressionRobustCovariance(
            fit,method,
            byte_budget=r$robust_budget
          )
        )
      }

      b <- .saraRegressionInferenceBundle(
        fit,method,2^19
      )

      expect_true(
        b$availability$classical$available
      )

      expect_true(
        b$availability$point$available
      )

      expect_false(
        b$availability$robust$available
      )

      expect_identical(
        b$robust$status,"resource_limit"
      )
    }

    for (budget in c(0,1,65535)) {

      expect_identical(
        .saraRegressionInferenceBundle(
          fit,byte_budget=budget
        )$code,
        "resource_limit"
      )
    }
  }
)

test_that(
  "C9 rejects structurally malformed fits under D75",
  {

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(1,d$x),d$y
    )

    malformed <- list(
      NULL,1,list(),list(status="ok")
    )

    for (field in c(
        "n","p","rank","df_residual",
        "original_id","y",
        "comparison_basis",
        "inference_basis")) {

      bad <- fit

      bad[[field]] <- NULL

      malformed[[
        length(malformed)+1L
      ]] <- bad
    }

    bad <- fit
    bad$df_residual <- -1
    malformed[[length(malformed)+1L]] <- bad

    bad <- fit
    bad$rank <- fit$n+1L
    malformed[[length(malformed)+1L]] <- bad

    bad <- fit
    bad$y <- rep(NA_real_,fit$n)
    malformed[[length(malformed)+1L]] <- bad

    bad <- fit
    bad$original_id <- rep(1L,fit$n)
    malformed[[length(malformed)+1L]] <- bad

    bad <- fit
    bad$inference_basis <- list()
    malformed[[length(malformed)+1L]] <- bad

    for (bad in malformed) {

      b <- .saraRegressionInferenceBundle(
        bad
      )

      expect_identical(
        b$status,"unavailable"
      )

      expect_identical(
        b$code,"invalid_fit"
      )

      expect_false(
        isTRUE(
          b$availability$point$available
        )
      )

      expect_false(
        isTRUE(
          b$availability$robust$available
        )
      )
    }

    expect_identical(
      .saraRegressionInferenceBundle()$code,
      "invalid_fit"
    )

    empty <- .saraC9TestFit(
      matrix(numeric(),0,2),
      numeric()
    )

    b <- .saraRegressionInferenceBundle(
      empty
    )

    expect_identical(
      b$status,"unavailable"
    )

    expect_identical(
      b$fit_status,"empty_sample"
    )
  }
)

test_that(
  "C9 validates method and point query inputs",
  {

    d <- .saraC9TestData()

    fit <- .saraC9TestFit(
      cbind(1,d$x),d$y
    )

    for (method in list(
        "HC5",NA_character_,
        character(),c("HC0","HC3"),1)) {

      expect_identical(
        .saraRegressionInferenceBundle(
          fit,method
        )$code,
        "invalid_method"
      )
    }

    b <- .saraRegressionInferenceBundle(fit)

    for (contrast in list(
        NULL,1,c(1,2,3),
        c(NA_real_,1),c(Inf,0),
        c("a","b"))) {

      expect_identical(
        .saraInferenceBundlePoint(
          b,contrast
        )$code,
        "invalid_point_query"
      )
    }

    for (null in list(
        NULL,NA_real_,Inf,c(1,2),"a")) {

      expect_identical(
        .saraInferenceBundlePoint(
          b,c(1,0),null
        )$code,
        "invalid_point_query"
      )
    }

    expect_identical(
      .saraInferenceBundleCovariance(
        b,c(1,0),
        provider="HC5"
      )$code,
      "invalid_provider"
    )
  }
)
