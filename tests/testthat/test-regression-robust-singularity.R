test_that(
  "HC joint inference certifies exact support singularity",
  {

    u <- c(0,0,-1,-1,1,1,2,2)+1

    X <- cbind(1,u)

    y <- c(1,-1,0,0,0,0,0,0)

    fit <- .saraRegressionFit(
      X,y,seq_len(nrow(X))
    )

    frozen <- serialize(fit,NULL)

    for (method in paste0("HC",0:4)) {

      ans <- .saraRegressionRobustJoint(
        fit,diag(2),method=method
      )

      expect_identical(
        ans$status,"singular"
      )

      expect_identical(
        ans$code,"covariance_rank_deficient"
      )

      cert <- ans$geometry$
        singularity_certificate

      expect_identical(
        cert$status,"certified_singular"
      )

      expect_equal(
        cert$rank_upper_bound,1
      )

      expect_equal(
        cert$restriction_dimension,2
      )

      expect_equal(
        cert$certified_zero_count,6
      )

      expect_equal(
        cert$support_size,2
      )

      for (field in c(
        "wald","f","p","log_p"
      )) {

        expect_false(
          isTRUE(ans[[field]]$available)
        )
      }

      r <- ans$geometry$
        certificate_resources

      expect_true(
        r$provider_estimated_bytes+
          r$certificate_estimated_bytes<=
          r$provider_budget
      )

      expect_identical(
        serialize(fit,NULL),frozen
      )
    }
  }
)

test_that(
  "HC support certificate never rounds nonzero residuals to zero",
  {

    u <- c(0,0,-1,-1,1,1,2,2)+1

    X <- cbind(1,u)

    for (power in c(10,20,30,40)) {

      y <- c(1,-1,0,0,0,0,0,0)

      y[3:4] <- c(1,-1)*2^-power

      fit <- .saraRegressionFit(
        X,y,seq_len(nrow(X))
      )

      for (method in paste0("HC",0:4)) {

        ans <- .saraRegressionRobustJoint(
          fit,diag(2),method=method
        )

        expect_false(
          identical(ans$status,"singular")
        )

        expect_null(
          ans$geometry$
            singularity_certificate
        )

        if (power==10) {

          expect_true(ans$wald$available)

        } else {

          expect_identical(
            ans$status,
            "precision_insufficient"
          )

          expect_identical(
            ans$code,
            "covariance_invertibility_unresolved"
          )

          expect_false(
            ans$wald$available
          )
        }
      }
    }
  }
)

test_that(
  "HC support certificate preserves zero variance diagnosis",
  {

    X <- cbind(1,seq_len(16))

    fit <- .saraRegressionFit(
      X,2+3*seq_len(16),
      seq_len(16)
    )

    for (method in paste0("HC",0:4)) {

      ans <- .saraRegressionRobustJoint(
        fit,diag(2),method=method
      )

      expect_identical(
        ans$status,"singular"
      )

      expect_identical(
        ans$code,
        "zero_restriction_variance"
      )

      expect_false(
        ans$wald$available
      )

      expect_false(
        ans$p$available
      )
    }
  }
)

test_that(
  "HC support certificate respects exact workspace boundary",
  {

    u <- c(0,0,-1,-1,1,1,2,2)+1

    X <- cbind(1,u)

    y <- c(1,-1,0,0,0,0,0,0)

    fit <- .saraRegressionFit(
      X,y,seq_len(nrow(X))
    )

    for (method in paste0("HC",0:4)) {

      ctx <- .saraRegressionRobustCovariance(
        fit,method=method
      )

      frozen <- serialize(ctx,NULL)

      cert <- .saraRobustSupportSingularity(
        ctx,2
      )

      required <- cert$estimated_bytes

      expect_identical(
        cert$status,"certified_singular"
      )

      expect_identical(
        .saraRobustSupportSingularity(
          ctx,2,required
        ),
        cert
      )

      expect_identical(
        .saraRobustSupportSingularity(
          ctx,2,required-1
        )$code,
        "resource_limit"
      )

      expect_identical(
        serialize(ctx,NULL),frozen
      )

      uncertain <- ctx

      uncertain$residual$status[
        uncertain$residual$status==
          "certified_zero"
      ] <- "unresolved"

      expect_identical(
        .saraRobustSupportSingularity(
          uncertain,2
        )$status,
        "not_established"
      )

      invalid <- ctx

      invalid$residual$original_id <-
        rev(invalid$residual$original_id)

      expect_identical(
        .saraRobustSupportSingularity(
          invalid,2
        )$code,
        "residual_identity_unresolved"
      )
    }
  }
)

test_that(
  "HC support certificate handles multidimensional singularity",
  {

    a <- rep(c(0,1,0,1),each=2)

    b <- rep(c(0,0,1,1),each=2)

    X <- cbind(1,a,b)

    y <- c(1,-1,2,-2,0,0,0,0)

    fit <- .saraRegressionFit(
      X,y,seq_len(nrow(X))
    )

    for (method in paste0("HC",0:4)) {

      ans <- .saraRegressionRobustJoint(
        fit,diag(3),method=method
      )

      expect_identical(
        ans$status,"singular"
      )

      expect_identical(
        ans$code,
        "covariance_rank_deficient"
      )

      expect_equal(
        ans$geometry$
          singularity_certificate$
          rank_upper_bound,
        2
      )

      expect_false(
        ans$wald$available
      )

      expect_false(
        ans$p$available
      )
    }
  }
)
