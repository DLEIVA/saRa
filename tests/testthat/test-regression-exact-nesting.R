.saraD65TestFixture <- function() {

  readRDS(
    testthat::test_path(
      "fixtures","f3-b2-d65.rds"
    )
  )
}

.saraD65TestNear <- function(a,b,tol=1e-5) {

  length(a)==1L &&
    length(b)==1L &&
    is.finite(a) &&
    is.finite(b) &&
    abs(a-b)<=tol*max(abs(b),1e-12)
}

test_that(
  "D65 exact nesting fixture preserves all sixteen legacy comparisons",
  {

    fixture <- .saraD65TestFixture()

    expect_identical(
      fixture$schema,1L
    )

    expect_identical(
      sort(names(fixture$scenarios)),
      sprintf("G%02d",1:16)
    )

    for (obj in fixture$scenarios) {

      cmp <- .saraRegressionCompare(
        obj$reduced,obj$full
      )

      expect_identical(
        cmp,obj$comparison,
        info=obj$id
      )
    }
  }
)

test_that(
  "D65 recovers exact algebraic nesting without weakening inference gates",
  {

    fixture <- .saraD65TestFixture()

    for (id in c("G07","G08")) {

      obj <- fixture$scenarios[[id]]

      cmp <- .saraRegressionCompare(
        obj$reduced,obj$full,
        exact_nesting_budget=32*1024^2
      )

      cert <- cmp$exact_nesting_certificate

      expect_identical(cmp$status,"ok")

      expect_identical(
        cmp$nesting_status,"exact"
      )

      expect_true(cert$exact)

      expect_identical(
        cert$certificate,
        "exact_fraction_free_nesting"
      )

      expect_true(
        cmp$hierarchical_numerator_eligible
      )

      expect_true(
        cmp$residual_denominator_available
      )

      h <- .saraRegressionHierarchical(
        obj$reduced,obj$full,
        intercept=obj$intercept
      )

      expect_identical(h$status,"ok")

      expect_true(
        h$comparison$
          exact_nesting_certificate$exact
      )

      expect_lte(
        h$resources$estimated_bytes,
        128*1024^2
      )
    }
  }
)

test_that(
  "D65 bounded certificate admits exact budget and rejects one byte less",
  {

    fixture <- .saraD65TestFixture()

    for (id in c("G07","G08")) {

      obj <- fixture$scenarios[[id]]

      cmp <- .saraRegressionCompare(
        obj$reduced,obj$full,
        exact_nesting_budget=32*1024^2
      )

      required <- cmp$
        exact_nesting_certificate$
        resources$estimated_bytes

      expect_true(is.finite(required))

      expect_gt(required,0)

      denied <- .saraRegressionCompare(
        obj$reduced,obj$full,
        exact_nesting_budget=required-1
      )

      expect_identical(
        denied$exact_nesting_certificate$code,
        "resource_limit"
      )

      expect_equal(
        denied$exact_nesting_certificate$
          pair_products,
        0
      )

      denied$exact_nesting_certificate <- NULL

      expect_identical(
        denied,obj$comparison
      )

      admitted <- .saraRegressionCompare(
        obj$reduced,obj$full,
        exact_nesting_budget=required
      )

      expect_identical(
        admitted$status,"ok"
      )

      expect_true(
        admitted$exact_nesting_certificate$exact
      )

      expect_lte(
        admitted$exact_nesting_certificate$
          resources$estimated_bytes,
        required
      )
    }
  }
)

test_that(
  "D65 preserves fourteen nonfocal classical and robust comparisons",
  {

    fixture <- .saraD65TestFixture()

    ids <- setdiff(
      names(fixture$scenarios),
      c("G07","G08")
    )

    expect_length(ids,14L)

    for (id in ids) {

      obj <- fixture$scenarios[[id]]

      cmp <- .saraRegressionCompare(
        obj$reduced,obj$full,
        exact_nesting_budget=32*1024^2
      )

      cmp$exact_nesting_certificate <- NULL

      expect_identical(
        cmp,obj$comparison,
        info=id
      )

      h <- .saraRegressionHierarchical(
        obj$reduced,obj$full,
        intercept=obj$intercept
      )

      expect_identical(
        h$status,obj$classical$status
      )

      expect_identical(
        h$code,obj$classical$code
      )

      expect_identical(
        h$measures,obj$classical$measures
      )

      expect_identical(
        h$decision,obj$classical$decision
      )

      for (j in seq_len(5L)) {

        b <- .saraRegressionRobustHierarchical(
          obj$reduced,obj$full,
          intercept=obj$intercept,
          method=paste0("HC",j-1L)
        )

        old <- obj$robust[[j]]

        expect_identical(
          b$status,old$status
        )

        expect_identical(
          b$code,old$code
        )

        expect_identical(
          b$robust,old$robust
        )
      }
    }
  }
)

test_that(
  "D65 does not authorize zero increment nonnested or approximate models",
  {

    fixture <- .saraD65TestFixture()

    expected <- c(
      G11="zero_rank_increment",
      G12="not_nested",
      G13="approximate_nesting"
    )

    for (id in names(expected)) {

      obj <- fixture$scenarios[[id]]

      h <- .saraRegressionHierarchical(
        obj$reduced,obj$full,
        intercept=obj$intercept
      )

      expect_identical(
        h$code,unname(expected[id])
      )

      if (identical(id,"G11")) {

        # A valid comparison with zero rank
        # increment does not authorize an
        # incremental inferential test.

        expect_identical(h$status,"ok")

        expect_equal(
          h$comparison$df_incremental,
          0
        )

        fields <- c("f", "p", "log_p")

        expect_true(
          all(fields %in% names(h$measures))
        )

        for (field in fields) {

          magnitude <- h$measures[[field]]

          if (is.list(magnitude)) {

            expect_false(
              magnitude$available
            )

            expect_true(
              is.null(magnitude$value) ||
                (
                  length(magnitude$value)==1L &&
                    is.na(magnitude$value)
                )
            )

          } else {

            expect_true(
              is.numeric(magnitude) &&
                length(magnitude)==1L &&
                is.na(magnitude)
            )
          }
        }

      } else {

        expect_false(
          identical(h$status,"ok")
        )
      }

      for (method in paste0("HC",0:4)) {

        b <- .saraRegressionRobustHierarchical(
          obj$reduced,obj$full,
          intercept=obj$intercept,
          method=method
        )

        expect_false(
          identical(b$robust$status,"ok")
        )
      }
    }
  }
)

test_that(
  "D65 recovered HC0-HC4 inference agrees with frozen analytical references",
  {

    fixture <- .saraD65TestFixture()

    expect_equal(
      nrow(fixture$reference),10L
    )

    for (i in seq_len(nrow(fixture$reference))) {

      ref <- fixture$reference[i,]

      obj <- fixture$scenarios[[ref$id]]

      b <- .saraRegressionRobustHierarchical(
        obj$reduced,obj$full,
        intercept=obj$intercept,
        method=ref$method
      )

      expect_identical(
        b$robust$status,"ok"
      )

      expect_true(
        .saraD65TestNear(
          b$robust$wald$value,ref$wald
        )
      )

      expect_true(
        .saraD65TestNear(
          b$robust$f$value,ref$f
        )
      )

      expect_true(
        .saraD65TestNear(
          b$robust$p$value,ref$p
        )
      )

      expect_true(
        .saraD65TestNear(
          b$robust$log_p$value,ref$logp
        )
      )

      expect_true(
        b$classical$comparison$
          exact_nesting_certificate$exact
      )
    }
  }
)

test_that(
  "D65 hierarchical consumers preserve aggregate resource reservations and fitted objects",
  {

    fixture <- .saraD65TestFixture()

    for (obj in fixture$scenarios) {

      frozen <- serialize(
        list(obj$reduced,obj$full),NULL
      )

      for (method in paste0("HC",0:4)) {

        b <- .saraRegressionRobustHierarchical(
          obj$reduced,obj$full,
          intercept=obj$intercept,
          method=method
        )

        res <- b$resources

        expect_lte(
          res$block_workspace+
            res$exact_block_workspace+
            res$classical_budget+
            res$robust_budget,
          res$byte_budget
        )

        expect_lte(
          b$classical$resources$
            estimated_bytes,
          res$classical_budget
        )
      }

      expect_identical(
        frozen,
        serialize(
          list(obj$reduced,obj$full),NULL
        )
      )
    }
  }
)
