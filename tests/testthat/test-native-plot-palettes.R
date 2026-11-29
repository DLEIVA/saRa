
test_that("native palette helper respects user preferences", {

  for (pal in c("jmv", "spss", "hadley")) {

    theme <- list(palette=pal)

    for (n in c(2L, 3L, 12L)) {
      for (type in c("color", "fill")) {

        expect_identical(
          saRa:::.saraThemePalette(theme, n, type),
          jmvcore::colorPalette(n, pal=pal, type=type)
        )
      }
    }

    expect_equal(
      length(unique(
        saRa:::.saraThemePalette(theme, 3L, "color")
      )),
      3L
    )
  }

  expect_identical(
    saRa:::.saraThemePalette(list(), 3L, "fill"),
    jmvcore::colorPalette(3L, pal="jmv", type="fill")
  )
})


test_that("normal curve accent works with incomplete themes", {

  expect_identical(
    saRa:::.saraThemeAccent(
      list(color=c("#112233", "#445566"))
    ),
    "#445566"
  )

  expect_identical(
    saRa:::.saraThemeAccent(list(color="black")),
    "black"
  )

  expect_identical(
    saRa:::.saraThemeAccent(list(color=c("black", NA))),
    "black"
  )

  expect_identical(
    saRa:::.saraThemeAccent(list(palette="spss")),
    jmvcore::colorPalette(2, "spss", "color")[2]
  )
})


test_that("normal overlays use the selected theme accent", {

  classes <- c(
    "numSummaryClass",
    "bivmixClass",
    "testnormClass"
  )

  d <- data.frame(
    score=c(1,2,4,5,7,9,2,4,6,8,11,15),
    group=factor(rep(c("A","B"), each=6))
  )

  for (cls in classes) {

    context <- new.env(parent=asNamespace("saRa"))

    grouped <- cls != "numSummaryClass"

    context$self <- list(
      options=list(
        hist=TRUE,
        dens=TRUE,
        norm=TRUE,
        groupBy=if(grouped) "group" else NULL
      ),
      data=d
    )

    context[["."]] <- identity

    render <- getFromNamespace(
      cls, "saRa"
    )$private_methods$.histogram

    environment(render) <- context

    image <- list(state=list(
      names=if(grouped)
        list(x="x", s1="s1")
      else list(x="x"),
      labels=if(grouped)
        list(x="score", s1="group")
      else list(x="score")
    ))

    for (accent in c("#4477AA", "#AA3377")) {

      theme <- list(
        fill=c("white", "#BBBBBB"),
        color=c("black", accent)
      )

      plot <- render(
        image,
        ggplot2::theme_minimal(),
        theme
      )

      built <- ggplot2::ggplot_build(plot)

      normal <- built$data[[3L]]

      expect_gt(nrow(normal), 0L)
      expect_true(all(normal$colour == accent))
      expect_true(all(normal$linetype == 2))
      expect_true(all(is.finite(normal$y)))
    }
  }
})



test_that("box plots respect native outlier palettes", {

  classes <- c(
    "numSummaryClass",
    "ordSummaryClass",
    "bivmixClass"
  )

  values <- c(1:20, 40, 100)

  categories <- c("normal", "anom", "extreme")

  expectedClass <- c(
    rep("normal", 20),
    "anom", "extreme"
  )

  for (cls in classes) {

    grouped <- cls == "bivmixClass"

    context <- new.env(parent=asNamespace("saRa"))

    d <- if (grouped) {
      data.frame(
        score=rep(values, 2),
        group=factor(rep(c("A", "B"), each=22))
      )
    } else {
      data.frame(score=values)
    }

    context$self <- list(
      options=list(
        innerf=1.5,
        outerf=3,
        violin=FALSE,
        dot=TRUE,
        dotType="jitter",
        box=TRUE,
        boxMean=FALSE,
        groupBy=if(grouped) "group" else NULL
      ),
      data=d
    )

    context[["."]] <- identity
    context$private <- new.env()

    methods <- getFromNamespace(
      cls, "saRa"
    )$private_methods

    classify <- methods$.getOUTLIERS
    environment(classify) <- context

    context$private$.getOUTLIERS <- classify

    render <- methods$.boxPlot
    environment(render) <- context

    expect_equal(
      unname(classify(values)),
      expectedClass
    )

    image <- list(state=list(
      names=if(grouped)
        list(x="x", s1="s1")
      else list(x="x"),
      labels=if(grouped)
        list(x="score", s1="group")
      else list(x="score")
    ))

    for (pal in c("jmv", "spss", "hadley")) {

      theme <- list(
        palette=pal,
        color=jmvcore::colorPalette(2, pal, "color"),
        fill=jmvcore::colorPalette(2, pal, "fill")
      )

      expectedColour <- jmvcore::colorPalette(
        3, pal, "color"
      )

      expectedFill <- jmvcore::colorPalette(
        3, pal, "fill"
      )

      for (dotType in c("jitter", "stack")) {

        context$self$options$dotType <- dotType

        plot <- render(
          image,
          ggplot2::theme_minimal(),
          theme
        )

        built <- suppressMessages(
          ggplot2::ggplot_build(plot)
        )

        colourScale <- built$plot$scales$get_scales(
          "colour"
        )

        expect_equal(
          unname(colourScale$map(categories)),
          unname(expectedColour)
        )

        expect_setequal(
          unique(built$data[[1]]$colour),
          expectedColour
        )

        shapeScale <- built$plot$scales$get_scales("shape")

        expect_equal(
          unname(shapeScale$map(categories)),
          c(19, 17, 8)
        )

        expect_setequal(
          unique(built$data[[1]]$shape),
          c(19, 17, 8)
        )

        if (dotType == "stack") {
          expect_equal(
            sort(built$data[[1]]$y),
            sort(d$score)
          )
          expect_equal(
            nrow(built$data[[1]]),
            nrow(d)
          )
        }

        expect_equal(
          sort(plot$data$x),
          sort(d$score)
        )

        expect_equal(
          unname(classify(values)),
          expectedClass
        )

        expect_error(
          suppressMessages(
            ggplot2::ggplotGrob(plot)
          ),
          NA
        )
      }
    }
  }
})



test_that("stacked offsets are symmetric and deterministic", {

  offsets <- saRa:::.saraStackOffsets

  y <- rep(5, 5)

  a <- offsets(y)
  b <- offsets(y)

  expect_identical(a, b)
  expect_equal(length(a), 5L)
  expect_equal(mean(a), 0)
  expect_equal(a, -rev(a))
  expect_equal(length(unique(a)), 5L)

  expect_equal(offsets(5), 0)
  expect_identical(offsets(numeric()), numeric())

  # Multiple groups stack independently.

  y <- rep(5, 7)
  g <- rep(c("A", "B"), c(3, 4))

  a <- offsets(y, g)

  expect_equal(mean(a[g == "A"]), 0)
  expect_equal(mean(a[g == "B"]), 0)

  expect_equal(
    length(unique(a[g == "A"])), 3L
  )

  expect_equal(
    length(unique(a[g == "B"])), 4L
  )

  # Dense stacks remain within the group width.

  a <- offsets(rep(1, 200))

  expect_lte(diff(range(a)), 0.36 + 1e-12)

  expect_equal(length(a), 200L)
  expect_equal(mean(a), 0)

  # Isolated observations remain centred.

  expect_equal(
    offsets(c(1, 50, 100)),
    c(0, 0, 0)
  )

  # Stacking does not use or alter the random state.

  set.seed(123)
  before <- .Random.seed

  offsets(rep(1, 10))

  expect_identical(.Random.seed, before)
})

