
# This file is a generated template, your changes will not be overwritten

umwClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "umwClass",
    inherit = umwBase,
    private = list(
      .run=function() {
        groupVarName <- self$options$group
        depVarNames <- self$options$vars
        varNames <- c(groupVarName, depVarNames)

        mwtestTable <- self$results$mwutest
        ready <- !is.null(groupVarName) && length(depVarNames) > 0L
        mwtestTable$setNote("direction", NULL)
        mwtestTable$setNote("superiorityDirection", if (ready && self$options$pSup)
          .("Probability of superiority measures group 1 relative to group 2, counting ties as one half."))
        mwtestTable$setNote("rankBiserialDirection", if (ready && self$options$rankCorr)
          .("Rank-biserial correlation follows jamovi's sign convention: negative values indicate higher values in group 1."))
        if (!ready)
          return()

        prepared <- private$.prepareData(groupVarName, depVarNames, varNames)
        cismedTable <- prepared$cismedTable
        confInt <- prepared$confInt
        medianLevels <- numeric(0)

        for (depName in depVarNames) {
          summary <- private$.prepareGroupSummary(
            prepared$data, depName, groupVarName)
          median <- private$.computeMedianIntervals(
            summary$dataMWTest, confInt, medianLevels)
          medianLevels <- median$medianLevels
          hl <- private$.computeHLIntervals(summary$dataMWTest, confInt)
          private$.writeTestResults(
            mwtestTable, depName, summary$dataMWTest, prepared$Ha, confInt)
          private$.writeDescriptives(prepared$descTable, depName, summary)
          private$.writeIntervalResults(
            cismedTable, prepared$cishlTable, depName, summary, median, hl, confInt)
          private$.updateMedianPlot(depName, summary, median)
        }

        if (self$options$ciMedians) {
          title <- .saraMedianConfidenceHeading(medianLevels,confInt,self=self)
          for (column in c('cilMed[1]','ciuMed[1]','cilMed[2]','ciuMed[2]'))
            cismedTable$getColumn(column)$setSuperTitle(title)
        }
      },
      .prepareData=function(groupVarName, depVarNames, varNames) {
        data <- jmvcore::select(self$data, varNames)

        for (name in depVarNames)
          data[[name]] <- jmvcore::toNumeric(data[[name]])
        data[[groupVarName]] <- droplevels(as.factor(data[[groupVarName]]))

        cismedTable <- self$results$cisMed
        cishlTable <- self$results$cisHL
        descTable <- self$results$desc

        confInt <- self$options$ciWidth / 100

        if (any(depVarNames == groupVarName))
          jmvcore::reject(.("Grouping variable '{a}' must not also be a dependent variable"),
                          code="a_is_dependent_variable", a=groupVarName)

        # exclude rows with missings in the grouping variable
        data <- data[ ! is.na(data[[groupVarName]]),]

        groupLevels <- base::levels(data[[groupVarName]])

        if (length(groupLevels) != 2)
          jmvcore::reject(.("Grouping variable '{a}' must have exactly 2 levels"),
                          code="grouping_var_must_have_2_levels", a=groupVarName)

        if (self$options$miss == "listwise") {
          data <- jmvcore::naOmit(data)
          if (dim(data)[1] == 0)
            jmvcore::reject(.("No complete observations remain for the selected variables"), code="no_complete_observations")
        }

        Ha <- .saraAlternative(self$options$hypothesis)
        list(
          data=data,
          cismedTable=cismedTable,
          cishlTable=cishlTable,
          descTable=descTable,
          confInt=confInt,
          Ha=Ha
        )
      },
      .prepareGroupSummary=function(data, depName, groupVarName) {
        dataMWTest <- data.frame(dep=data[[depName]], group=data[[groupVarName]])

        if (self$options$miss == "perAnalysis")
          dataMWTest <- jmvcore::naOmit(dataMWTest)

        groupLevels <- base::levels(dataMWTest$group)
        n <- tapply(dataMWTest$dep, dataMWTest$group, length)
        med <- tapply(dataMWTest$dep, dataMWTest$group, function(x) jmvcore::tryNaN(median(x)))
        rangos <- rank(dataMWTest$dep)
        R1 <- sum(rangos[dataMWTest$group == groupLevels[1]])
        R2 <- sum(rangos[dataMWTest$group == groupLevels[2]])
        R <- c(R1,R2)
        avgR1 <- R1/n[1]
        avgR2 <- R2/n[2]
        avgR <- c(avgR1,avgR2)

        n[is.na(n)] <- 0
        med[is.na(med)] <- NaN
        R[is.na(R)] <- NaN
        avgR[is.na(avgR)] <- NaN
        list(
          dataMWTest=dataMWTest,
          groupLevels=groupLevels,
          n=n,
          med=med,
          R=R,
          avgR=avgR
        )
      },
      .computeMedianIntervals=function(dataMWTest, confInt, medianLevels) {
        ciResult <- NULL
        cimed <- matrix(NaN, nrow=2, ncol=2)
        medianResult <- NULL
        if (self$options$ciMedians || self$options$plots) {
          ciResult <- try(suppressWarnings(.saraMedianIntervals(
            split(dataMWTest$dep,dataMWTest$group),self$options$ciMethod,
            confInt,self$options$numR,details=TRUE,self=self)),silent=TRUE)
          if (!jmvcore::isError(ciResult)) {
            medianResult <- ciResult
            cimed <- ciResult$values
            medianLevels <- c(medianLevels,ciResult$confidence)
          }
        }
        list(
          cimed=cimed,
          medianResult=medianResult,
          ciResult=ciResult,
          medianLevels=medianLevels
        )
      },
      .computeHLIntervals=function(dataMWTest, confInt) {
        cihl <- rep(NaN, 3)
        hlError <- NULL
        if (self$options$ciHL) {
          hlResult <- try(suppressWarnings(.saraHodgesLehmann(dataMWTest$dep,group=dataMWTest$group,conf.level=confInt,details=TRUE,self=self)), silent=TRUE)
          if (!jmvcore::isError(hlResult)) {
            cihl <- hlResult$values
            hlError <- if (is.null(hlResult$note)) NULL else hlResult$note
          }
          else hlError <- jmvcore::extractErrorMessage(hlResult)
        }
        list(
          cihl=cihl,
          hlError=hlError
        )
      },
      .writeTestResults=function(mwtestTable, depName, dataMWTest, Ha, confInt) {
        for (test in c("mwu","zstat","pSup","rankCorr","fstat")) {
          if (!self$options[[test]]) next
          result <- .saraMWTest(dataMWTest,test,Ha,confInt,self=self)
          success <- .saraWriteRankResult(mwtestTable,depName,test,result,
                                          withP=test %in% c("mwu","zstat"),
                                          self=self)
          if (success && test=="zstat" && any(result$n<20) && any(result$t>1))
            mwtestTable$addFootnote(rowKey=depName,"p[zstat]",
              .("Fewer than 20 observations and ties in the groups: p-value might not be adequate"))
        }
      },
      .writeDescriptives=function(descTable, depName, summary) {
        groupLevels <- summary$groupLevels
        n <- summary$n
        med <- summary$med
        R <- summary$R
        avgR <- summary$avgR
        if (self$options$desc) {

          descTable$setRow(rowKey=depName, list(
            "dep"=depName,
            "group[1]"=groupLevels[1],
            "num[1]"=n[1],
            "median[1]"=med[1],
            "rankA[1]"=avgR[1],
            "rankS[1]"=R[1],
            "group[2]"=groupLevels[2],
            "num[2]"=n[2],
            "median[2]"=med[2],
            "rankA[2]"=avgR[2],
            "rankS[2]"=R[2]
          ))
        }
      },
      .writeIntervalResults=function(cismedTable, cishlTable, depName, summary, median, hl, confInt) {
        groupLevels <- summary$groupLevels
        med <- summary$med
        cimed <- median$cimed
        medianResult <- median$medianResult
        ciResult <- median$ciResult
        cihl <- hl$cihl
        hlError <- hl$hlError
        if (self$options$ciMedians) {

          cismedTable$setRow(rowKey=depName, list(
            "dep"=depName,
            "group[1]"=groupLevels[1],
            "median[1]"=med[1],
            "cilMed[1]"=cimed[1,1],
            "ciuMed[1]"=cimed[1,2],
            "group[2]"=groupLevels[2],
            "median[2]"=med[2],
            "cilMed[2]"=cimed[2,1],
            "ciuMed[2]"=cimed[2,2]
          ))
          for (g in seq_len(2L)) {
            column <- paste0('cilMed[',g,']')
            if (is.null(medianResult)) {
              cismedTable$addFootnote(rowKey=depName,column,
                jmvcore::extractErrorMessage(ciResult))
              next
            }
            groupNotes <- character(0)
            error <- medianResult$errors[[g]]
            if (!is.null(error))
              groupNotes <- c(groupNotes,error)
            level <- medianResult$confidence[g]
            if (is.finite(level) && self$options$ciMethod=="exact")
              groupNotes <- c(groupNotes,
                jmvcore::format(.('Requested confidence level: {requested}%; reported confidence level: {reported}%.'),
                  requested=.saraConfidenceText(100*confInt),
                  reported=.saraConfidenceText(100*level)))
            else if (!is.finite(level) && is.null(error))
              groupNotes <- c(groupNotes,
                .('The confidence method did not return an achieved confidence level; the requested level is shown.'))
            if (any(is.infinite(cimed[g,])))
              groupNotes <- c(groupNotes,
                .('The median confidence interval is unbounded; infinite limits are omitted from the plot.'))
            if (length(groupNotes))
              cismedTable$addFootnote(rowKey=depName,column,
                paste(unique(groupNotes),collapse=" "))
          }
        }

        if (self$options$ciHL) {

          cishlTable$setRow(rowKey=depName, list(
            "dep"=depName,
            "hlestimate"=cihl[1],
            "cilHL"=cihl[2],
            "ciuHL"=cihl[3]
          ))
          if (!is.null(hlError))
            cishlTable$addFootnote(rowKey=depName,"hlestimate",hlError)
        }
      },
      .updateMedianPlot=function(depName, summary, median) {
        dataMWTest <- summary$dataMWTest
        groupLevels <- summary$groupLevels
        med <- summary$med
        cimed <- median$cimed
        medianResult <- median$medianResult
        if (self$options$plots) {

          image <- self$results$plots$get(key=depName)$desc

          if (nrow(dataMWTest) > 0) {

            plotData <- .saraMedianPlotData(groupLevels,med,cimed,self=self)
            if (!is.null(medianResult)) plotData$confidence <- medianResult$confidence

            if (all(is.na(plotData$median)))
              image$setState(NULL)
            else
              image$setState(plotData)

          } else {

            image$setState(NULL)
          }
        }
      },
      .init=function() {
        
        hypothesis <- self$options$hypothesis
        groupName <- self$options$group
        reps <- self$options$numR
        
        groups <- NULL
        if ( ! is.null(groupName))
          groups <- base::levels(self$data[[groupName]])
        if (length(groups) != 2)
          groups <- c(.("Group 1"), .("Group 2"))
        
        table <- self$results$mwutest
        cisMed <- self$results$cisMed
        cisHL <- self$results$cisHL
        
         ciTitleString <- .('{ciWidth}% Confidence Interval')
         
         ciTitle <- jmvcore::format(ciTitleString, ciWidth=self$options$ciWidth)
         medianTitle <- jmvcore::format(ciTitleString,ciWidth=.saraConfidenceText(self$options$ciWidth))
         cisMed$getColumn('cilMed[1]')$setSuperTitle(medianTitle)
         cisMed$getColumn('ciuMed[1]')$setSuperTitle(medianTitle)
         cisMed$getColumn('cilMed[2]')$setSuperTitle(medianTitle)
         cisMed$getColumn('ciuMed[2]')$setSuperTitle(medianTitle)
         cisHL$getColumn('cilHL')$setSuperTitle(ciTitle)
         cisHL$getColumn('ciuHL')$setSuperTitle(ciTitle)
        
        if (hypothesis == 'oneGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> > \u03BE\u2009<sub>{}</sub>", groups[1], groups[2]))
        else if (hypothesis == 'twoGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> < \u03BE\u2009<sub>{}</sub>", groups[1], groups[2]))
        else
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> \u2260 \u03BE\u2009<sub>{}</sub>", groups[1], groups[2]))
         
        if(self$options$ciMedians & self$options$ciMethod=='boot')
          cisMed$setNote("numR", jmvcore::format(.("Number of bootstrap replicates: {replicates}"),replicates=reps))
        
      },
      .desc=function(image, ggtheme, theme, ...) {
        label <- .saraMWMedianPlotLabel(image$state,self$options$ciWidth,self=self)
        .saraDrawMedianPlot(image$state,label,self$options$group,image$key,ggtheme,theme,
          legendPosition="bottom", self=self)
      }
    )
)
