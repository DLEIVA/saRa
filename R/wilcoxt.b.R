
# This file is a generated template, your changes will not be overwritten

.saraCompleteWilcoxonPair <- function(pair) {
    !is.null(pair$i1) && !is.null(pair$i2)
}

wilcoxTClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "wilcoxTClass",
    inherit = wilcoxTBase,
    private = list(
      .run=function() {
        data <- .saraWilcoxonData(self$data, self$options$pairs, self$options$missps)
        confInt <- self$options$get("ciWidthps") / 100
        pairs <- self$options$get('pairs')
        Ha <- .saraAlternative(self$options$hypothesisps)

        hlRecords <- list()
        medianLevels <- numeric(0)
        for (pair in pairs) {
          if (!.saraCompleteWilcoxonPair(pair))
            next

          name1 <- pair$i1
          name2 <- pair$i2
          data[[name1]] <- jmvcore::toNumeric(data[[name1]])
          data[[name2]] <- jmvcore::toNumeric(data[[name2]])
          pairsData <- data[c(name1, name2)]
          if (self$options$get('missps') == "perAnalysis")
            pairsData <- jmvcore::naOmit(pairsData)
          column1 <- pairsData[[name1]]
          column2 <- pairsData[[name2]]

          med1 <- jmvcore::tryNaN(median(column1))
          med2 <- jmvcore::tryNaN(median(column2))
          rankSummary <- .saraPairedRankSummary(column1,column2)

          cimed <- matrix(NaN, nrow=2, ncol=2)
          confidence <- rep(NA_real_, 2L)
          if (self$options$ciMediansps || self$options$plotsps) {
            ciResult <- try(suppressWarnings(.saraMedianIntervals(
              pairsData,self$options$ciMethodps,confInt,self$options$numR,self=self,
              reportConfidence=TRUE)),silent=TRUE)
            if (!jmvcore::isError(ciResult)) {
              cimed <- ciResult$values
              confidence <- ciResult$confidence
            }
          }

          hl <- list(values=rep(NaN, 3), note=NULL, error=NULL)
          if (self$options$ciHLps) {
            hlResult <- try(suppressWarnings(.saraHodgesLehmann(column1,column2,paired=TRUE,conf.level=confInt,details=TRUE,self=self)), silent=TRUE)
            if (!jmvcore::isError(hlResult)) {
              hl$values <- hlResult$values
              hl$error <- hlResult$note
              hl$note <- .saraHLConfidenceNote(confInt, hlResult$confidence, self=self)
              hlRecords[[length(hlRecords)+1L]] <- list(pair=pair,
                confidence=hlResult$confidence, note=hl$note)
            } else {
              hl$error <- jmvcore::extractErrorMessage(hlResult)
            }
          }

          statistics <- .saraWilcoxonStatistics(column1, column2, Ha, self)
          .saraSetWilcoxonTest(self, pair, statistics, rankSummary$tied)
          medians <- list(med1, med2)
          .saraSetWilcoxonDetails(self, pair, medians, cimed, hl, rankSummary)
          if (self$options$ciMediansps) {
            medianLevels <- c(medianLevels,confidence)
            for (g in seq_len(2L)) {
              note <- NULL
              if (!nrow(pairsData))
                note <- .("No complete observations are available for the selected variables")
              else if (jmvcore::isError(ciResult))
                note <- .saraRankTestError(jmvcore::extractErrorMessage(ciResult),self=self)
              else if (is.finite(confidence[g]) && self$options$ciMethodps=="exact")
                note <- jmvcore::format(.("Requested confidence level: {requested}%; reported confidence level: {reported}%."),
                  requested=.saraConfidenceText(100*confInt),
                  reported=.saraConfidenceText(100*confidence[g]))
              else if (!is.finite(confidence[g]))
                note <- .("The confidence method did not return an achieved confidence level; the requested level is shown.")
              if (!is.null(note))
                self$results$cisMedps$addFootnote(rowKey=pair,paste0("cilMed[",g,"]"),note)
            }
          }

          if (self$options$plotsps)
            .saraSetWilcoxonPlot(self, pair, pairsData, c(med1, med2), cimed, confidence)
        }
        if (self$options$ciMediansps) {
          title <- .saraMedianConfidenceHeading(medianLevels,confInt,self=self,paired=TRUE)
          for (column in c("cilMed[1]","ciuMed[1]","cilMed[2]","ciuMed[2]"))
            self$results$cisMedps$getColumn(column)$setSuperTitle(title)
        }
        if (self$options$ciHLps)
          .saraSetWilcoxonHLHeading(self, hlRecords, confInt)
      },
      .init=function() {
        
        hypothesis <- self$options$hypothesisps
        reps <- self$options$numR
        
        pairs <- self$options$pairs
        oldTable <- self$results$wilcoxttest
        # jmvcore can retain cached footnotes when rows are deleted or replaced.
        # Rebuild this table from its generated schema with fresh cells.
        table <- wilcoxTResults$new(self$options)$wilcoxttest
        # The new table is created after jmvcore has localized the initial results.
        table$setTitle(self$translate(table$title))
        for (note in oldTable$notes)
          if (!note$init) table$setNote(note$key, note$note, init=FALSE)
        self$results$add(table)
        cisMed <- self$results$cisMedps
        cisHL <- self$results$cisHLps
        descTable <- self$results$descps
        plots <- self$results$plotsps
        complete <- vapply(pairs, .saraCompleteWilcoxonPair, logical(1))
        if (!any(complete)) {
          for (result in list(table, cisMed, cisHL, descTable, plots))
            result$setVisible(FALSE)
          return()
        }
        
        ciTitleString <- .('{ciWidth}% Confidence Interval')
        
        ciTitle <- jmvcore::format(ciTitleString, ciWidth=self$options$ciWidthps)
        medianTitle <- jmvcore::format(ciTitleString,ciWidth=.saraConfidenceText(self$options$ciWidthps))
        cisMed$getColumn('cilMed[1]')$setSuperTitle(medianTitle)
        cisMed$getColumn('ciuMed[1]')$setSuperTitle(medianTitle)
        cisMed$getColumn('cilMed[2]')$setSuperTitle(medianTitle)
        cisMed$getColumn('ciuMed[2]')$setSuperTitle(medianTitle)
        cisHL$getColumn('cilHL')$setSuperTitle(ciTitle)
        cisHL$getColumn('ciuHL')$setSuperTitle(ciTitle)
        
        if (hypothesis == 'oneGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> > 0", .("Measure 1 - Measure 2")))
        else if (hypothesis == 'twoGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> < 0", .("Measure 1 - Measure 2")))
        else
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> \u2260 0", .("Measure 1 - Measure 2")))
        
        if(self$options$ciMediansps & self$options$ciMethodps=='boot')
          cisMed$setNote("numR", jmvcore::format(.("Number of bootstrap replicates: {replicates}"),replicates=reps))
        
        for (pair in pairs[!complete])
          plots$get(pair)$setVisible(FALSE)

        for (pair in pairs[complete]) {
          
          table$addRow(rowKey=pair, values=list(
            `var1`=pair$i1,
            `var2`=pair$i2))
          
          for (category in seq_len(3L))
            descTable$addRow(rowKey=list(pair=pair, category=category),
                             values=list(var1=pair$i1, var2=pair$i2))

          cisMed$setRow(rowKey=pair, list(
            `vars`=paste0(pair, collapse=' - ')))
          
          cisHL$setRow(rowKey=pair, list(
            `vars`=paste0(pair, collapse=' - ')))          
          
          plots$get(pair)$setTitle(paste0(pair, collapse=' - '))
        }        
      },
      .desc=function(image, ggtheme, theme, ...) {
        confidence <- attr(image$state,"confidence")
        width <- self$options$ciWidthps
        if (is.null(confidence) || !length(confidence))
          label <- .saraMedianPlotLabel(image$state,width,self=self)
        else if (all(is.finite(confidence)) && length(unique(confidence))==1L)
          label <- .saraMedianPlotLabel(image$state,100*confidence[1L],self=self)
        else if (self$options$ciMediansps)
          label <- .saraMedianPlotLabel(image$state,NA_real_,self=self)
        else
          label <- .("Median")
        .saraDrawMedianPlot(image$state,label,ggtheme=ggtheme,theme=theme,
          self=self)
      }
    )
)

.saraWilcoxonData <- function(data, pairs, missps) {
    if (missps == "listwise")
        pairs <- Filter(.saraCompleteWilcoxonPair, pairs)
    variables <- unique(unlist(lapply(pairs, function(pair) c(pair$i1, pair$i2))))
    if (length(variables) > 0L) {
        data <- data[variables]
        if (missps == "listwise")
            data <- jmvcore::naOmit(data)
    }
    data
}

.saraWilcoxonStatistics <- function(column1, column2, alternative, self) {
    if (is.factor(column1) || is.factor(column2))
        return(list(test=jmvcore::createError(.('One or both variables are not numeric'))))

    wilc <- try({
        differences <- column1-column2
        differences <- differences[!is.na(differences)]
        if (length(differences)>0L && all(differences==0))
            stop(.("All observations are tied"))
        suppressWarnings(wilcox.test(column1,column2,alternative=alternative,paired=TRUE,conf.int=FALSE))
    }, silent=TRUE)
    zstat <- try(.saraSignedRanks(column1,column2,alternative,self=self), silent=TRUE)
    rankCorr <- try(list(statistic=.saraSignedRanks(column1,column2,self=self)$correlation), silent=TRUE)
    list(test=wilc, zstat=zstat, rankCorr=rankCorr)
}

.saraWilcoxonErrorNote <- function(wilc, self) {
    message <- jmvcore::extractErrorMessage(wilc)
    if (grepl("not enough",message,fixed=TRUE) && grepl("observations",message,fixed=TRUE))
        message <- .('One or both variables do not contain enough observations')
    else if (message == 'missing value where TRUE/FALSE needed')
        message <- .('One or both variables contain infinite values')
    else if (message == 'cannot compute confidence interval when all observations are tied')
        message <- .('All observations are tied')
    else if (message == "'y' must be numeric")
        message <- .('One or both variables contain no observations')
    message
}

.saraSetWilcoxonTest <- function(self, pair, statistics, nTies) {
    table <- self$results$wilcoxttest
    wilc <- statistics$test
    if (jmvcore::isError(wilc)) {
        table$setRow(rowKey=pair, list(
            'stat[wilcoxon]'=NaN,
            'p[wilcoxon]'='',
            'stat[zstatps]'=NaN,
            'p[zstatps]'='',
            'stat[rankCorrps]'=NaN))
        table$addFootnote(rowKey=pair, 'stat[wilcoxon]', .saraWilcoxonErrorNote(wilc, self))
        return(invisible(NULL))
    }

    if (self$options$wilcoxon)
        table$setRow(rowKey=pair, list(
            'stat[wilcoxon]'=wilc$statistic,
            'p[wilcoxon]'=wilc$p.value))
    zstat <- statistics$zstat
    if (self$options$zstatps && !jmvcore::isError(zstat))
        table$setRow(rowKey=pair, list(
            'stat[zstatps]'=zstat$statistic,
            'p[zstatps]'=zstat$p.value))
    rankCorr <- statistics$rankCorr
    if (self$options$rankCorrps && !jmvcore::isError(rankCorr))
        table$setRow(rowKey=pair, list('stat[rankCorrps]'=rankCorr$statistic))

    if (nTies > 0) {
        message <- jmvcore::format(.('{n} pair(s) of values were tied'), n=nTies)
        table$addFootnote(rowKey=pair, 'stat[wilcoxon]', message)
    }
}

.saraSetWilcoxonDetails <- function(self, pair, medians, cimed, hl, ranks) {
    if (self$options$ciMediansps) {
        self$results$cisMedps$setRow(rowKey=pair, list(
            "var[1]"=pair$i1,
            "median[1]"=medians[[1]],
            "cilMed[1]"=cimed[1,1],
            "ciuMed[1]"=cimed[1,2],
            "var[2]"=pair$i2,
            "median[2]"=medians[[2]],
            "cilMed[2]"=cimed[2,1],
            "ciuMed[2]"=cimed[2,2]))
    }

    if (self$options$ciHLps) {
        table <- self$results$cisHLps
        table$setRow(rowKey=pair, list(
            "hlestimate"=hl$values[1],
            "cilHL"=hl$values[2],
            "ciuHL"=hl$values[3]))
        if (!is.null(hl$error))
            table$addFootnote(rowKey=pair, 'hlestimate', hl$error)
        if (!is.null(hl$note))
            table$addFootnote(rowKey=pair, 'cilHL', hl$note)
    }

    if (self$options$descps) {
        categories <- c(.("Positive differences"), .("Negative differences"), .("Tied pairs"))
        counts <- c(ranks$positive, ranks$negative, ranks$tied)
        averages <- c(ranks$meanPositive, ranks$meanNegative, NaN)
        sums <- c(ranks$sumPositive, ranks$sumNegative, NaN)
        for (category in seq_along(categories))
            self$results$descps$setRow(rowKey=list(pair=pair, category=category), list(
                var1=pair$i1, var2=pair$i2, sign=categories[category],
                num=counts[category], rankA=averages[category], rankS=sums[category]))
    }
}

.saraSetWilcoxonPlot <- function(self, pair, pairsData, medians, cimed, confidence=NULL) {
    image <- self$results$plotsps$get(key=pair)$descps
    plotData <- NULL
    if (nrow(pairsData) > 0) {
        plotData <- .saraMedianPlotData(c(pair$i1,pair$i2),medians,cimed,self=self)
        if (all(is.na(plotData$median)))
            plotData <- NULL
        else
            attr(plotData,"confidence") <- confidence
    }
    image$setState(plotData)
}

.saraSetWilcoxonHLHeading <- function(self, hlRecords, confInt) {
    table <- self$results$cisHLps
    levels <- as.numeric(unlist(lapply(hlRecords, function(x) x$confidence)))
    title <- .saraHLConfidenceHeading(levels, confInt, self=self)
    table$getColumn('cilHL')$setSuperTitle(title)
    table$getColumn('ciuHL')$setSuperTitle(title)
    if (length(unique(signif(levels[is.finite(levels)], 10))) > 1L) {
        for (record in hlRecords) {
            if (is.null(record$note) && length(record$confidence)==1L &&
                is.finite(record$confidence))
                table$addFootnote(rowKey=record$pair, 'cilHL',
                    jmvcore::format(.('Confidence level: {level}%'),
                        level=trimws(formatC(100*record$confidence, format="fg", digits=8, width=0))))
        }
    }
}
