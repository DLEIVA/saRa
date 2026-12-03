
# This file is a generated template, your changes will not be overwritten

.saraCompleteWilcoxonPair <- function(pair) {
    !is.null(pair$i1) && !is.null(pair$i2)
}

wilcoxTClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "wilcoxTClass",
    inherit = wilcoxTBase,
    private = list(
      .run=function() {
        
        data <- self$data
        selectedPairs <- self$options$pairs
        if (self$options$missps == "listwise")
          selectedPairs <- Filter(.saraCompleteWilcoxonPair, selectedPairs)
        selectedVariables <- unique(unlist(lapply(selectedPairs, function(pair) c(pair$i1, pair$i2))))
        if (length(selectedVariables) > 0) data <- data[selectedVariables]
        
        wilcoxttestTable <- self$results$wilcoxttest
        cismedTable <- self$results$cisMedps
        cishlTable <- self$results$cisHLps
        descTable <- self$results$descps
        
        confInt <- self$options$ciWidthps / 100
        
        if (self$options$missps == "listwise" && length(selectedVariables) > 0L)
          data <- jmvcore::naOmit(data)
        
        confInt <- self$options$get("ciWidthps") / 100
        
        pairs <- self$options$get('pairs')        
        
        Ha <- .saraAlternative(self$options$hypothesisps)

        hlRecords <- list()
        for (i in seq_along(pairs)) {
          pair <- pairs[[i]]
          
          name1 <- pair$i1
          name2 <- pair$i2
          
          if (!.saraCompleteWilcoxonPair(pair))
            next()
          
          data[[name1]] <- jmvcore::toNumeric(data[[name1]])
          data[[name2]] <- jmvcore::toNumeric(data[[name2]])
          
          if (self$options$get('missps') == "perAnalysis") {
            pairsData <- jmvcore::naOmit(data[c(name1, name2)])
            column1 <- pairsData[[name1]]
            column2 <- pairsData[[name2]]
          } else {
            pairsData <- data[c(name1, name2)]
            column1 <- pairsData[[name1]]
            column2 <- pairsData[[name2]]
          }
          
          med1 <- jmvcore::tryNaN(median(column1))
          med2 <- jmvcore::tryNaN(median(column2))
          rankSummary <- .saraPairedRankSummary(column1,column2)
          nTies <- nt <- rankSummary$tied
          np <- rankSummary$positive; nn <- rankSummary$negative
          RankSp <- rankSummary$sumPositive; RankSn <- rankSummary$sumNegative
          RankAp <- rankSummary$meanPositive; RankAn <- rankSummary$meanNegative

          cimed <- matrix(NaN, nrow=2, ncol=2)
          if (self$options$ciMediansps || self$options$plotsps) {
            ciResult <- try(suppressWarnings(.saraMedianIntervals(
              pairsData,self$options$ciMethodps,confInt,self$options$numR,self=self)),silent=TRUE)
            if (!jmvcore::isError(ciResult)) cimed <- ciResult
            else cismedTable$addFootnote(rowKey=pair, 'cilMed[1]', jmvcore::extractErrorMessage(ciResult))
          }
          cihl <- rep(NaN, 3)
          hlNote <- NULL
          hlError <- NULL
          if (self$options$ciHLps) {
            hlResult <- try(suppressWarnings(.saraHodgesLehmann(column1,column2,paired=TRUE,conf.level=confInt,details=TRUE,self=self)), silent=TRUE)
            if (!jmvcore::isError(hlResult)) {
              cihl <- hlResult$values
              if (!is.null(hlResult$note)) hlError <- hlResult$note
              hlNote <- .saraHLConfidenceNote(confInt, hlResult$confidence, self=self)
              hlRecords[[length(hlRecords)+1L]] <- list(pair=pair,
                confidence=hlResult$confidence, note=hlNote)
            }
            else hlError <- jmvcore::extractErrorMessage(hlResult)
          }

          if (is.factor(column1) || is.factor(column2)) {
            wilc <- jmvcore::createError(.('One or both variables are not numeric'))
          }
          else {
            wilc <- try({
              differences <- column1-column2
              differences <- differences[!is.na(differences)]
              if(length(differences)>0L && all(differences==0)) stop(.("All observations are tied"))
              suppressWarnings(wilcox.test(column1,column2,alternative=Ha,paired=TRUE,conf.int=FALSE))
            },silent=TRUE)
            zstat <- try(.saraSignedRanks(column1,column2,Ha,self=self), silent=TRUE)
            rankCorr <- try(list(statistic=.saraSignedRanks(column1,column2,self=self)$correlation), silent=TRUE)
          }
          
          if ( ! jmvcore::isError(wilc)) {
            if (self$options$wilcoxon) {            
            wilcoxttestTable$setRow(rowKey=pair, list(
              'stat[wilcoxon]'=wilc$statistic,
              'p[wilcoxon]'=wilc$p.value))}
            if (self$options$zstatps && !jmvcore::isError(zstat)) {
              wilcoxttestTable$setRow(rowKey=pair, list(
                'stat[zstatps]'=zstat$statistic,
                'p[zstatps]'=zstat$p.value))              
            }
            if (self$options$rankCorrps && !jmvcore::isError(rankCorr)) {
              wilcoxttestTable$setRow(rowKey=pair, list(
                'stat[rankCorrps]'=rankCorr$statistic))              
            }
            
            if (nTies > 0) {
              message <- jmvcore::format(.('{n} pair(s) of values were tied'), n=nTies)
              wilcoxttestTable$addFootnote(rowKey=pair, 'stat[wilcoxon]', message)
            }
            
          } else {
            
            wilcoxttestTable$setRow(rowKey=pair, list(
              'stat[wilcoxon]'=NaN,
              'p[wilcoxon]'='',
              'stat[zstatps]'=NaN,
              'p[zstatps]'='',
              'stat[rankCorrps]'=NaN))
            
            message <- jmvcore::extractErrorMessage(wilc)
            if (grepl("not enough",message,fixed=TRUE) && grepl("observations",message,fixed=TRUE))
              message <- .('One or both variables do not contain enough observations')
            else if (message == 'missing value where TRUE/FALSE needed')
              message <- .('One or both variables contain infinite values')
            else if (message == 'cannot compute confidence interval when all observations are tied')
              message <- .('All observations are tied')
            else if (message == "'y' must be numeric")
              message <- .('One or both variables contain no observations')
            
            wilcoxttestTable$addFootnote(rowKey=pair, 'stat[wilcoxon]', message)
          }
          
          if (self$options$ciMediansps) {
            
            cismedTable$setRow(rowKey=pair, list(
              "var[1]"=name1,
              "median[1]"=med1,
              "cilMed[1]"=cimed[1,1],
              "ciuMed[1]"=cimed[1,2], 
              "var[2]"=name2,
              "median[2]"=med2,
              "cilMed[2]"=cimed[2,1],
              "ciuMed[2]"=cimed[2,2]              
            ))
          }  
          
          if (self$options$ciHLps) {
            
            cishlTable$setRow(rowKey=pair, list(
              "hlestimate"=cihl[1],
              "cilHL"=cihl[2],
              "ciuHL"=cihl[3]
            ))
            if (!is.null(hlError))
              cishlTable$addFootnote(rowKey=pair, 'hlestimate', hlError)
            if (!is.null(hlNote))
              cishlTable$addFootnote(rowKey=pair, 'cilHL', hlNote)
          }          
          
          if (self$options$descps) {
            categories <- c(.("Positive differences"), .("Negative differences"), .("Tied pairs"))
            counts <- c(np, nn, nt)
            averages <- c(RankAp, RankAn, NaN)
            sums <- c(RankSp, RankSn, NaN)
            for (category in seq_along(categories))
              descTable$setRow(rowKey=list(pair=pair, category=category), list(
                var1=name1, var2=name2, sign=categories[category],
                num=counts[category], rankA=averages[category], rankS=sums[category]))
          }

          if (self$options$plotsps) {
            
            image <- self$results$plotsps$get(key=pair)$descps
            
            if (nrow(pairsData) > 0) {
              
              plotData <- .saraMedianPlotData(c(name1,name2),c(med1,med2),cimed,self=self)

              if (all(is.na(plotData$median)))
                image$setState(NULL)
              else
                image$setState(plotData)
              
            } else {
              
              image$setState(NULL)
            }
          }          
        }
        if (self$options$ciHLps) {
          levels <- as.numeric(unlist(lapply(hlRecords, function(x) x$confidence)))
          title <- .saraHLConfidenceHeading(levels, confInt, self=self)
          cishlTable$getColumn('cilHL')$setSuperTitle(title)
          cishlTable$getColumn('ciuHL')$setSuperTitle(title)
          if (length(unique(signif(levels[is.finite(levels)], 10))) > 1L) {
            for (record in hlRecords) {
              if (is.null(record$note) && length(record$confidence)==1L &&
                  is.finite(record$confidence))
                cishlTable$addFootnote(rowKey=record$pair, 'cilHL',
                  jmvcore::format(.('Confidence level: {level}%'),
                    level=trimws(formatC(100*record$confidence, format="fg", digits=8, width=0))))
            }
          }
        }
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
        if (!any(vapply(pairs, .saraCompleteWilcoxonPair, logical(1))))
          table$setVisible(FALSE)
        cisMed <- self$results$cisMedps
        cisHL <- self$results$cisHLps
        
        ciTitleString <- .('{ciWidth}% Confidence Interval')
        
        ciTitle <- jmvcore::format(ciTitleString, ciWidth=self$options$ciWidthps)
        cisMed$getColumn('cilMed[1]')$setSuperTitle(ciTitle)
        cisMed$getColumn('ciuMed[1]')$setSuperTitle(ciTitle)
        cisMed$getColumn('cilMed[2]')$setSuperTitle(ciTitle)
        cisMed$getColumn('ciuMed[2]')$setSuperTitle(ciTitle)
        cisHL$getColumn('cilHL')$setSuperTitle(ciTitle)
        cisHL$getColumn('ciuHL')$setSuperTitle(ciTitle)
        
        if (!length(pairs))
          table$setNote("hyp", NULL)
        else if (hypothesis == 'oneGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> > 0", .("Measure 1 - Measure 2")))
        else if (hypothesis == 'twoGreater')
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> < 0", .("Measure 1 - Measure 2")))
        else
          table$setNote("hyp", jmvcore::format("H\u2090 \u03BE\u2009<sub>{}</sub> \u2260 0", .("Measure 1 - Measure 2")))
        
        if(self$options$ciMediansps & self$options$ciMethodps=='boot')
          cisMed$setNote("numR", jmvcore::format(.("Number of bootstrap replicates: {replicates}"),replicates=reps))
        
        descTable <- self$results$descps
        plots <- self$results$plotsps
        
        for (i in seq_along(pairs)) {
          
          pair <- pairs[[i]]
          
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
        label <- .saraMedianPlotLabel(image$state,self$options$ciWidthps,self=self)
        .saraDrawMedianPlot(image$state,label,ggtheme=ggtheme,theme=theme,
          self=self)
      }
    )
)
