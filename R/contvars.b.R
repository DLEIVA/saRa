
# This file is a generated template, your changes will not be overwritten

contvarsClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "contvarsClass",
    inherit = contvarsBase,
    private = list(
      .init=function() {
        private$.initcontppdf()
        private$.initcontpcdf()         
        private$.initcontpsurv()                  
        private$.initcontpinterv()
        private$.initcontpicdf()         
        inputs <- .saraDistributionInputs(self$results, {
          values <- list(prob=private$.getcontProbValues(), quant=private$.getcontQuantValues())
          private$.checkParameters()
          values
        })
        o <- self$options
        .saraRestoreDistributionResults(self$results, "ContInfoTab", c(
          Contprobstab=o$contpdf | o$contcdf | o$contsurv, Contquantstab=o$conticdf,
          contpdfplot=o$contppdf, contcdfplot=o$contpcdf, contsurvplot=o$contpsurv,
          contintervplot=o$contpinterv, conticdfplot=o$contpicdf))
        values <- inputs$prob
        if (length(values) > 1L)
          for (k in seq.int(2L, length(values))) self$results$Contprobstab$addRow(rowKey=k)
        values <- inputs$quant
        if (length(values) > 1L)
          for (k in seq.int(2L, length(values))) self$results$Contquantstab$addRow(rowKey=k)
      },
      .run = function() {
        cdistros <- self$options$cdistros
        spec <- .saraContinuousDistributionSpec(self$options,self)
        distribution <- .saraDistributionFunctions(spec)
        .saraSetContinuousInfo(self$results$ContInfoTab, cdistros, spec)

        values <- private$.getcontProbValues()
        .saraSetContinuousProbabilities(self$results$Contprobstab, values, distribution)
        probabilities <- private$.getcontQuantValues()
        .saraSetContinuousQuantiles(self, probabilities, distribution)
      },
      .checkParameters = function() {
        cdistros <- self$options$cdistros
        parameterNames <- switch(cdistros, norm="sigma", tdist="tnu", chisqdist="chinu",
                                 fdist=c("f1nu", "f2nu"), exp="rate", character())
        # Distribution names are validated independently of UI limits.
        if (cdistros %in% c("chisq", "chi")) parameterNames <- "chinu"
        if (cdistros %in% c("expon", "expdist")) parameterNames <- "rate"
        for (parameter in parameterNames)
          if (!is.finite(self$options[[parameter]]) || self$options[[parameter]] <= 0)
            jmvcore::reject(.("Scale, rate and degrees of freedom must be positive"), code="invalid_distribution_parameters")
        if (cdistros %in% c("unif", "uniform") &&
            (!is.finite(self$options$unifmin) || !is.finite(self$options$unifmax) ||
             self$options$unifmin >= self$options$unifmax))
          jmvcore::reject(.("Uniform minimum must be smaller than maximum"), code="invalid_distribution_parameters")
      },
      #### Plot functions ---- Adapted from distrACTION
      .initcontppdf = function() {
        image <- self$results$get('contpdfplot')
        
        width <- 450
        height <- 400
        
        image$setSize(width * 2, height)
      }, 
      .initcontpcdf = function() {
        image <- self$results$get('contcdfplot')
        
        width <- 450
        height <- 400
        
        image$setSize(width * 2, height)
      },
      .initcontpsurv = function() {
        image <- self$results$get('contsurvplot')
        
        width <- 450
        height <- 400
        
        image$setSize(width * 2, height)
      },
      .initcontpinterv = function() {
        image <- self$results$get('contintervplot')
        
        width <- 450
        height <- 400
        
        image$setSize(width * 2, height)
      },
      .initcontpicdf = function() {
        image <- self$results$get('conticdfplot')
        
        width <- 450
        height <- 400
        
        image$setSize(width * 2, height)
      },
      .contppdf = function(image, ggtheme, theme, ...) {
        if (!self$options$contppdf) return(FALSE)
        .saraDistributionPlot(self$options,"density",FALSE,ggtheme,theme,self=self)
      },
      .contpcdf = function(image, ggtheme, theme, ...) {
        if (!self$options$contpcdf) return(FALSE)
        .saraDistributionPlot(self$options,"cdf",FALSE,ggtheme,theme,self=self)
      },
      .contpsurv = function(image, ggtheme, theme, ...) {
        if (!self$options$contpsurv) return(FALSE)
        .saraDistributionPlot(self$options,"survival",FALSE,ggtheme,theme,self=self)
      },
      .contpinterv = function(image, ggtheme, theme, ...) {
        if (!self$options$contpinterv) return(FALSE)
        .saraDistributionPlot(self$options,"interval",FALSE,ggtheme,theme,self=self)
      },
      .contpicdf = function(image, ggtheme, theme, ...) {
        if (!self$options$contpicdf) return(FALSE)
        .saraDistributionPlot(self$options,"quantile",FALSE,ggtheme,theme,self=self)
      },
      #### Helper functions ----
      .getcontProbValues = function(){
        cdistros <- self$options$cdistros
        probValues <- self$options$contvaluesfunc
        if (!is.na(probValues) && is.character(probValues))
          probValues <- as.numeric(unlist(strsplit(probValues, ",")))
        if(any(is.na(as.numeric(probValues)))){
          jmvcore::reject(jmvcore::format(.("Random variable values must be a real number ({values})."), values=paste0(unlist(strsplit(self$options$contvaluesfunc, ","))[is.na(as.numeric(unlist(strsplit(self$options$contvaluesfunc, ","))))],collapse=',')))
        }
        if(cdistros%in%c('chisqdist','fdist','exp')){
          if(any(probValues < 0)) jmvcore::reject(jmvcore::format(.("Random variable values must be non-negative ({values})."), values=paste0(probValues[probValues < 0],collapse=',')))
        }
        probValues <- sort(unique(probValues[!is.na(probValues)]))
        return(probValues)
      },
      .getcontQuantValues = function(){
        quantValues <- self$options$contqvalues
        if (!is.na(quantValues) && is.character(quantValues))
          quantValues <- as.numeric(unlist(strsplit(quantValues, ",")))
        if(any(is.na(as.numeric(quantValues)))){
          jmvcore::reject(jmvcore::format(.("Random variable values must be a real number between 0 and 1 ({values})."), values=paste0(unlist(strsplit(self$options$contqvalues, ","))[is.na(as.numeric(unlist(strsplit(self$options$contqvalues, ","))))],collapse=',')))
        }
        if(any(quantValues<0 | quantValues>1)){
          jmvcore::reject(jmvcore::format(.("Quantile values must be between 0 and 1 ({values})."), values=paste0(quantValues[quantValues<0 | quantValues>1],collapse=',')))
        }
        quantValues <- sort(unique(quantValues[!is.na(quantValues)]))
        return(quantValues)
      },
      .getcontppvalue = function(){
        cdistros <- self$options$cdistros
        ppval <- self$options$contppvalue
        if (!is.na(ppval) && is.character(ppval))
          ppval <- as.numeric(unlist(strsplit(ppval, ",")))
        if(cdistros%in%c('chisqdist','fdist','exp')){
          if(ppval<0) jmvcore::reject(jmvcore::format(.("Random variable value must be a non-negative number ({value})."), value=ppval))
        }
        ppval <- unique(ppval[!is.na(ppval)])
        return(ppval)
      },
      .getcontX1value = function(){
        cdistros <- self$options$cdistros
        X1val <- self$options$contx1value
        if (!is.na(X1val) && is.character(X1val))
          X1val <- as.numeric(unlist(strsplit(X1val, ",")))
        if(cdistros%in%c('chisqdist','fdist','exp')){
          if(X1val<0) jmvcore::reject(jmvcore::format(.("X1 must be a non-negative number ({value})."), value=X1val))
        }
        X1val <- unique(X1val[!is.na(X1val)])[1]
        return(X1val)
      },
      .getcontX2value = function(){
        cdistros <- self$options$cdistros
        X2val <- self$options$contx2value
        if (!is.na(X2val) && is.character(X2val))
          X2val <- as.numeric(unlist(strsplit(X2val, ",")))
        if(cdistros%in%c('chisqdist','fdist','exp')){
          if(X2val<0) jmvcore::reject(jmvcore::format(.("X2 must be a non-negative number ({value})."), value=X2val))
        }
        X2val <- unique(X2val[!is.na(X2val)])[1]
        return(X2val)
      },
      .getcontpqvalue = function(){
        pqvalue <- self$options$contpqvalue
        if (!is.na(pqvalue) && is.character(pqvalue))
          pqvalue <- as.numeric(unlist(strsplit(pqvalue, ",")))
        pqvalue <- unique(pqvalue[!is.na(pqvalue)])
        return(pqvalue)
      }      
    )
)


.saraSetContinuousInfo <- function(table, family, spec) {
    symbols <- switch(family, norm=c("μ:", "σ:"), tdist="ν:", chisqdist="ν:",
        fdist=c("ν₁:", "ν₂:"), exp="λ:", unif=c("α:", "β:"))
    parameters <- paste(symbols, unlist(spec[[2]], use.names=FALSE))
    table$setRow(rowNo=1, values=list(
        DistributionColumn=spec[[3]], ParametersColumn=paste(parameters, collapse="; ")))
}

.saraSetContinuousProbabilities <- function(table, values, distribution) {
    for (row in seq_along(values)) {
        x <- values[row]
        table$setRow(rowNo=as.numeric(row), values=list(
            contvarValues=paste0("x = ", x),
            contpdf=distribution$d(x),
            contcdf=distribution$p(x),
            contsurv=distribution$p(x, lower.tail=FALSE)))
    }
}

.saraSetContinuousQuantiles <- function(self, probabilities, distribution) {
    table <- self$results$Contquantstab
    for (row in seq_along(probabilities)) {
        probability <- probabilities[row]
        label <- jmvcore::format(.("Prob = {probability}"), probability=as.character(probability))
        table$setRow(rowNo=as.numeric(row), values=list(
            contquantValues=label,
            contlTail=distribution$q(probability),
            contrTail=distribution$q(probability, lower.tail=FALSE)))
    }
}
