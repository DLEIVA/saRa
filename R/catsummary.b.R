
# This file is a generated template, your changes will not be overwritten

catSummaryClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "catSummaryClass",
    inherit = catSummaryBase,
    private = list(
      #### Member variables ----
      colArgs = NA,
      .levels = NULL,
      #### Init + run functions ----
      .init = function() {
        private$colArgs <- list(
          name = c(
            "mode","VR","Blau","Teachman","IQV"
          ),
          title = c(
            .("Mode"),.("Variation ratio"),.("Blau index"),.("Teachman index"),.("IQV")
          ),
          superTitle = c(
            "","","","",""
          ),
          type = c("text","number","number","number","number"),
          format = c("","","","",""),
          visible = c(
            "(mode)","(VR)","(Blau)","(Teachman)","(IQV)"
          )
        )
        private$.initFreqTable()
        private$.initIndicesTable()
        private$.initPlots()
      },
      .run = function(){
        if (length(self$options$vars) > 0) {
          results <- private$.compute()
          private$.populateFreqTable(results)
          private$.populateIndicesTable(results)
          private$.preparePlots()
        }
      },
      #### Compute results ----
      .compute = function() {
          data <- self$data
          vars <- self$options$vars
          indic <- list()
          freq <- list()
          for(var in vars){
            column <- data[[var]]
            #if (private$.treatAsFactor(column)) {            
              freq[[var]] <- table(column,useNA='always')
            #}
              indic[[var]] <- private$.computeIndices(column)
          }
          
          return(list(indic=indic, freq=freq))
        },
      #### Init tables ----
      .initFreqTable = function() {
        if (!self$options$freq) return()
        .saraInitFrequencyTables(self$results$frequencies, self$data,
                                self$options$vars, odds=TRUE,
          self=self)
      },
      .initIndicesTable = function() {
        table <- self$results$indices
        
#        if (self$options$indic != "columns") {
#          table$setVisible(FALSE)
#          return()
#        }
        
        vars <- self$options$vars
        data <- self$data
        
        colArgs <- private$colArgs
        
        for (i in seq_along(colArgs$name)) {
          if (private$.skipOption(colArgs$visible[i]))
            next
          
          name <- colArgs$name[i]
          title <- colArgs$title[i]
          format <- colArgs$format[i]
          type <- colArgs$type[i]
          visible <- colArgs$visible[i]
          
          post <- paste0("[", name, "]")
          table$addColumn(
            name=paste0("stat", post),
            title="",
            type="text",
            value=title,
            visible=visible,
            combineBelow=TRUE
          )
          
          for (k in seq_along(vars)) {
            subName <- paste0(vars[k], post)
            table$addColumn(
              name=subName,
              title=vars[k],
              type=type,
              format=format,
              visible=visible
            )
          }
        }
      },
      #### Init plots ----
      .initPlots = function() {
        specs <- list(
          pie = list(callback=".piePlot", clearWith=list("pie")),
          dough = list(callback=".doughnutPlot", clearWith=list("dough")),
          lolli = list(callback=".lolliPlot", clearWith=list("lolli", "f2p.lolli")),
          pareto = list(callback=".paretoPlot", clearWith=list("pareto")),
          bar = list(callback=".barPlot", clearWith=list("bar", "f2p.bar"))
        )
        for (var in self$options$vars) {
          group <- self$results$plots$get(var)
          for (name in names(specs)) {
            if (!self$options[[name]]) next
            spec <- specs[[name]]
            image <- jmvcore::Image$new(
              options=self$options,
              name=name,
              renderFun=spec$callback,
              width=600,
              height=600,
              clearWith=spec$clearWith
            )
            group$add(image)
          }
        }
      },
      #### Populate tables ----
      .populateFreqTable = function(results) {
        if (!self$options$freq) return()
        .saraPopulateFrequencyTables(self$results$frequencies, self$data,
                                    self$options$vars, odds=TRUE,
          self=self)
      },
      .populateIndicesTable = function(results) {
#        if (self$options$indic != "columns")
#          return()
        
        table <- self$results$indices
        vars <- self$options$vars
        
        colNames <- private$colArgs$name
        indic <- results$indic
        
        values <- list(); footnotes <- list()
        for (i in seq_along(vars)) {
          
          r <- indic[[vars[i]]]
          for (k in seq_along(colNames)) {
            if (private$.skipOption(private$colArgs$visible[k]))
              next
            
            name <- colNames[k]
            post <- paste0("[", name, "]")
            subName <- paste0(vars[i], post)
            
            values[[subName]] <- r[[name]][1]
          }
          
          if (self$options$mode && length(r[['mode']]) > 1)
            footnotes <- c(footnotes, paste0(vars[i], '[mode]'))
        }
        table$setRow(rowNo=1, values=values)
        
        for (i in seq_along(footnotes)) {
          table$addFootnote(
            rowNo=1,
            footnotes[[i]],
            .('More than one mode exists, only the first is reported')
          )
        }
      },

      #### Plot functions ----
      .preparePlots = function() {
        data <- self$data
        plots <- self$results$plots
        options <- self$options
        vars <- options$vars

        for (i in seq_along(vars)) {
          var <- vars[i]
          group <- plots$get(var)
          column <- data[[var]]
          if (!any(!is.na(column))) next

          labels <- list(x=var)
          type <- if (is.factor(column)) "categorical"
          namesXY <- list(x="x", y="y")
          if (options$pie || options$dough || options$lolli || options$pareto) {
            counts <- table(column)
            countData <- .saraCategoricalCountData(counts)
          }

          if (options$pie) {
            names <- c(namesXY, list(cumulative="cumulative", pct="pct", pos="pos", label="label"))
            group$get("pie")$setState(list(data=.saraCategoricalPieData(countData),
              names=names, labels=labels, type=type))
          }

          if (options$dough) {
            names <- c(namesXY, list(cumulative="cumulative", pct="pct", ymin="ymin",
              label="label", labelPosition="labelPosition"))
            group$get("dough")$setState(list(data=.saraCategoricalDoughnutData(countData),
              names=names, labels=labels, type=type))
          }

          if (options$lolli) {
            freqtype <- options$f2p.lolli
            plotData <- countData
            if (freqtype != "absolutefreq")
              plotData <- .saraCategoricalCountData(counts/sum(counts)*100)
            group$get("lolli")$setState(list(data=plotData, names=namesXY,
              labels=labels, freqtype=freqtype, type=type))
          }

          if (options$bar) {
            freqtype <- options$f2p.bar
            if (freqtype == "absolutefreq") {
              plotData <- as.data.frame(table(data[var]))
            } else {
              plotData <- as.data.frame(table(data[var])/sum(table(data[var]))*100)
            }
            colnames(plotData) <- as.character(unlist(namesXY))
            group$get("bar")$setState(list(data=plotData, names=namesXY,
              labels=labels, freqtype=freqtype, type=type))
          }

          if (options$pareto) {
            names <- c(namesXY, list(cumulative="cumulative", pct="pct", pos="pos"))
            plotData <- .saraCategoricalParetoData(countData)
            group$get("pareto")$setState(list(data=plotData, names=names,
              labels=labels, type=type, scaleRight=100/sum(plotData$y)))
          }
        }
      },

      .piePlot = function(image, ggtheme, theme, ...) {
        if (is.null(image$state))
          return(FALSE)
        
        data <- image$state$data
        names <- image$state$names
        labels <- image$state$labels
        type <- image$state$type
        fill <- theme$fill[2]
        color <- theme$color[1]
        textStyle <- .saraPlotTextStyle(ggtheme)
        # Polar charts omit meaningless Cartesian axes, but keep the user's
        # background, title/legend fonts and other theme settings.
        plotSpecificTheme <- ggplot2::theme(
          axis.title=ggplot2::element_blank(),
          axis.title.x=ggplot2::element_blank(),
          axis.title.y=ggplot2::element_blank(),
          axis.text=ggplot2::element_blank(),
          axis.text.x=ggplot2::element_blank(),
          axis.text.y=ggplot2::element_blank(),
          axis.ticks=ggplot2::element_blank(),
          axis.ticks.x=ggplot2::element_blank(),
          axis.ticks.y=ggplot2::element_blank(),
          axis.line=ggplot2::element_blank(),
          axis.line.x=ggplot2::element_blank(),
          axis.line.y=ggplot2::element_blank(),
          panel.grid=ggplot2::element_blank(),
          legend.title=ggplot2::element_blank())
        
        plot <- ggplot2::ggplot(data, ggplot2::aes(x=1, y=.data[[names$y]], fill=.data[[names$x]])) + ggtheme +
          ggplot2::geom_bar(stat='identity',width = 1)+
          ggplot2::coord_polar("y") +
          ggplot2::scale_fill_manual(values=jmvcore::colorPalette(nlevels(data[[names$x]]), pal=if (is.null(theme$palette)) "jmv" else theme$palette, type="fill")) +
          ggplot2::theme(axis.text.x=ggplot2::element_blank())+
          ggplot2::guides(fill=ggplot2::guide_legend(override.aes=ggplot2::aes(label = ''))) +
          ggrepel::geom_label_repel(data = data,
                           ggplot2::aes(y=.data[[names$pos]], label=.data[[names$label]]),
                                      nudge_x=.6, show.legend=FALSE, size=textStyle$size,
                                      family=textStyle$family, fontface=textStyle$face,
                                      colour=theme$color[1])
        
        plot <- plot + ggplot2::labs(x=NULL, y=NULL) + plotSpecificTheme
        return(plot)
      },
      .doughnutPlot = function(image, ggtheme, theme, ...) {
        if (is.null(image$state))
          return(FALSE)
        
        data <- image$state$data
        names <- image$state$names
        labels <- image$state$labels
        type <- image$state$type
        fill <- theme$fill[2]
        color <- theme$color[1]
        textStyle <- .saraPlotTextStyle(ggtheme)
        plotSpecificTheme <- ggplot2::theme(
          axis.title=ggplot2::element_blank(),
          axis.title.x=ggplot2::element_blank(),
          axis.title.y=ggplot2::element_blank(),
          axis.text=ggplot2::element_blank(),
          axis.text.x=ggplot2::element_blank(),
          axis.text.y=ggplot2::element_blank(),
          axis.ticks=ggplot2::element_blank(),
          axis.ticks.x=ggplot2::element_blank(),
          axis.ticks.y=ggplot2::element_blank(),
          axis.line=ggplot2::element_blank(),
          axis.line.x=ggplot2::element_blank(),
          axis.line.y=ggplot2::element_blank(),
          panel.grid=ggplot2::element_blank(),
          legend.title=ggplot2::element_blank(),
          legend.position='right')
        
        plot <- ggplot2::ggplot(data, ggplot2::aes(ymax=.data[[names$cumulative]], ymin=.data[[names$ymin]], xmax=4, xmin=2.5, fill=.data[[names$x]])) + ggtheme +
          ggplot2::geom_rect() +
          ggplot2::geom_text(data=data[data[[names$y]] > 0,,drop=FALSE],
            ggplot2::aes(x=3.25, y=.data[[names$labelPosition]],
                         label=paste0(.data[[names$pct]], "%")),
            inherit.aes=FALSE, show.legend=FALSE, color=color,
            size=.75*textStyle$size, family=textStyle$family,
            fontface=textStyle$face) +
          ggplot2::coord_polar(theta="y") +
          ggplot2::xlim(c(-1, 4)) +
          ggplot2::scale_fill_manual(
            values=jmvcore::colorPalette(nlevels(data[[names$x]]), pal=if (is.null(theme$palette)) "jmv" else theme$palette, type="fill"))
        
        plot <- plot + ggplot2::labs(x=NULL, y=NULL) + plotSpecificTheme
        return(plot)
      },
      .lolliPlot = function(image, ggtheme, theme, ...) {
        if (is.null(image$state))
        return(FALSE)
  
        data <- image$state$data
        names <- image$state$names
        labels <- image$state$labels
        type <- image$state$type
        freqtype <- image$state$freqtype
        #fill <- theme$fill[2]
        #color <- theme$color[1]
        #pd <- position_dodge(0.85)
        plotSpecificTheme <- NULL
  
        plot <- ggplot2::ggplot(data=data,ggplot2::aes(x=.data[[names$x]], y=.data[[names$y]])) +
          ggplot2::geom_segment(ggplot2::aes(x=.data[[names$x]], xend=.data[[names$x]], y=0, yend=.data[[names$y]]), color=theme$color[1]) +
          ggplot2::geom_point(size=3,color=theme$color[2]) +
          ggplot2::coord_flip() +
          ggplot2::theme(
            panel.grid.minor.y = ggplot2::element_blank(),
            panel.grid.major.y = ggplot2::element_blank(),
            legend.position="none",
          ) +
          ggplot2::xlab("") +
          ggplot2::ylab(if(freqtype=='absolutefreq') .('Counts') else
            .('Percentages'))
        
        
          plot <- plot + ggtheme + plotSpecificTheme
          return(plot)
      },
      .paretoPlot = function(image, ggtheme, theme, ...) {
        if (is.null(image$state))
          return(FALSE)
        
        data <- image$state$data
        names <- image$state$names
        labels <- image$state$labels
        type <- image$state$type
        scaleRight <- image$state$scaleRight
        fill <- theme$fill[2]
        color <- theme$color[1]
        plotSpecificTheme <- ggplot2::theme(legend.position='none')
        
        plot <- ggplot2::ggplot(data, ggplot2::aes(x=.data[[names$x]])) +
          ggplot2::geom_bar(ggplot2::aes(y=.data[[names$y]]),fill=fill,
                   color=color,stat='identity') +
          ggplot2::geom_point(ggplot2::aes(y=.data[[names$cumulative]]),col=theme$color[2],pch=16,size=4) +
          ggplot2::geom_path(ggplot2::aes(y=.data[[names$cumulative]], group=1),lty=2,col=theme$color[2],
                    linewidth=0.7) +
          ggplot2::scale_y_continuous(sec.axis=ggplot2::sec_axis(~.*scaleRight, 
                                               name = .("Cumulative percent (%)"),
                                               breaks=seq(0,100,20))) +
          ggplot2::ylab(.('Counts')) + ggplot2::xlab('')
          
        plot <- plot + ggtheme + plotSpecificTheme
        return(plot)
      },
      .barPlot = function(image, ggtheme, theme, ...) {
        if (is.null(image$state))
          return(FALSE)
        
        data <- image$state$data
        names <- image$state$names
        labels <- image$state$labels
        type <- image$state$type
        freqtype <- image$state$freqtype
        fill <- theme$fill[2]
        color <- theme$color[1]
        pd <- ggplot2::position_dodge(0.85)
        plotSpecificTheme <- NULL
        
        plot <-
          ggplot2::ggplot(data=data, ggplot2::aes(x=.data[[names$x]], y=.data[[names$y]])) +
          ggplot2::geom_bar(
            stat="identity",
            position="dodge",
            width = 0.7,
            fill=fill,
            color=color
          ) +
          ggplot2::labs(x=labels$x, y=if(freqtype=='absolutefreq') .('Counts') else
            .('Percentages'))
        
        plot <- plot + ggtheme + plotSpecificTheme
        return(plot)
      },
      #### Helper functions ----
      .treatAsFactor = function(column) {
        if (is.factor(column))
          return(TRUE)
        
        nUniques <- length(unique(column))
        if (nUniques > 0 && nUniques <= 10)
          return(TRUE)
        else
          return(FALSE)
      },
      .skipOption = function(visible) {
        return(! self$options[[ gsub("[()]", "", visible) ]])
      },
      .computeIndices = function(column) {
        stats <- list()
        
        total <- length(column)
        column <- jmvcore::naOmit(column)
        n <- length(column)
        
        if (n > 0) {
          ni <- table(column)
          if ( self$options$VR )
            stats[['VR']] <- 1 - max(ni, na.rm = TRUE)/sum(ni, na.rm = TRUE)

          if ( self$options$mode )
            stats[['mode']] <- 
              names(table(column)[ table(column) == max(table(column)) ])
          
          if ( self$options$Blau )
            stats[['Blau']] <- 1 - sum(prop.table(ni)^2)
          
          if ( self$options$Teachman)
            stats[['Teachman']] <- -sum(prop.table(ni)[prop.table(ni)!=0]*log(prop.table(ni)[prop.table(ni)!=0]))
          
          if ( self$options$IQV){
            NCat <- self$options$NCat
            if (NCat == 0) {
              NCat <- length(ni)
            } else{
              if(NCat < length(ni)){
                NCat <- length(ni)
              }
              if(is.na(NCat | NCat < 1)){
                NCat <- length(ni)
              }
            }
            
            stats[['IQV']] <- (1 - sum(prop.table(ni)^2))/((NCat - 1)/NCat)        
          }
            
        } else if (n==0) {
          stats <- list(VR=NaN,mode=NA_character_,Blau=NaN,Teachman=NaN,IQV=NaN)
        }
        return(stats)
      }
      )
)

.saraCategoricalCountData <- function(counts) {
  plotData <- data.frame(unlist(counts), stringsAsFactors=FALSE)
  colnames(plotData) <- c("x", "y")
  plotData$x <- factor(plotData$x, levels=plotData$x)
  plotData
}

.saraCategoricalPieData <- function(plotData) {
  plotData$label <- paste0(plotData$y, " (", round(plotData$y/sum(plotData$y)*100, 2), "%)")
  plotData$cumulative <- cumsum(plotData$y)
  plotData$pct <- round(plotData$y/sum(plotData$y)*100, 2)
  dplyr::mutate(plotData,
    csum=rev(cumsum(rev(y))),
    pos=y/2 + dplyr::lead(csum, 1),
    pos=dplyr::if_else(is.na(pos), y/2, pos))
}

.saraCategoricalDoughnutData <- function(plotData) {
  plotData$cumulative <- cumsum(plotData$y)
  plotData$pct <- round(plotData$y/sum(plotData$y)*100, 2)
  plotData$ymin <- c(0, head(plotData$cumulative, n=-1))
  plotData$labelPosition <- (plotData$cumulative + plotData$ymin)/2
  plotData$label <- paste0(plotData$x, "\n ", plotData$y, " (", plotData$pct, "%)")
  plotData
}

.saraCategoricalParetoData <- function(plotData) {
  plotData <- plotData[order(plotData$y, decreasing=TRUE), ]
  plotData$x <- factor(plotData$x, levels=plotData$x)
  plotData$cumulative <- cumsum(plotData$y)
  plotData$pct <- round(plotData$y/sum(plotData$y)*100, 2)
  plotData
}
