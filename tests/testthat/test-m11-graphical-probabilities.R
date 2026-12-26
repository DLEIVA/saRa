# M11 LOW-01 / LOW-02. R/Linux regression contracts; no GUI or OMV claims.
m11_cases <- list(
    contvars=list(option="contpqvalue", toggle="contpicdf", tail="conttail",
                  image="conticdfplot", tables=c("ContInfoTab","Contprobstab","Contquantstab"),
                  family=list(cdistros="norm",mu=0,sigma=1)),
    discvars=list(option="pqvalue", toggle="picdf", tail="tail",
                  image="icdfplot", tables=c("InfoTab","probstab","quantstab"),
                  family=list(distros="binom",binomn=10,binomp=.5))
)
m11_message <- "Quantile probabilities must be between 0 and 1"

m11_instance <- function(name, active=TRUE) {
    case <- m11_cases[[name]]
    args <- c(case$family,setNames(list(.5,active,"left"),c(case$option,case$toggle,case$tail)))
    options <- do.call(getFromNamespace(paste0(name,"Options"),"saRa")$new,args)
    analysis <- getFromNamespace(paste0(name,"Class"),"saRa")$new(
        options=options,analysisId="1",data=data.frame())
    list(case=case,options=options,analysis=analysis)
}
m11_set <- function(x, value) {
    param <- x$options$option(x$case$option)
    param$value <- value
    x$analysis$optionsChangedHandler(x$case$option)
    expect_identical(param$value,value)
    expect_identical(x$analysis$options[[x$case$option]],value)
}
m11_tables <- function(x) {
    setNames(lapply(x$case$tables,function(n) x$analysis$results$get(n)$asDF),x$case$tables)
}
m11_render <- function(x, path) {
    x$analysis$run()
    image <- x$analysis$results$get(x$case$image)
    stopifnot(isTRUE(image$visible),isTRUE(x$options[[x$case$toggle]]))
    image$saveAs(path)
    invisible(path)
}
m11_png <- function(path) {
    expect_true(file.exists(path))
    expect_gt(file.size(path),1000)
    expect_identical(readBin(path,"raw",8),as.raw(c(137,80,78,71,13,10,26,10)))
}
m11_error <- function(x,value,path) {
    m11_set(x,value)
    result <- tryCatch({m11_render(x,path);NULL},error=identity)
    expect_s3_class(result,"error")
    result
}
m11_source <- function(...) testthat::test_path("..","..",...)
m11_find_control <- function(controls,name) {
    for (control in controls) {
        if (identical(control$name,name)) return(control)
        found <- m11_find_control(control$children,name)
        if (!is.null(found)) return(found)
    }
    NULL
}

for (name in names(m11_cases)) local({
    analysis_name <- name
    test_that(paste("M11 PT01",analysis_name,"negative active probability reaches own rejection"), {
        x <- m11_instance(analysis_name)
        path <- tempfile(fileext=".png"); on.exit(unlink(path),add=TRUE)
        e <- m11_error(x,-.1,path)
        expect_identical(conditionMessage(e),m11_message)
    })
    test_that(paste("M11 PT02",analysis_name,"above-one active probability reaches own rejection"), {
        x <- m11_instance(analysis_name)
        path <- tempfile(fileext=".png"); on.exit(unlink(path),add=TRUE)
        e <- m11_error(x,1.1,path)
        expect_identical(conditionMessage(e),m11_message)
    })
    test_that(paste("M11 PT03",analysis_name,"closed interval renders"), {
        x <- m11_instance(analysis_name)
        hashes <- character()
        for (v in c(0,.5,1)) {
            p <- tempfile(fileext=".png"); on.exit(unlink(p),add=TRUE)
            m11_set(x,v)
            expect_no_error(m11_render(x,p))
            m11_png(p)
            hashes <- c(hashes,unname(tools::md5sum(p)))
        }
        expect_length(unique(hashes),3L)
    })
    test_that(paste("M11 PT04",analysis_name,"inactive invalid probabilities do not block analysis"), {
        x <- m11_instance(analysis_name,FALSE)
        x$analysis$run()
        expect_false(x$analysis$results$get(x$case$image)$visible)
        for (v in c(-.1,1.1)) {
            m11_set(x,v)
            expect_no_error(x$analysis$run())
            expect_false(x$analysis$results$get(x$case$image)$visible)
        }
    })
    test_that(paste("M11 PT05",analysis_name,"exact rejection condition"), {
        x <- m11_instance(analysis_name)
        for (v in c(-.1,1.1)) {
            p <- tempfile(fileext=".png"); on.exit(unlink(p),add=TRUE)
            e <- m11_error(x,v,p)
            expect_identical(conditionMessage(e),m11_message)
            expect_identical(e$code,"invalid_distribution_parameters")
            expect_identical(class(e),c("simpleError","error","condition"))
        }
    })
    test_that(paste("M11 PT06",analysis_name,"same analysis instance recovers through fresh rendering"), {
        x <- m11_instance(analysis_name)
        instance <- x$analysis
        baseline <- tempfile(fileext=".png"); on.exit(unlink(baseline),add=TRUE)
        m11_render(x,baseline); m11_png(baseline)
        for (v in c(-.1,1.1)) {
            invalid <- tempfile(fileext=".png"); restored <- tempfile(fileext=".png")
            on.exit(unlink(c(invalid,restored)),add=TRUE)
            m11_error(x,v,invalid)
            m11_set(x,.5)
            expect_no_error(m11_render(x,restored))
            m11_png(restored)
            expect_identical(x$analysis,instance)
            expect_identical(x$analysis$options,x$options)
            expect_identical(unname(tools::md5sum(restored)),unname(tools::md5sum(baseline)))
        }
    })
    test_that(paste("M11 PT07",analysis_name,"fresh invalid render cannot return previous valid PNG"), {
        x <- m11_instance(analysis_name)
        valid <- tempfile(fileext=".png"); invalid <- tempfile(fileext=".png")
        on.exit(unlink(c(valid,invalid)),add=TRUE)
        m11_render(x,valid); m11_png(valid)
        m11_error(x,1.1,invalid)
        # A device may leave a blank/partial file on error. It must not be the old image.
        expect_false(file.exists(invalid) && identical(readBin(invalid,"raw",file.size(invalid)),
                                                       readBin(valid,"raw",file.size(valid))))
        # This is the fresh R rendering route only; browser/OMV caches remain outside scope.
    })
    test_that(paste("M11 PT08",analysis_name,"independent tables survive inactive and rejected graph values"), {
        x <- m11_instance(analysis_name)
        p <- tempfile(fileext=".png"); on.exit(unlink(p),add=TRUE)
        m11_render(x,p)
        baseline <- m11_tables(x)
        expect_true(all(vapply(baseline,nrow,integer(1))>0))
        invalid <- tempfile(fileext=".png"); on.exit(unlink(invalid),add=TRUE)
        m11_error(x,1.1,invalid)
        expect_identical(m11_tables(x),baseline)
        m11_set(x,.5); x$analysis$run()
        expect_identical(m11_tables(x),baseline)
        toggle <- x$options$option(x$case$toggle); toggle$value <- FALSE
        x$analysis$optionsChangedHandler(x$case$toggle)
        for (v in c(-.1,1.1)) {
            m11_set(x,v)
            expect_no_error(x$analysis$run())
            expect_identical(m11_tables(x),baseline)
        }
    })
    test_that(paste("M11 PT09",analysis_name,"YAML and actual native option delegate bounds"), {
        x <- m11_instance(analysis_name)
        definition <- yaml::read_yaml(m11_source("jamovi",paste0(analysis_name,".a.yaml")))
        opt <- Filter(function(o) identical(o$name,x$case$option),definition$options)
        expect_length(opt,1)
        expect_identical(opt[[1]]$type,"Number")
        expect_equal(opt[[1]]$default,.5)
        expect_null(opt[[1]]$min); expect_null(opt[[1]]$max)
        ui <- yaml::read_yaml(m11_source("jamovi",paste0(analysis_name,".u.yaml")))
        control <- m11_find_control(ui$children,x$case$option)
        expect_identical(control$enable,paste0("(",x$case$toggle,")"))
        for(v in c(-.1,1.1)) {
            m11_set(x,v)
            expect_no_error(x$options$check(checkValues=TRUE))
        }
    })
})

test_that("M11 PT10 exact source catalogue entries and runtime translation hook", {
    messages <- c(en=m11_message,es="Las probabilidades de entrada deben estar entre 0 y 1",
                  ca="Les probabilitats d’entrada han d’estar entre 0 i 1")
    for (language in c("es","ca")) {
        lines <- readLines(m11_source("jamovi","i18n",paste0(language,".po")),encoding="UTF-8")
        hit <- which(lines==paste0('msgid "',m11_message,'"'))
        expect_length(hit,1L)
        expect_identical(lines[hit+1L],paste0('msgstr "',messages[[language]],'"'))
    }
    for (name in names(m11_cases)) {
        x <- m11_instance(name)
        m11_set(x,1.1)
        for (language in names(messages)) {
            seen <- character()
            owner <- list(options=list(translate=function(text,n=1) {
                seen <<- c(seen,text)
                if (identical(text,m11_message)) messages[[language]] else text
            }))
            e <- tryCatch(saRa:::.saraDistributionPlot(x$options,"quantile",name=="discvars",
                           ggplot2::theme_minimal(),list(palette="jmv"),self=owner),error=identity)
            expect_s3_class(e,"error")
            expect_true(m11_message %in% seen)
            expect_identical(conditionMessage(e),messages[[language]])
            expect_identical(e$code,"invalid_distribution_parameters")
        }
    }
    # Catalogue and injected owning-analysis translation hook only. Actual GUI locale is separate.
})
