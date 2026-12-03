test_that("continuous tables evaluate upper tails directly at extreme inputs", {
    result <- saRa::contvars(cdistros="norm", contvaluesfunc="10",
        contqvalues="1e-20", contcdf=TRUE, contsurv=TRUE)
    probability <- result$Contprobstab
    quantiles <- result$Contquantstab
    expect_identical(probability$getCell(rowNo=1,col="contcdf")$value, 1)
    expect_identical(probability$getCell(rowNo=1,col="contsurv")$value,
        stats::pnorm(10,lower.tail=FALSE))
    expect_gt(probability$getCell(rowNo=1,col="contsurv")$value, 0)
    expect_identical(quantiles$getCell(rowNo=1,col="contrTail")$value,
        stats::qnorm(1e-20,lower.tail=FALSE))
    expect_true(is.finite(quantiles$getCell(rowNo=1,col="contrTail")$value))
})
